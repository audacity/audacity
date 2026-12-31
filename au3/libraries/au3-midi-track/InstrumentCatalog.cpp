/*
 * Software instrument catalog implementation.
 */
#include "InstrumentCatalog.h"

#include <algorithm>
#include <chrono>
#include <cstring>
#include <filesystem>
#include <fstream>
#include <sstream>

#include "fluidsynth.h"
#include "au3-files/PlatformCompatibility.h"
#include "au3-strings/TranslatableString.h"

namespace
{
const char* const kPalette[] = {
    "#5b8ff9", "#61d9a4", "#f6bd16", "#7262fd", "#e8684a", "#6dc8ec",
    "#f08bb4", "#ff9d4d", "#9270ca", "#d4a76a", "#5ad8a6", "#c2c8d5"
};
constexpr int PALETTE_SIZE = 12;

const char* colorForProgram(int prog)
{
    static const int FAMILY_COLORS[16] = { 0, 2, 3, 1, 8, 4, 4, 7, 9, 9, 5, 5, 6, 11, 10, 11 };
    const int fam = std::clamp(prog / 8, 0, 15);
    return kPalette[FAMILY_COLORS[fam] % PALETTE_SIZE];
}

const MidiInstrumentSpec* builtinSpecTable()
{
    static const MidiInstrumentSpec SPECS[] = {
        // 0: Grand Piano
        { { 1.0f, 0.45f, 0.22f, 0.12f, 0.06f, 0.03f }, 0.004, 2.8, 0.25, 0.03, 0.0, 0.0, 1.0, 0.0f },
        // 1: Electric Piano
        { { 1.0f, 0.12f, 0.03f, 0.30f, 0.0f, 0.06f }, 0.003, 2.2, 0.35, 0.04, 4.5, 0.0008, 1.0, 0.0f },
        // 2: Marimba
        { { 1.0f, 0.0f, 0.0f, 0.45f, 0.0f, 0.08f }, 0.002, 9.0, 0.08, 0.02, 0.0, 0.0, 1.0, 0.0f },
        // 3: Organ
        { { 1.0f, 0.70f, 0.35f, 0.50f, 0.15f, 0.25f }, 0.010, 0.0, 1.0, 0.02, 6.0, 0.0015, 1.0, 0.0f },
        // 4: Strings
        { { 1.0f, 0.55f, 0.38f, 0.25f, 0.18f, 0.12f }, 0.12, 1.0, 0.80, 0.12, 5.5, 0.005, 1.004, 0.45f },
        // 5: Warm Pad
        { { 1.0f, 0.50f, 0.30f, 0.18f, 0.08f, 0.04f }, 0.22, 1.0, 0.85, 0.20, 3.5, 0.004, 0.996, 0.50f },
        // 6: Synth Lead
        { { 1.0f, 0.50f, 0.33f, 0.25f, 0.20f, 0.16f }, 0.015, 1.0, 0.85, 0.04, 5.5, 0.003, 1.0, 0.0f },
        // 7: Synth Brass
        { { 1.0f, 0.70f, 0.50f, 0.35f, 0.25f, 0.15f }, 0.05, 1.2, 0.80, 0.06, 5.0, 0.003, 1.003, 0.25f },
        // 8: Bass
        { { 1.0f, 0.55f, 0.30f, 0.12f, 0.05f, 0.02f }, 0.005, 3.0, 0.40, 0.03, 0.0, 0.0, 1.0, 0.0f },
        // 9: Acoustic Guitar
        { { 1.0f, 0.60f, 0.35f, 0.20f, 0.10f, 0.05f }, 0.004, 3.5, 0.20, 0.04, 0.0, 0.0, 1.0, 0.0f },
        // 10: Flute
        { { 1.0f, 0.18f, 0.04f, 0.01f, 0.0f, 0.0f }, 0.04, 0.5, 0.90, 0.06, 5.0, 0.006, 1.0, 0.0f },
        // 11: Chiptune
        { { 1.0f, 0.0f, 0.333f, 0.0f, 0.2f, 0.0f }, 0.003, 0.0, 1.0, 0.01, 0.0, 0.0, 1.0, 0.0f },
    };
    return SPECS;
}

std::string escapeJson(const std::string& s)
{
    std::string out;
    for (char c : s) {
        if (c == '"' || c == '\\') {
            out.push_back('\\');
        }
        out.push_back(c);
    }
    return out;
}

std::string unescapeJson(const std::string& s)
{
    std::string out;
    for (size_t i = 0; i < s.size(); ++i) {
        if (s[i] == '\\' && i + 1 < s.size()) {
            out.push_back(s[++i]);
        } else {
            out.push_back(s[i]);
        }
    }
    return out;
}

bool readJsonField(const std::string& line, std::string& value, bool& isString)
{
    const size_t colon = line.find(':');
    if (colon == std::string::npos) {
        return false;
    }
    std::string v = line.substr(colon + 1);
    while (!v.empty() && (v.front() == ' ' || v.front() == '\t')) {
        v.erase(v.begin());
    }
    while (!v.empty() && (v.back() == ',' || v.back() == ' ' || v.back() == '\t' || v.back() == '\r')) {
        v.pop_back();
    }
    if (!v.empty() && v.front() == '"') {
        isString = true;
        const size_t lastQuote = v.find_last_of('"');
        value = lastQuote > 0 ? unescapeJson(v.substr(1, lastQuote - 1)) : std::string();
        return true;
    }
    isString = false;
    value = v;
    return !v.empty();
}

bool parseSfRefImpl(const std::string& ref, std::string& keyOut, int& bankOut, int& progOut)
{
    if (ref.rfind("sf:", 0) != 0) {
        return false;
    }
    const size_t c2 = ref.rfind(':');
    if (c2 == std::string::npos || c2 < 3) {
        return false;
    }
    const size_t c1 = ref.rfind(':', c2 - 1);
    if (c1 == std::string::npos || c1 < 3) {
        return false;
    }
    try {
        keyOut = ref.substr(3, c1 - 3);
        bankOut = std::stoi(ref.substr(c1 + 1, c2 - c1 - 1));
        progOut = std::stoi(ref.substr(c2 + 1));
    } catch (...) {
        return false;
    }
    return true;
}
}

namespace au3_midi
{
bool parseSfRef(const std::string& ref, std::string& keyOut, int& bankOut, int& progOut)
{
    return parseSfRefImpl(ref, keyOut, bankOut, progOut);
}
}

InstrumentCatalog& InstrumentCatalog::instance()
{
    static InstrumentCatalog s_instance;
    s_instance.initialize();
    return s_instance;
}

void InstrumentCatalog::setUserDirectories(const std::string& soundFontsDir, const std::string& presetsDir)
{
    if (m_userSfDir == soundFontsDir && m_userPresetDir == presetsDir && m_initialized) {
        return;
    }
    m_userSfDir = soundFontsDir;
    m_userPresetDir = presetsDir;
    m_userDirsExplicitlySet = true;
    if (!m_userSfDir.empty()) {
        std::error_code ec;
        std::filesystem::create_directories(m_userSfDir, ec);
    }
    if (!m_userPresetDir.empty()) {
        std::error_code ec;
        std::filesystem::create_directories(m_userPresetDir, ec);
    }
    if (!m_initialized) {
        initialize();
        return;
    }
    m_userSfEntries.clear();
    m_customEntries.clear();
    m_customSpecs.clear();
    m_customSpecs.clear();
    loadUserSoundFontPresets();
    loadCustomPresetsFromDisk();
    rebuildEntries();
    notifyListeners();
}

void InstrumentCatalog::initialize()
{
    if (m_initialized) {
        return;
    }
    m_initialized = true;

    if (!m_userDirsExplicitlySet) {
        // Default per-user folders inside Audacity's application data directory.
        const std::string baseDir = PlatformCompatibility::GetUserDataDir() + "/instruments";
        m_userSfDir = baseDir + "/soundfonts";
        m_userPresetDir = baseDir + "/presets";
        std::error_code ec;
        std::filesystem::create_directories(m_userSfDir, ec);
        std::filesystem::create_directories(m_userPresetDir, ec);
    }

    static const char* const CANDIDATES[] = {
        "/usr/share/sounds/sf2/default-GM.sf2",
        "/usr/share/sounds/sf2/TimGM6mb.sf2",
        "/usr/share/sounds/sf2/FluidR3_GM.sf2",
        "/usr/share/sounds/sf2/FluidR3_GM1-2.sf2",
        "/usr/share/soundfonts/FluidR3_GM.sf2",
        "/usr/share/sf2/FluidR3_GM.sf2"
    };
    for (const char* path : CANDIDATES) {
        std::error_code ec;
        if (std::filesystem::exists(path, ec)) {
            m_defaultGmSfPath = path;
            break;
        }
    }

    const std::string gmGroup = au3::trc("midi-instrument", "General MIDI SoundFont");
    // Populate bank 0 melodic GM presets from built-in SoundFont
    if (!m_defaultGmSfPath.empty()) {
        fluid_settings_t* settings = new_fluid_settings();
        fluid_settings_setint(settings, "synth.reverb.active", 0);
        fluid_settings_setint(settings, "synth.chorus.active", 0);
        fluid_synth_t* synth = new_fluid_synth(settings);
        const int sfid = fluid_synth_sfload(synth, m_defaultGmSfPath.c_str(), 1);
        if (sfid >= 0) {
            fluid_sfont_t* sf = fluid_synth_get_sfont_by_id(synth, sfid);
            if (sf) {
                fluid_sfont_iteration_start(sf);
                fluid_preset_t* p = nullptr;
                while ((p = fluid_sfont_iteration_next(sf)) != nullptr) {
                    const int bank = fluid_preset_get_banknum(p);
                    const int prog = fluid_preset_get_num(p);
                    if (bank != 0 || prog < 0 || prog > 127) {
                        continue;
                    }
                    const char* pname = fluid_preset_get_name(p);
                    m_gmEntries.push_back({
                        makeSfRef("gm", bank, prog),
                        pname ? pname : ("Program " + std::to_string(prog)),
                        gmGroup,
                        colorForProgram(prog),
                        prog,
                        bank,
                        true,
                        false
                    });
                }
            }
        }
        delete_fluid_synth(synth);
        delete_fluid_settings(settings);
    }
    std::sort(m_gmEntries.begin(), m_gmEntries.end(), [](const MidiInstrumentEntry& a, const MidiInstrumentEntry& b) { return a.gmProgram < b.gmProgram; });

    // Built-in procedural presets
    const std::vector<std::string> procNames = {
        au3::trc("midi-instrument", "Grand Piano (Synth)"),
        au3::trc("midi-instrument", "Electric Piano (Synth)"),
        au3::trc("midi-instrument", "Marimba (Synth)"),
        au3::trc("midi-instrument", "Organ (Synth)"),
        au3::trc("midi-instrument", "Strings (Synth)"),
        au3::trc("midi-instrument", "Warm Pad (Synth)"),
        au3::trc("midi-instrument", "Synth Lead"),
        au3::trc("midi-instrument", "Synth Brass"),
        au3::trc("midi-instrument", "Synth Bass"),
        au3::trc("midi-instrument", "Plucked Guitar (Synth)"),
        au3::trc("midi-instrument", "Flute (Synth)"),
        au3::trc("midi-instrument", "Chiptune"),
    };
    const std::string synthGroup = au3::trc("midi-instrument", "Synth presets").c_str();
    static const int PROC_GM[12] = { 0, 4, 12, 16, 48, 89, 81, 62, 33, 24, 73, 80 };
    for (int i = 0; i < static_cast<int>(procNames.size()); ++i) {
        m_procEntries.push_back({
            "proc:" + std::to_string(i), procNames[i], synthGroup, kPalette[i % PALETTE_SIZE], PROC_GM[i], 0, false, false
        });
    }

    loadUserSoundFontPresets();
    loadCustomPresetsFromDisk();
    rebuildEntries();
}

void InstrumentCatalog::loadUserSoundFontPresets()
{
    if (m_userSfDir.empty()) {
        return;
    }
    std::error_code ec;
    if (!std::filesystem::exists(m_userSfDir, ec)) {
        return;
    }
    std::vector<std::string> files;
    for (const auto& entry : std::filesystem::directory_iterator(m_userSfDir, ec)) {
        if (!entry.is_regular_file()) {
            continue;
        }
        std::string ext = entry.path().extension().string();
        std::transform(ext.begin(), ext.end(), ext.begin(), [](unsigned char c) { return std::tolower(c); });
        if (ext == ".sf2") {
            files.push_back(entry.path().filename().string());
        }
    }
    std::sort(files.begin(), files.end());

    for (const std::string& key : files) {
        const std::string fullPath = m_userSfDir + "/" + key;
        const std::string baseGroup = std::filesystem::path(key).stem().string();
        const std::string drumGroup = baseGroup + " " + au3::trc("midi-instrument", "(Drums)");

        fluid_settings_t* settings = new_fluid_settings();
        fluid_settings_setint(settings, "synth.reverb.active", 0);
        fluid_settings_setint(settings, "synth.chorus.active", 0);
        fluid_synth_t* synth = new_fluid_synth(settings);
        const int sfid = fluid_synth_sfload(synth, fullPath.c_str(), 1);
        if (sfid >= 0) {
            fluid_sfont_t* sf = fluid_synth_get_sfont_by_id(synth, sfid);
            if (sf) {
                fluid_sfont_iteration_start(sf);
                fluid_preset_t* p = nullptr;
                while ((p = fluid_sfont_iteration_next(sf)) != nullptr) {
                    const int bank = fluid_preset_get_banknum(p);
                    const int prog = fluid_preset_get_num(p);
                    if (prog < 0 || prog > 127) {
                        continue;
                    }
                    const bool isDrum = (bank >= 128);
                    const char* pname = fluid_preset_get_name(p);
                    m_userSfEntries.push_back({
                        makeSfRef(key, bank, prog),
                        pname ? pname : ("Preset " + std::to_string(prog)),
                        isDrum ? drumGroup : baseGroup,
                        isDrum ? "#b08968" : colorForProgram(prog),
                        prog,
                        bank,
                        true,
                        false
                    });
                }
            }
        }
        delete_fluid_synth(synth);
        delete_fluid_settings(settings);
    }
}

void InstrumentCatalog::loadCustomPresetsFromDisk()
{
    if (m_userPresetDir.empty()) {
        return;
    }
    std::error_code ec;
    if (!std::filesystem::exists(m_userPresetDir, ec)) {
        return;
    }
    std::vector<std::string> files;
    for (const auto& entry : std::filesystem::directory_iterator(m_userPresetDir, ec)) {
        if (entry.is_regular_file() && entry.path().extension() == ".json") {
            files.push_back(entry.path().filename().string());
        }
    }
    std::sort(files.begin(), files.end());

    for (const std::string& file : files) {
        std::ifstream in(m_userPresetDir + "/" + file);
        if (!in) {
            continue;
        }
        MidiInstrumentSpec spec;
        std::string name, color = "#61d9a4", id;
        std::string line;
        while (std::getline(in, line)) {
            const size_t q1 = line.find('"');
            const size_t q2 = q1 == std::string::npos ? std::string::npos : line.find('"', q1 + 1);
            if (q1 == std::string::npos || q2 == std::string::npos) {
                continue;
            }
            const std::string key = line.substr(q1 + 1, q2 - q1 - 1);
            std::string val;
            bool isStr = false;
            if (!readJsonField(line, val, isStr)) {
                continue;
            }
            try {
                if (key == "id") { id = val; }
                else if (key == "name") { name = val; }
                else if (key == "color") { color = val; }
                else if (key == "h1") { spec.harmonics[0] = std::stof(val); }
                else if (key == "h2") { spec.harmonics[1] = std::stof(val); }
                else if (key == "h3") { spec.harmonics[2] = std::stof(val); }
                else if (key == "h4") { spec.harmonics[3] = std::stof(val); }
                else if (key == "h5") { spec.harmonics[4] = std::stof(val); }
                else if (key == "h6") { spec.harmonics[5] = std::stof(val); }
                else if (key == "attack") { spec.attackSec = std::stod(val); }
                else if (key == "decay") { spec.decayRate = std::stod(val); }
                else if (key == "sustain") { spec.sustain = std::stod(val); }
                else if (key == "release") { spec.releaseSec = std::stod(val); }
                else if (key == "vibRate") { spec.vibratoRate = std::stod(val); }
                else if (key == "vibDepth") { spec.vibratoDepth = std::stod(val); }
                else if (key == "detune") { spec.detuneRatio = std::stod(val); }
                else if (key == "unison") { spec.unisonMix = std::stof(val); }
            } catch (...) {
            }
        }
        if (id.empty()) {
            id = file.substr(0, file.size() - 5);
        }
        if (name.empty()) {
            name = id;
        }
        const std::string ref = "procu:" + id;
        const std::string group = au3::trc("midi-instrument", "Custom tones");
        m_customSpecs[ref] = spec;
        m_customEntries.push_back({ ref, name, group, color, 0, 0, false, true });
    }
}


std::string InstrumentCatalog::makeSfRef(const std::string& sfontKey, int bank, int prog)
{
    return "sf:" + sfontKey + ":" + std::to_string(bank) + ":" + std::to_string(prog);
}

void InstrumentCatalog::rebuildEntries()
{
    m_entries.clear();
    for (const auto* list : { &m_gmEntries, &m_userSfEntries, &m_procEntries, &m_customEntries }) {
        m_entries.insert(m_entries.end(), list->begin(), list->end());
    }
}

const MidiInstrumentEntry* InstrumentCatalog::findEntry(const std::string& ref) const
{
    for (const auto& e : m_entries) {
        if (e.ref == ref) {
            return &e;
        }
    }
    return nullptr;
}

std::string InstrumentCatalog::defaultInstrumentRef() const
{
    if (!m_gmEntries.empty()) {
        return makeSfRef("gm", 0, 0);
    }
    return "proc:0";
}

std::string InstrumentCatalog::normalizeInstrumentRef(const std::string& ref) const
{
    if (ref.empty()) {
        return defaultInstrumentRef();
    }
    if (ref.rfind("proc:", 0) == 0) {
        try {
            const int idx = std::stoi(ref.substr(5));
            if (idx >= 0 && idx < 12) {
                return "proc:" + std::to_string(idx);
            }
        } catch (...) {
        }
    }
    if (ref.find(':') == std::string::npos) {
        try {
            const int idx = std::stoi(ref);
            if (idx >= 0 && idx < 12) {
                return "proc:" + std::to_string(idx);
            }
        } catch (...) {
        }
    }
    return findEntry(ref) ? ref : defaultInstrumentRef();
}

std::string InstrumentCatalog::nameForRef(const std::string& ref) const
{
    const auto* e = findEntry(ref);
    return e ? e->name : std::string("Instrument");
}

std::string InstrumentCatalog::colorForRef(const std::string& ref) const
{
    const auto* e = findEntry(ref);
    return e ? e->colorHex : std::string("#5b8ff9");
}

int InstrumentCatalog::gmProgramForRef(const std::string& ref) const
{
    const auto* e = findEntry(ref);
    if (e) {
        return e->gmProgram;
    }
    if (ref.rfind("proc:") == 0) {
        static const int PROC_GM[12] = { 0, 4, 12, 16, 48, 89, 81, 62, 33, 24, 73, 80 };
        try {
            return PROC_GM[std::clamp(std::stoi(ref.substr(5)), 0, 11)];
        } catch (...) {
        }
    }
    return 0;
}

bool InstrumentCatalog::isSoundFontRef(const std::string& ref) const
{
    return ref.rfind("sf:", 0) == 0;
}

bool InstrumentCatalog::resolveSoundFontRef(const std::string& ref, std::string& sfPathOut, int& bankOut, int& progOut) const
{
    std::string key;
    if (!au3_midi::parseSfRef(ref, key, bankOut, progOut)) {
        return false;
    }
    sfPathOut = (key == "gm") ? m_defaultGmSfPath : (m_userSfDir.empty() ? std::string() : m_userSfDir + "/" + key);
    std::error_code ec;
    return !sfPathOut.empty() && std::filesystem::exists(sfPathOut, ec);
}

bool InstrumentCatalog::getProceduralSpec(const std::string& ref, MidiInstrumentSpec& specOut) const
{
    if (ref.rfind("procu:") == 0) {
        auto it = m_customSpecs.find(ref);
        if (it != m_customSpecs.end()) {
            specOut = it->second;
            return true;
        }
        return false;
    }
    if (ref.rfind("proc:") == 0) {
        try {
            const int idx = std::stoi(ref.substr(5));
            if (idx >= 0 && idx < 12) {
                specOut = builtinSpecTable()[idx];
                return true;
            }
        } catch (...) {
        }
    }
    specOut = builtinSpecTable()[0];
    return false;
}

std::vector<MidiInstrumentEntry> InstrumentCatalog::entriesForGroup(const std::string& group) const
{
    std::vector<MidiInstrumentEntry> out;
    for (const auto& e : m_entries) {
        if (e.group == group) {
            out.push_back(e);
        }
    }
    return out;
}

std::vector<std::string> InstrumentCatalog::groupNamesInOrder() const
{
    std::vector<std::string> groups;
    for (const auto& e : m_entries) {
        if (std::find(groups.begin(), groups.end(), e.group) == groups.end()) {
            groups.push_back(e.group);
        }
    }
    return groups;
}

void InstrumentCatalog::reloadUserFiles()
{
    m_userSfEntries.clear();
    m_customEntries.clear();
    m_customSpecs.clear();
    loadUserSoundFontPresets();
    loadCustomPresetsFromDisk();
    rebuildEntries();
    notifyListeners();
}

bool InstrumentCatalog::importSoundFontFile(const std::string& srcPath, std::vector<std::string>* importedRefsOut)
{
    namespace fs = std::filesystem;
    std::error_code ec;
    if (!fs::exists(srcPath, ec) || m_userSfDir.empty()) {
        return false;
    }
    std::string ext = fs::path(srcPath).extension().string();
    std::transform(ext.begin(), ext.end(), ext.begin(), [](unsigned char c) { return std::tolower(c); });
    if (ext != ".sf2") {
        return false;
    }

    fs::create_directories(m_userSfDir, ec);
    const std::string fileName = fs::path(srcPath).filename().string();
    const std::string destPath = m_userSfDir + "/" + fileName;
    if (fs::path(srcPath) != fs::path(destPath)) {
        fs::copy_file(srcPath, destPath, fs::copy_options::overwrite_existing, ec);
        if (ec) {
            return false;
        }
    }

    m_userSfEntries.clear();
    loadUserSoundFontPresets();
    rebuildEntries();

    if (importedRefsOut) {
        for (const auto& e : m_userSfEntries) {
            std::string k;
            int b = 0, p = 0;
            if (au3_midi::parseSfRef(e.ref, k, b, p) && k == fileName) {
                importedRefsOut->push_back(e.ref);
            }
        }
    }
    notifyListeners();
    return true;
}

std::string InstrumentCatalog::saveCustomTone(const std::string& name, const MidiInstrumentSpec& spec,
                                              const std::string& colorHex, const std::string& existingRef)
{
    std::string id;
    if (existingRef.rfind("procu:") == 0) {
        id = existingRef.substr(6);
    } else {
        id = std::to_string(std::chrono::duration_cast<std::chrono::milliseconds>(
            std::chrono::system_clock::now().time_since_epoch()).count());
        int suffix = 1;
        const std::string baseId = id;
        while (m_customSpecs.count("procu:" + id) > 0) {
            id = baseId + "_" + std::to_string(suffix++);
        }
    }

    const std::string ref = "procu:" + id;
    const std::string group = au3::trc("midi-instrument", "Custom tones");
    const std::string color = colorHex.empty() ? "#61d9a4" : colorHex;
    const std::string cleanName = name.empty() ? ("Tone " + id) : name;

    m_customSpecs[ref] = spec;
    bool found = false;
    for (auto& e : m_customEntries) {
        if (e.ref == ref) {
            e.name = cleanName;
            e.colorHex = color;
            found = true;
            break;
        }
    }
    if (!found) {
        m_customEntries.push_back({ ref, cleanName, group, color, 0, 0, false, true });
    }

    if (!m_userPresetDir.empty()) {
        std::error_code ec;
        std::filesystem::create_directories(m_userPresetDir, ec);
        std::ofstream out(m_userPresetDir + "/" + id + ".json");
        if (out) {
            out.precision(8);
            out << "{\n";
            out << "  \"id\": \"" << escapeJson(id) << "\",\n";
            out << "  \"name\": \"" << escapeJson(cleanName) << "\",\n";
            out << "  \"color\": \"" << escapeJson(color) << "\",\n";
            for (int h = 0; h < 6; ++h) {
                out << "  \"h" << (h + 1) << "\": " << spec.harmonics[h] << ",\n";
            }
            out << "  \"attack\": " << spec.attackSec << ",\n";
            out << "  \"decay\": " << spec.decayRate << ",\n";
            out << "  \"sustain\": " << spec.sustain << ",\n";
            out << "  \"release\": " << spec.releaseSec << ",\n";
            out << "  \"vibRate\": " << spec.vibratoRate << ",\n";
            out << "  \"vibDepth\": " << spec.vibratoDepth << ",\n";
            out << "  \"detune\": " << spec.detuneRatio << ",\n";
            out << "  \"unison\": " << spec.unisonMix << "\n";
            out << "}\n";
        }
    }

    rebuildEntries();
    notifyListeners();
    return ref;
}

bool InstrumentCatalog::getCustomToneSpec(const std::string& ref, MidiInstrumentSpec& specOut, std::string* colorHexOut) const
{
    auto it = m_customSpecs.find(ref);
    if (it == m_customSpecs.end()) {
        return false;
    }
    specOut = it->second;
    if (colorHexOut) {
        *colorHexOut = colorForRef(ref);
    }
    return true;
}

void InstrumentCatalog::addListener(void* key, std::function<void()> fn)
{
    m_listeners.emplace_back(key, std::move(fn));
}

void InstrumentCatalog::removeListener(void* key)
{
    m_listeners.erase(std::remove_if(m_listeners.begin(), m_listeners.end(),
                                     [key](const auto& p) { return p.first == key; }), m_listeners.end());
}

void InstrumentCatalog::notifyListeners()
{
    for (const auto& p : m_listeners) {
        if (p.second) {
            p.second();
        }
    }
}

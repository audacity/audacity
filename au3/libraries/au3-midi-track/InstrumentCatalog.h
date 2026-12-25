/*
 * Software instrument catalog: SoundFont presets (GM and user-uploaded .sf2)
 * plus procedural synth presets (built-in and user-generated custom tones).
 */
#pragma once

#include <functional>
#include <map>
#include <string>
#include <vector>

#include "MidiInstrumentSpec.h"

struct MIDI_TRACK_API MidiInstrumentEntry
{
    std::string ref;        //!< "sf:<sfontKey>:<bank>:<prog>", "proc:<n>" or "procu:<id>"
    std::string name;       //!< Display name (UTF-8)
    std::string group;      //!< Logical group (e.g. "General MIDI", soundfont name, "Synth presets", "Custom tones")
    std::string colorHex;   //!< "#rrggbb" swatch color
    int gmProgram = 0;      //!< Program number for SMF program-change export
    int bank = 0;           //!< SoundFont bank (0 for non-SF)
    bool isSoundFont = false;
    bool isCustom = false;
};

class MIDI_TRACK_API InstrumentCatalog
{
public:
    static InstrumentCatalog& instance();

    //! Configure directories for user .sf2 SoundFonts and custom tone .json presets (idempotent).
    void setUserDirectories(const std::string& soundFontsDir, const std::string& presetsDir);
    std::string userSoundFontsDir() const { return m_userSfDir; }
    std::string userPresetsDir() const { return m_userPresetDir; }

    void initialize();

    const std::vector<MidiInstrumentEntry>& entries() const { return m_entries; }
    const MidiInstrumentEntry* findEntry(const std::string& ref) const;

    std::string defaultInstrumentRef() const;
    std::string normalizeInstrumentRef(const std::string& ref) const;
    std::string nameForRef(const std::string& ref) const;
    std::string colorForRef(const std::string& ref) const;
    int gmProgramForRef(const std::string& ref) const;

    bool isSoundFontRef(const std::string& ref) const;
    bool resolveSoundFontRef(const std::string& ref, std::string& sfPathOut, int& bankOut, int& progOut) const;
    std::string defaultGmSoundFontPath() const { return m_defaultGmSfPath; }

    bool getProceduralSpec(const std::string& ref, MidiInstrumentSpec& specOut) const;
    std::vector<MidiInstrumentEntry> entriesForGroup(const std::string& group) const;
    std::vector<std::string> groupNamesInOrder() const;

    //! Copies an .sf2 file into the user SoundFonts directory and loads its presets.
    bool importSoundFontFile(const std::string& srcPath, std::vector<std::string>* importedRefsOut = nullptr);
    void reloadUserFiles();

    //! Saves (or updates) a custom procedural tone preset and persists it to .json in the user preset folder.
    std::string saveCustomTone(const std::string& name, const MidiInstrumentSpec& spec, const std::string& colorHex,
                               const std::string& existingRef = "");
    bool getCustomToneSpec(const std::string& ref, MidiInstrumentSpec& specOut, std::string* colorHexOut = nullptr) const;

    void addListener(void* key, std::function<void()> fn);
    void removeListener(void* key);

    static std::string makeSfRef(const std::string& sfontKey, int bank, int prog);

private:
    InstrumentCatalog() = default;

    void loadUserSoundFontPresets();
    void loadCustomPresetsFromDisk();
    void rebuildEntries();
    void notifyListeners();

    bool m_initialized = false;
    bool m_userDirsExplicitlySet = false;
    std::string m_userSfDir;
    std::string m_userPresetDir;
    std::string m_defaultGmSfPath;

    std::vector<MidiInstrumentEntry> m_gmEntries;
    std::vector<MidiInstrumentEntry> m_userSfEntries;
    std::vector<MidiInstrumentEntry> m_procEntries;
    std::vector<MidiInstrumentEntry> m_customEntries;
    std::map<std::string, MidiInstrumentSpec> m_customSpecs;
    std::vector<MidiInstrumentEntry> m_entries;

    std::vector<std::pair<void*, std::function<void()>>> m_listeners;
};

namespace au3_midi
{
//! Parse a SoundFont ref of the form sf:<key>:<bank>:<prog>
bool parseSfRef(const std::string& ref, std::string& keyOut, int& bankOut, int& progOut);
}

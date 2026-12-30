/*
* Audacity: A Digital Audio Editor
*/
#include "aboutmodel.h"

#include <QApplication>
#include <QClipboard>
#include <QUrl>
#include <QVariantList>

#include "framework/global/translation.h"

using namespace muse;
using namespace au::appshell;

namespace {
struct CreditEntry {
    const char* name;
    const char* role;
    const char* handle = nullptr;
};

struct LibraryEntry {
    const char* name;
    const char* url;
};

struct ThanksEntry {
    const char* name;
};

constexpr const char* QUALITY_ASSURANCE = QT_TRANSLATE_NOOP("appshell/about", "quality assurance");
constexpr const char* DEVELOPER = QT_TRANSLATE_NOOP("appshell/about", "developer");
constexpr const char* DESIGNER = QT_TRANSLATE_NOOP("appshell/about", "designer");
constexpr const char* AUDIO_DEVELOPER = QT_TRANSLATE_NOOP("appshell/about", "audio developer");
constexpr const char* CO_FOUNDER_AND_DEVELOPER = QT_TRANSLATE_NOOP("appshell/about", "co-founder and developer");
constexpr const char* DOCUMENTATION_AND_SUPPORT = QT_TRANSLATE_NOOP("appshell/about", "documentation and support");
constexpr const char* EFFECTS_PRESETS = QT_TRANSLATE_NOOP("appshell/about", "effects presets");
constexpr const char* TESTER = QT_TRANSLATE_NOOP("appshell/about", "tester");
constexpr const char* PROJECT_MANAGER = QT_TRANSLATE_NOOP("appshell/about", "project manager");
constexpr const char* DOCUMENTATION_AND_SUPPORT_FRENCH = QT_TRANSLATE_NOOP("appshell/about", "documentation and support, French");
constexpr const char* SYSTEM_ADMINISTRATION = QT_TRANSLATE_NOOP("appshell/about", "system administration");
constexpr const char* QA_TESTER_DOCUMENTATION_AND_SUPPORT = QT_TRANSLATE_NOOP("appshell/about", "QA tester, documentation and support");
constexpr const char* ACCESSIBILITY_ADVISOR = QT_TRANSLATE_NOOP("appshell/about", "accessibility advisor");
constexpr const char* GRAPHIC_ARTIST = QT_TRANSLATE_NOOP("appshell/about", "graphic artist");
constexpr const char* COMPOSER = QT_TRANSLATE_NOOP("appshell/about", "composer");
constexpr const char* NYQUIST_PLUG_INS = QT_TRANSLATE_NOOP("appshell/about", "Nyquist plug-ins");
constexpr const char* WEB_DEVELOPER = QT_TRANSLATE_NOOP("appshell/about", "web developer");
constexpr const char* GRAPHICS = QT_TRANSLATE_NOOP("appshell/about", "graphics");

constexpr CreditEntry sTeamMembers[] =  {
    { "dozzzzer", QUALITY_ASSURANCE },
    { "Igor Korsukov", DEVELOPER },
    { "Jessica Williamson", DESIGNER },
    { "Paul Martin", AUDIO_DEVELOPER, "@luapmartin" },
    { "Alexander Dawson", DESIGNER },
    { "Gabriel Sartori", DEVELOPER },
    { "Yana Larina", PROJECT_MANAGER },
    { "Matthieu Hodgkinson", AUDIO_DEVELOPER },
    { "Dmitry Makarenko", DEVELOPER },
    { "Elnur Ismailzada", DEVELOPER },
    { "Johan Althoff", DESIGNER },
    { "Martin Keary", nullptr },
    { "Grzegorz Wojciechowski", DEVELOPER },
    { "Antons \xc4\x8cinakovs", QUALITY_ASSURANCE }
};

constexpr CreditEntry sEmeritusTeam[] = {
    { "Gale Andrews", QUALITY_ASSURANCE },
    { "Richard Ash", DEVELOPER },
    { "Christian Brochec", DOCUMENTATION_AND_SUPPORT_FRENCH },
    { "Matt Brubeck", DEVELOPER },
    { "Arturo \"Buanzo\" Busleiman", SYSTEM_ADMINISTRATION },
    { "Michael Chinen", DEVELOPER },
    { "James Crook", DEVELOPER },
    { "Roger Dannenberg", CO_FOUNDER_AND_DEVELOPER },
    { "Steve Daulton", nullptr },
    { "Al Dimond", DEVELOPER },
    { "Benjamin Drung", DEVELOPER },
    { "Joshua Haberman", DEVELOPER },
    { "Ruslan Ijbulatov", DEVELOPER },
    { "Vaughan Johnson", DEVELOPER },
    { "Greg Kozikowski", DOCUMENTATION_AND_SUPPORT },
    { "Paul Licameli", DEVELOPER },
    { "Leland Lucius", DEVELOPER },
    { "Dominic Mazzoni", CO_FOUNDER_AND_DEVELOPER },
    { "Markus Meyer", DEVELOPER },
    { "Monty Montgomery", DEVELOPER },
    { "Shane Mueller", DEVELOPER },
    { "Tony Oetzmann", DOCUMENTATION_AND_SUPPORT },
    { "Alexandre Prokoudine", DOCUMENTATION_AND_SUPPORT },
    { "Peter Sampson", QA_TESTER_DOCUMENTATION_AND_SUPPORT },
    { "Martyn Shaw", DEVELOPER },
    { "Dmitry Vedenko", DEVELOPER },
    { "Bill Wharrie", DOCUMENTATION_AND_SUPPORT },
    { "Casper Jeukendrup", DEVELOPER }
};

constexpr CreditEntry sContributors[] = {
    { "Leo Wattenberg", DESIGNER },
    { "Peter Jonas", DEVELOPER },
    { "Lynn Allan", DEVELOPER },
    { "Brian Armstrong", DEVELOPER },
    { "David Avery", DEVELOPER },
    { "David Bailes", ACCESSIBILITY_ADVISOR },
    { "Brian Beard (Kurtsley)", DEVELOPER },
    { "William Bland", DEVELOPER },
    { "Sami Boukortt", DEVELOPER },
    { "Jeremy R. Brown", DEVELOPER },
    { "Alex S. Brown", DEVELOPER },
    { "David Bryant", DEVELOPER },
    { "Chris Cannam", DEVELOPER },
    { "Subhradeep Chakraborty", DEVELOPER },
    { "Cory Cook", DEVELOPER },
    { "Craig DeForest", DEVELOPER },
    { "Edgar Franke (Edgar-RFT)", DEVELOPER },
    { "Anton Gerasimov", DEVELOPER },
    { "Mitch Golden", DEVELOPER },
    { "Brian Gunlogson", DEVELOPER },
    { "Gonzalo Guzm\xc3\xa1n", DOCUMENTATION_AND_SUPPORT },
    { "Andrew Hallendorff", DEVELOPER },
    { "Robert H\xc3\xa4nggi", DEVELOPER },
    { "Jouni Helminen", DESIGNER },
    { "Daniel Horgan", DEVELOPER },
    { "David Hostetler", DEVELOPER },
    { "Edward Hui", DEVELOPER },
    { "Vladislav Isaev", EFFECTS_PRESETS },
    { "Marek Iwaszkiewicz", EFFECTS_PRESETS },
    { "Steve Jolly", DEVELOPER },
    { "Steven Jones", DEVELOPER },
    { "Henric Jungheim", DEVELOPER },
    { "Myungchul Keum", DEVELOPER },
    { "Arun Kishore", DEVELOPER },
    { "Paul Livesey", DEVELOPER },
    { "Harvey Lubin", GRAPHIC_ARTIST },
    { "Max Maisel", DEVELOPER },
    { "Pietro Marcello", DEVELOPER },
    { "Greg Mekkes", DEVELOPER },
    { "Abe Milde", DEVELOPER },
    { "Ryan Miller", TESTER },
    { "Paul Nasca", DEVELOPER },
    { "Clayton Otey", DEVELOPER },
    { "Pavel Penikov", TESTER },
    { "Mark Phillips", DEVELOPER },
    { "Andr\xc3\xa9 Pinto", DEVELOPER },
    { "Pokechu22", DEVELOPER },
    { "Jean Claude Risset", COMPOSER },
    { "RuRo", DEVELOPER },
    { "Augustus Saunders", DEVELOPER },
    { "Benjamin Schwartz", DEVELOPER },
    { "Cliff Scott", TESTER },
    { "David R. Sky", NYQUIST_PLUG_INS },
    { "Joe Souza", DEVELOPER },
    { "K. Soze", DEVELOPER },
    { "Rob Sykes", DEVELOPER },
    { "Mike Underwood", DEVELOPER },
    { "Philip Van Baren", DEVELOPER },
    { "Salvo Ventura", DEVELOPER },
    { "Darrell Walisser", DEVELOPER },
    { "Jun Wan", DEVELOPER },
    { "Daniel Winzen", DEVELOPER },
    { "Tom Woodhams", DEVELOPER },
    { "Mark Young", DEVELOPER },
    { "Wing Yu", DEVELOPER },
};

constexpr CreditEntry sGraphics[] = {
    { "Shinta Carolinasari", WEB_DEVELOPER },
    { "Bayu Rizaldhan Rayes", GRAPHICS },
};

constexpr LibraryEntry sLibraries[] = {
    { "expat", "https://libexpat.github.io/" },
    { "FLAC", "https://xiph.org/flac/" },
    { "LAME", "http://lame.sourceforge.net/" },
    { "libsndfile", "http://www.mega-nerd.com/libsndfile/" },
    { "libsoxr", "https://sourceforge.net/p/soxr/wiki/Home/" },
    { "lv2", "http://lv2plug.in/" },
    { "Nyquist", "https://www.cs.cmu.edu/~music/nyquist/" },
    { "Ogg Vorbis", "https://xiph.org/vorbis/" },
    { "PortAudio", "http://www.portaudio.com/" },
    { "PortMidi", "http://www.portmedia.sourceforge.net/portmidi/" },
    { "portsmf", "https://sourceforge.net/p/portmedia/wiki/portsmf/" },
    { "sbsms", "http://sbsms.sourceforge.net/" },
    { "SoundTouch", "https://www.surina.net/soundtouch/" },
    { "TwoLAME", "http://www.twolame.org/" },
    { "Vamp", "http://www.vamp-plugins.org/" },
    { "wxWidgets", "https://wxwidgets.org/" },
};

constexpr ThanksEntry sThanks[] = {
    { "Dave Beydler" },
    { "Brian Cameron" },
    { "Jason Cohen" },
    { "Dave Fancella" },
    { "Steve Harris" },
    { "Daniel James" },
    { "Daniil Kolpakov" },
    { "Robert Leidle" },
    { "Logan Lewis" },
    { "David Luff" },
    { "Jason Pepas" },
    { "Jonathan Ryshpan" },
    { "Michael Schwendt" },
    { "Patrick Shirkey" },
    { "Tuomas Suutari" },
    { "Mark Tomlinson" },
    { "David Topper" },
    { "Rudy Trubitt" },
    { "StreetIQ.com" },
    { "UmixIt Technologies, LLC" },
    { "Verilogix, Inc." },
};

QVariantMap makeCredit(const CreditEntry& e)
{
    QVariantMap m;
    m["name"] = QString::fromUtf8(e.name);
    QString role = e.role ? muse::qtrc("appshell/about", e.role) : QString();
    if (e.handle) {
        role += ", " + QString::fromUtf8(e.handle);
    }
    m["role"] = role;
    m["url"]  = QString();
    return m;
}

QVariantMap makeCredit(const LibraryEntry& e)
{
    QVariantMap m;
    m["name"] = QString::fromUtf8(e.name);
    m["role"] = QString();
    m["url"]  = QString::fromUtf8(e.url);
    return m;
}

QVariantMap makeCredit(const ThanksEntry& e)
{
    QVariantMap m;
    m["name"] = QString::fromUtf8(e.name);
    m["role"] = QString();
    m["url"]  = QString();
    return m;
}

template<typename ArrayTypes>
QVariantList buildCredits(const ArrayTypes& entries)
{
    QVariantList list;
    for (const auto& e : entries) {
        list.append(makeCredit(e));
    }
    return list;
}

QVariantMap makeSection(const char* title, const QVariantList& credits)
{
    QVariantMap s;
    s["title"]   = muse::qtrc("appshell/about", title);
    s["credits"] = credits;
    return s;
}

QVariantMap makeSection(const char* title, const char* subtitle, const QVariantList& credits)
{
    QVariantMap s;
    s["title"]   = muse::qtrc("appshell/about", title);
    s["subtitle"] = muse::qtrc("appshell/about", subtitle);
    s["credits"] = credits;
    return s;
}

QVariantMap makeSection(const char* title, QString rawCredit)
{
    QVariantMap rawCreditMap;
    rawCreditMap["raw"] = rawCredit;

    QVariantMap s;
    s["title"]   = muse::qtrc("appshell/about", title);
    s["credits"] = QVariantList{
        rawCreditMap
    };
    return s;
}
}

AboutModel::AboutModel(QObject* parent)
    : QObject(parent), muse::Contextable(muse::iocCtxForQmlObject(this))
{
}

QString AboutModel::appVersion() const
{
    const QString version = QString::fromStdString(
        (application()->fullVersion().toString() + u"." + application()->build()).toStdString());
    return application()->unstable()
           ? muse::qtrc("appshell/about", "Unstable prerelease for %1").arg(version)
           : version;
}

QString AboutModel::appRevision() const
{
    return QString::fromStdString(configuration()->appRevision());
}

QVariantMap AboutModel::appUrl() const
{
    QUrl url(QString::fromStdString(configuration()->appUrl()));
    return makeUrl(url, false);
}

QVariantMap AboutModel::forumUrl() const
{
    QUrl url(QString::fromStdString(configuration()->forumUrl()));
    return makeUrl(url);
}

QVariantMap AboutModel::contributionUrl() const
{
    QUrl url(QString::fromStdString(configuration()->contributionUrl()));
    return makeUrl(url);
}

QVariantMap AboutModel::privacyPolicyUrl() const
{
    QUrl url(QString::fromStdString(updateConfiguration()->privacyPolicyUrl()));
    return makeUrl(url);
}

void AboutModel::copyRevisionToClipboard() const
{
    QApplication::clipboard()->setText(
        QString("OS: %1, Arch.: %2, Audacity version (%3-bit): %4-%5, revision: github-audacity-audacity-%6")
        .arg(QSysInfo::prettyProductName()
             + ((QSysInfo::productType() == "windows" && (QSysInfo::productVersion() == "10" || QSysInfo::productVersion() == "11"))
                ? " or later" : ""))
        .arg(QSysInfo::currentCpuArchitecture())
        .arg(QSysInfo::WordSize)
        .arg(application()->fullVersion().toString())
        .arg(application()->build())
        .arg(application()->revision()));
}

void AboutModel::toggleDevMode()
{
    globalConfiguration()->setDevModeEnabled(!globalConfiguration()->devModeEnabled());
}

QVariantList AboutModel::creditList() const
{
    static const QVariantList cached = [] {
        QVariantList creditList = {
            makeSection(QT_TRANSLATE_NOOP("appshell/about", "Audacity Team Members"), buildCredits(sTeamMembers)),
            makeSection(QT_TRANSLATE_NOOP("appshell/about", "Emeritus"),
                        QT_TRANSLATE_NOOP("appshell/about", "Distinguished Audacity Team members, not currently active"),
                        buildCredits(sEmeritusTeam)),
            makeSection(QT_TRANSLATE_NOOP("appshell/about", "Contributors"), buildCredits(sContributors)),
            makeSection(QT_TRANSLATE_NOOP("appshell/about", "Website and Graphics"), buildCredits(sGraphics)),
        };

        /* i18n-hint: Replace this with the names of the translators for your language.
            This will appear in the Translators section of the About dialog.
            For example: "French translation by Jane Doe<br>John Smith"
            Leave untranslated to hide the Translators section. */
        QString translationCredits = muse::qtrc("appshell/about", "translator_credits");
        if (translationCredits != "translator_credits") {
            creditList.append(makeSection(QT_TRANSLATE_NOOP("appshell/about", "Translators"), translationCredits));
        }

        creditList.append(makeSection(QT_TRANSLATE_NOOP("appshell/about", "Libraries"),
                                      QT_TRANSLATE_NOOP("appshell/about", "Audacity includes code from the following projects:"),
                                      buildCredits(sLibraries)));
        creditList.append(makeSection(QT_TRANSLATE_NOOP("appshell/about", "Special Thanks"), buildCredits(sThanks)));
        return creditList;
    }();
    return cached;
}

QVariantMap AboutModel::makeUrl(const QUrl& url, bool showPath) const
{
    QVariantMap urlMap;
    urlMap["url"] = url.toString();
    urlMap["displayName"] = showPath ? url.host() + url.path() : url.host();

    return urlMap;
}

QString AboutModel::gplText() const
{
    static const QString gplText = [this] {
        auto result = fileSystem()->readFile(":/resources/gpl-30.html");
        if (!result.ret) {
            return QString{};
        }
        return QString::fromUtf8(result.val.constChar(), static_cast<qsizetype>(result.val.size()));
    }();

    return gplText;
}

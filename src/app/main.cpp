/*
 * Audacity: A Digital Audio Editor
 */

#include <QApplication>
#include <QIcon>
#include <QStyleHints>
#include <QTextCodec>

#include <csignal>

#include "appfactory.h"
#include "commandlineparser.h"
#include "log.h"

#include "framework/global/internal/applicationeventcontroller.h"
#include "framework/multiwindows/singleinstance.h"

#include "muse_framework_config.h"

#if (defined (_MSCVER) || defined (_MSC_VER))
#include <vector>
#include <algorithm>
#include <windows.h>
#include <shellapi.h>
#endif

static void app_init_qrc()
{
    Q_INIT_RESOURCE(app);
}

#ifndef MU_BUILD_CRASHPAD_CLIENT
static void crashCallback(int signum)
{
    const char* signame = "UNKNOWN SIGNAME";
    const char* sigdescript = "";
    switch (signum) {
    case SIGILL:
        signame = "SIGILL";
        sigdescript = "Illegal Instruction";
        break;
    case SIGSEGV:
        signame = "SIGSEGV";
        sigdescript =  "Invalid memory reference";
        break;
    }
    LOGE() << "Oops! Application crashed with signal: [" << signum << "] " << signame << "-" << sigdescript;
    exit(EXIT_FAILURE);
}

#endif

#ifdef Q_OS_WIN
#include "winleaktracker.h"
#endif

int main(int argc, char** argv)
{
#ifndef MUSE_MODULE_DIAGNOSTICS_CRASHPAD_CLIENT
    signal(SIGSEGV, crashCallback);
    signal(SIGILL, crashCallback);
    signal(SIGFPE, crashCallback);
#endif

    // ====================================================
    // Setup global Qt application variables
    // ====================================================
    app_init_qrc();

    qputenv("QT_STYLE_OVERRIDE", "Fusion");
    qputenv("QML_DISABLE_DISK_CACHE", "true");

    // HACK: Workaround for crash MuseScore #28840. This disables the incremental GC
    if (!qEnvironmentVariableIsSet("QV4_GC_TIMELIMIT")) {
        qputenv("QV4_GC_TIMELIMIT", "0");
    }

#if QT_VERSION >= QT_VERSION_CHECK(6, 6, 0)
    if (!qEnvironmentVariableIsSet("QT_QUICK_FLICKABLE_WHEEL_DECELERATION")) {
        qputenv("QT_QUICK_FLICKABLE_WHEEL_DECELERATION", "5000");
    }
#endif

#ifdef Q_OS_LINUX
    if (qEnvironmentVariable("AU_QT_QPA_PLATFORM") != "offscreen") {
        qputenv("QT_QPA_PLATFORMTHEME", "gtk3");
    }

    //! NOTE Prefer native Wayland, falling back to X11 (xcb) when no Wayland
    //! compositor is available. An explicit QT_QPA_PLATFORM (or AU_QT_QPA_PLATFORM)
    //! from the user is respected, e.g. QT_QPA_PLATFORM=xcb to force X11/XWayland.
    if (qEnvironmentVariable("AU_QT_QPA_PLATFORM") == "" && !qEnvironmentVariableIsSet("QT_QPA_PLATFORM")) {
        qputenv("QT_QPA_PLATFORM", "wayland;xcb");
    }
#endif

    const char* appName;
#ifdef MUSE_APP_UNSTABLE
    appName  = "Audacity4Development";
#else
    appName  = "Audacity4";
#endif

#ifdef Q_OS_WIN
    // NOTE: There are some problems with rendering the application window on some integrated graphics processors
    //       see https://github.com/musescore/MuseScore/issues/8270
    QCoreApplication::setAttribute(Qt::AA_UseOpenGLES);

    if (!qEnvironmentVariableIsSet("QT_OPENGL_BUGLIST")) {
        qputenv("QT_OPENGL_BUGLIST", ":/resources/win_opengl_buglist.json");
    }
#endif
    QGuiApplication::styleHints()->setMousePressAndHoldInterval(250);

    QCoreApplication::setApplicationName(appName);
    QCoreApplication::setOrganizationName("Audacity");
    QCoreApplication::setOrganizationDomain("audacityteam.org");
    QCoreApplication::setApplicationVersion(MUSE_APP_VERSION);

#if !defined(Q_OS_WIN) && !defined(Q_OS_DARWIN) && !defined(Q_OS_WASM)
#ifndef MUSE_APP_INSTALL_SUFFIX
#define MUSE_APP_INSTALL_SUFFIX ""
#endif
    // Any OS that uses Freedesktop.org Desktop Entry Specification (e.g. Linux, BSD)
    QGuiApplication::setDesktopFileName("org.audacityteam.Audacity" MUSE_APP_INSTALL_SUFFIX ".desktop");
#endif

    // Force the 8-bit text encoding to UTF-8. This is the default encoding on all supported platforms except for MSVC under Windows, which
    // would otherwise default to the local ANSI code page and cause corruption of any non-ANSI Unicode characters in command-line arguments.
    QTextCodec::setCodecForLocale(QTextCodec::codecForName("UTF-8"));

#if (defined (_MSCVER) || defined (_MSC_VER))
    // On MSVC under Windows, we need to manually retrieve the command-line arguments and convert them from UTF-16 to UTF-8.
    // This prevents data loss if there are any characters that wouldn't fit in the local ANSI code page.
    int argcUTF16 = 0;
    LPWSTR* argvUTF16 = CommandLineToArgvW(GetCommandLineW(), &argcUTF16);

    std::vector<QByteArray> argvUTF8Q;
    std::for_each(argvUTF16, argvUTF16 + argcUTF16, [&argvUTF8Q](const auto& arg) {
        argvUTF8Q.emplace_back(QString::fromUtf16(reinterpret_cast<const char16_t*>(arg), -1).toUtf8());
    });

    LocalFree(argvUTF16);

    std::vector<char*> argvUTF8;
    for (auto& arg : argvUTF8Q) {
        argvUTF8.push_back(arg.data());
    }

    // Don't use the arguments passed to main(), because they're in the local ANSI code page.
    Q_UNUSED(argc);
    Q_UNUSED(argv);

    int argcFinal = argcUTF16;
    char** argvFinal = argvUTF8.data();
#else

    int argcFinal = argc;
    char** argvFinal = argv;

#endif

    // ====================================================
    // Parse command line options
    // ====================================================
    au::app::CommandLineParser commandLineParser;
    commandLineParser.init();
    commandLineParser.parse(argcFinal, argvFinal);

    if (commandLineParser.options()->app.version) {
        commandLineParser.printVersion();
        return 0;
    }

    if (commandLineParser.options()->app.longVersion) {
        commandLineParser.printLongVersion();
        return 0;
    }

#ifdef Q_OS_WIN
    if (commandLineParser.options()->app.memoryLeakReport) {
        au::app::winleaktracker::install();
    }
#endif

    // ====================================================
    // Create QApplication based on run mode
    // ====================================================
    QCoreApplication* qApplication = nullptr;

    if (commandLineParser.runMode() == muse::IApplication::RunMode::AudioPluginRegistration) {
        qApplication = new QCoreApplication(argcFinal, argvFinal);
    } else {
        if (!qEnvironmentVariableIsSet("AU_ALLOW_MULTIPLE_PROCESSES")) {
            QStringList forwardedArgs;
            forwardedArgs.reserve(argcFinal - 1);
            for (int i = 1; i < argcFinal; ++i) {
                forwardedArgs.append(QString::fromUtf8(argvFinal[i]));
            }
            if (muse::mi::activateExistingInstance(QString::fromLatin1(appName), forwardedArgs)) {
                LOGI() << "existing Audacity instance activated";
                LOGI() << "exiting";
                return 0;
            }
        }

        QApplication* guiApp = new QApplication(argcFinal, argvFinal);
        guiApp->setQuitOnLastWindowClosed(false);
#ifdef Q_OS_LINUX
        QGuiApplication::setWindowIcon(QIcon(":/resources/appIcon.png"));
#endif
        qApplication = guiApp;
    }

    //! NOTE On macOS files and urls (e.g. from a browser) are opened with QEvent::FileOpen.
    //! It may come before the application is set up, so the controller is created as early as possible
    //! and keeps the event until the context can handle it
    auto eventController = std::make_shared<muse::ApplicationEventController>();
    eventController->setPendingEventTypes({ QEvent::FileOpen });

    commandLineParser.processBuiltinArgs(*qApplication);

    // ====================================================
    // Create and run the application
    // ====================================================
    au::app::AppFactory factory;
    std::shared_ptr<muse::IApplication> app = factory.newApp(commandLineParser.options(), eventController);

    app->setup();

    app->setupNewContext();

    int code = qApplication->exec();

    app->finish();

    delete qApplication;

    LOGI() << "Goodbye!! code: " << code;
    return code;
}

/*
 * Audacity: A Digital Audio Editor
 */
#include "../../customschemeregistrar.h"

#include <QCoreApplication>
#include <QDir>
#include <QFile>
#include <QProcess>
#include <QSaveFile>
#include <QStandardPaths>

#include "framework/global/log.h"

//! Writes <XDG_DATA_HOME>/applications/<scheme>-url-handler.desktop
// Existing file is overwritten, so the last started instance is used

namespace {
QString quotedExecArgument(const QString& arg)
{
    QString escaped;
    for (const QChar c : arg) {
        if (c == u'"' || c == u'`' || c == u'$' || c == u'\\') {
            escaped += u'\\';
        }
        escaped += c;
    }
    escaped.replace(u'\\', QStringLiteral("\\\\"));
    escaped.replace(u'%', QStringLiteral("%%"));
    return u'"' + escaped + u'"';
}

QString programPath()
{
    // If the app started from AppImage use it as the program path,
    // otherwise use executable path

    const QString program = QCoreApplication::applicationFilePath();

    const QString appDir = qEnvironmentVariable("APPDIR");
    const QString appImage = qEnvironmentVariable("APPIMAGE");
    if (!appDir.isEmpty() && !appImage.isEmpty() && program.startsWith(appDir + u'/')) {
        return appImage;
    }

    return program;
}

void updateDesktopDatabase(const QString& dirPath)
{
    const QString tool = QStandardPaths::findExecutable(QStringLiteral("update-desktop-database"));
    if (tool.isEmpty()) {
        return;
    }

    //! Reset LD_LIBRARY_PATH to system one, in case it was overriden by the AppImage
    QProcessEnvironment env = QProcessEnvironment::systemEnvironment();
    if (env.contains(QStringLiteral("APPIMAGE_ORIGINAL_LD_LIBRARY_PATH"))) {
        env.insert(QStringLiteral("LD_LIBRARY_PATH"), env.value(QStringLiteral("APPIMAGE_ORIGINAL_LD_LIBRARY_PATH")));
    } else if (env.contains(QStringLiteral("APPDIR"))) {
        env.remove(QStringLiteral("LD_LIBRARY_PATH"));
    }

    QProcess process;
    process.setProgram(tool);
    process.setArguments({ dirPath });
    process.setProcessEnvironment(env);
    process.startDetached();
}

bool isInMimeCache(const QString& dirPath, const QString& scheme, const QString& desktopId)
{
    QFile cache(dirPath + QStringLiteral("/mimeinfo.cache"));
    if (!cache.open(QIODevice::ReadOnly)) {
        return false;
    }

    const QByteArray key = "x-scheme-handler/" + scheme.toUtf8() + '=';
    while (!cache.atEnd()) {
        const QByteArray line = cache.readLine().trimmed();
        if (line.startsWith(key)) {
            return line.mid(key.size()).split(';').contains(desktopId.toUtf8());
        }
    }

    return false;
}
}

namespace au::au3cloud {
bool registerCustomScheme(const QString& scheme)
{
    const QString dirPath = QStandardPaths::writableLocation(QStandardPaths::ApplicationsLocation);
    if (dirPath.isEmpty()) {
        LOGE() << "registerCustomScheme: no applications directory";
        return false;
    }

    // Create minimal desktop file that is sufficient for the browser integration
    const QString fileName = scheme + QStringLiteral("-url-handler.desktop");
    const QString filePath = dirPath + u'/' + fileName;
    const QByteArray content = QStringLiteral(
        "[Desktop Entry]\n"
        "Type=Application\n"
        "Name=Audacity 4\n"
        "Exec=%1 -u %u\n"
        "MimeType=x-scheme-handler/%2;\n"
        "NoDisplay=true\n"
        "Terminal=false\n")
                               .arg(quotedExecArgument(programPath()), scheme)
                               .toUtf8();

    QFile existing(filePath);
    if (existing.open(QIODevice::ReadOnly) && existing.readAll() == content) {
        if (!isInMimeCache(dirPath, scheme, fileName)) {
            updateDesktopDatabase(dirPath);
        }
        return true;
    }
    existing.close();

    QSaveFile file(filePath);
    if (!QDir().mkpath(dirPath)
        || !file.open(QIODevice::WriteOnly)
        || file.write(content) != content.size()
        || !file.commit()) {
        LOGE() << "registerCustomScheme: failed to write " << filePath;
        return false;
    }

    updateDesktopDatabase(dirPath);
    return true;
}
}

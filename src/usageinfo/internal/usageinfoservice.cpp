/*
* Audacity: A Digital Audio Editor
*/
#include "usageinfoservice.h"

#include <sstream>
#include <string_view>
#include <utility>

#include <QBuffer>
#include <QDir>
#include <QUuid>

#include "framework/global/io/file.h"
#include "framework/global/settings.h"
#include "framework/global/stringutils.h"
#include "framework/global/log.h"

using namespace muse;
using namespace au::usageinfo;

static const Settings::Key SEND_ANONYMOUS_USAGE_INFO_KEY("usageinfo", "application/sendAnonymousUsageInfo");
static const Settings::Key INSTANCE_ID_KEY("usageinfo", "application/instanceId");

static const QUrl UUID_OPT_OUT_URL("https://api.audio.com/analytics/audacity-uuid/opt-out");

void UsageInfoService::init()
{
    settings()->setDefaultValue(SEND_ANONYMOUS_USAGE_INFO_KEY, Val(false));
    settings()->setDefaultValue(INSTANCE_ID_KEY, Val(std::string()));

    if (getSendAnonymousUsageInfo()) {
        ensureInstanceIdCreated();
    }
}

bool UsageInfoService::isUsageInfoAvailable() const
{
    return true;
}

void UsageInfoService::setSendAnonymousUsageInfo(bool allow)
{
    if (allow == getSendAnonymousUsageInfo()) {
        return;
    }

    settings()->setSharedValue(SEND_ANONYMOUS_USAGE_INFO_KEY, Val(allow));

    if (allow) {
        ensureInstanceIdCreated();
    } else {
        sendOptOutRequest();
    }

    m_usageInfoChanged.notify();
}

bool UsageInfoService::getSendAnonymousUsageInfo() const
{
    return settings()->value(SEND_ANONYMOUS_USAGE_INFO_KEY).toBool();
}

std::string UsageInfoService::instanceId() const
{
    return settings()->value(INSTANCE_ID_KEY).toString();
}

void UsageInfoService::setUserId(const std::string& userId)
{
    m_userId = userId;
}

muse::async::Notification UsageInfoService::usageInfoChanged() const
{
    return m_usageInfoChanged;
}

std::vector<std::pair<std::string, std::string> > UsageInfoService::updateRequestParams() const
{
    std::vector<std::pair<std::string, std::string> > params;

    if (!getSendAnonymousUsageInfo()) {
        return params;
    }

    const std::string id = instanceId();
    if (id.empty()) {
        return params;
    }

    params.emplace_back("audacity-instance-id", id);

    if (!m_userId.empty()) {
        params.emplace_back("user_id", m_userId);
    }

    return params;
}

static std::string readAudacity3InstanceId()
{
    constexpr auto configFile = "/audacity/audacity.cfg";
#if defined(Q_OS_WIN)
    const std::string configDir = qEnvironmentVariable("APPDATA").toStdString();
#elif defined(Q_OS_MACOS)
    const std::string configDir = QDir::homePath().toStdString() + "/Library/Application Support";
#else
    std::string configDir = qEnvironmentVariable("XDG_CONFIG_HOME").toStdString();
    if (!configDir.starts_with('/')) {
        configDir = QDir::homePath().toStdString() + "/.config";
    }
#endif

    ByteArray data;
    if (configDir.empty() || !io::File::readFile(configDir + configFile, data)) {
        return {};
    }

    std::string contents(data.constChar(), data.size());
    constexpr std::string_view utf8Bom = "\xEF\xBB\xBF";
    if (contents.starts_with(utf8Bom)) {
        contents.erase(0, utf8Bom.size());
    }

    std::istringstream config(std::move(contents));
    constexpr std::string_view idPrefix = "InstanceId=";
    std::string id;
    bool enabled = false;
    for (std::string line; std::getline(config, line);) {
        strings::trim(line);
        if (line.starts_with('[')) {
            break;
        }
        if (line.starts_with("SendAnonymousUsageInfo=")) {
            if (line != "SendAnonymousUsageInfo=1") {
                return {};
            }
            enabled = true;
        } else if (line.starts_with(idPrefix)) {
            id = strings::toLower(line.substr(idPrefix.size()));
        }
    }

    if (!enabled || id.size() != 32 || id.find_first_not_of("0123456789abcdef") != std::string::npos
        || id == "00000000000000000000000000000000") {
        return {};
    }

    return id;
}

void UsageInfoService::ensureInstanceIdCreated()
{
    if (!instanceId().empty()) {
        return;
    }

    std::string uuid = readAudacity3InstanceId();
    if (uuid.empty()) {
        uuid = QUuid::createUuid().toByteArray(QUuid::Id128).toStdString();
    }

    settings()->setSharedValue(INSTANCE_ID_KEY, Val(uuid));
}

void UsageInfoService::sendOptOutRequest()
{
    const std::string uuid = instanceId();
    if (uuid.empty()) {
        return;
    }

    if (!m_networkManager) {
        m_networkManager = networkManagerCreator()->makeNetworkManager();
    }

    auto outgoingData = std::make_shared<QBuffer>();
    outgoingData->setData(QByteArray::fromStdString("{\"uuid\":\"" + uuid + "\"}"));

    network::RequestHeaders headers = networkConfiguration()->defaultHeaders("cloud");
    headers.knownHeaders[QNetworkRequest::ContentTypeHeader] = "application/json";

    RetVal<Progress> progress = m_networkManager->post(UUID_OPT_OUT_URL, outgoingData, nullptr, headers);
    if (!progress.ret) {
        LOGW() << "UUID opt-out request failed: " << progress.ret.toString();
        return;
    }

    progress.val.finished().onReceive(this, [outgoingData](const ProgressResult& res) {
        if (!res.ret) {
            LOGW() << "UUID opt-out request failed: " << res.ret.toString();
        }
    });
}

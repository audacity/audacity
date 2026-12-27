/*
* Audacity: A Digital Audio Editor
*/
#include "videopanelmenumodel.h"

#include "settings.h"
#include "translation.h"

#include "project/projectcommands.h"

#include "../videoattachpolicy.h"

using namespace au::video;
using namespace muse::uicomponents;

static const QString ATTACH_ITEM_ID("video-attach");
static const QString DETACH_ITEM_ID("video-detach");
static const QString SET_OFFSET_ITEM_ID("video-set-offset");
static const QString IMPORT_AUDIO_ITEM_ID("video-import-audio");
static const QString FULL_SCREEN_ITEM_ID("video-full-screen");
static const QString KEEP_UNDOCKED_ITEM_ID("video-keep-undocked");

static const muse::Settings::Key KEEP_UNDOCKED("video", "videoPanel/keepUndocked");
static const muse::Settings::Key UNDOCKED_ONCE("video", "videoPanel/undockedOnce");

VideoPanelMenuModel::VideoPanelMenuModel(QObject* parent)
    : AbstractMenuModel(parent)
{
    muse::settings()->setDefaultValue(KEEP_UNDOCKED, muse::Val(true));
    muse::settings()->setDefaultValue(UNDOCKED_ONCE, muse::Val(false));
    muse::settings()->valueChanged(KEEP_UNDOCKED).onReceive(this, [this](const muse::Val&) {
        emit keepUndockedChanged();
        load();
    });
}

void VideoPanelMenuModel::load()
{
    if (!m_subscribed && videoService() != nullptr) {
        // Rebuild whenever a video comes or goes, so the enabled state is not
        // frozen at whatever it was when the panel was first created.
        videoService()->attachedChanged().onNotify(this, [this]() {
            load();
        });
        m_subscribed = true;
    }

    // Rebuilt on every open, so "Set offset…" carries the current value and
    // both items disable themselves when there is nothing attached.
    const bool hasVideo = videoService() != nullptr && videoService()->isAttached();

    MenuItemList items;

    // Always available: with nothing attached this is the only way in from
    // the menu, and with something attached it replaces it, which is a normal
    // thing to want and is one click to undo with Detach.
    MenuItem* attachItem = new MenuItem(this);
    attachItem->setId(ATTACH_ITEM_ID);
    attachItem->setTitle(muse::TranslatableString("video", "Load video…"));
    attachItem->setEnabled(true);
    items << attachItem;

    MenuItem* offsetItem = new MenuItem(this);
    offsetItem->setId(SET_OFFSET_ITEM_ID);
    offsetItem->setTitle(muse::TranslatableString("video", "Set video offset…"));
    offsetItem->setEnabled(hasVideo);
    items << offsetItem;

    MenuItem* importAudioItem = new MenuItem(this);
    importAudioItem->setId(IMPORT_AUDIO_ITEM_ID);
    importAudioItem->setTitle(muse::TranslatableString("video", "Import audio from video"));
    importAudioItem->setEnabled(hasVideo);
    items << importAudioItem;

    MenuItem* detachItem = new MenuItem(this);
    detachItem->setId(DETACH_ITEM_ID);
    detachItem->setTitle(muse::TranslatableString("video", "Remove video"));
    detachItem->setEnabled(hasVideo);
    items << detachItem;

    MenuItem* fullScreenItem = new MenuItem(this);
    fullScreenItem->setId(FULL_SCREEN_ITEM_ID);
    fullScreenItem->setTitle(muse::TranslatableString("video", "Full screen"));
    fullScreenItem->setEnabled(hasVideo);
    items << fullScreenItem;

    MenuItem* keepUndockedItem = new MenuItem(this);
    keepUndockedItem->setId(KEEP_UNDOCKED_ITEM_ID);
    keepUndockedItem->setTitle(muse::TranslatableString("video", "Keep undocked"));
    keepUndockedItem->setCheckable(true);
    keepUndockedItem->setChecked(keepUndocked());
    items << keepUndockedItem;

    setItems(items);
}

bool VideoPanelMenuModel::keepUndocked() const
{
    return muse::settings()->value(KEEP_UNDOCKED).toBool();
}

void VideoPanelMenuModel::setKeepUndocked(bool keep)
{
    muse::settings()->setSharedValue(KEEP_UNDOCKED, muse::Val(keep));
}

bool VideoPanelMenuModel::undockedOnce() const
{
    return muse::settings()->value(UNDOCKED_ONCE).toBool();
}

void VideoPanelMenuModel::setUndockedOnce(bool undocked)
{
    if (undockedOnce() == undocked) {
        return;
    }

    muse::settings()->setSharedValue(UNDOCKED_ONCE, muse::Val(undocked));
    emit undockedOnceChanged();
}

void VideoPanelMenuModel::handleMenuItem(const QString& itemId)
{
    if (itemId == FULL_SCREEN_ITEM_ID) {
        emit fullScreenToggleRequested();
        return;
    }

    if (itemId == KEEP_UNDOCKED_ITEM_ID) {
        setKeepUndocked(!keepUndocked());
        return;
    }

    if (videoService() == nullptr) {
        return;
    }

    if (itemId == ATTACH_ITEM_ID) {
        attach();
        return;
    }

    if (itemId == IMPORT_AUDIO_ITEM_ID) {
        importAudio();
        return;
    }

    if (itemId == DETACH_ITEM_ID) {
        videoService()->detach();
        return;
    }

    if (itemId == SET_OFFSET_ITEM_ID) {
        if (interactive() != nullptr) {
            interactive()->open(muse::Uri("audacity://video/offset"));
        }
        return;
    }

    AbstractMenuModel::handleMenuItem(itemId);
}

void VideoPanelMenuModel::attach()
{
    if (interactive() == nullptr) {
        return;
    }

    const std::vector<std::string> filter {
        muse::trc("video", "Video files") + " (" + videoFileFilter() + ")"
    };

    const muse::io::path_t path = interactive()->selectOpeningFileSync(
        muse::trc("video", "Load video"), muse::io::path_t(), filter);

    if (path.empty()) {
        return;
    }

    videoService()->attach(path.toStdString());
}

void VideoPanelMenuModel::importAudio()
{
    commandDispatcher()->dispatch(project::PROJECT_IMPORT_COMMAND, {
        { project::PROJECT_FILES_PARAM, muse::Val(muse::ValList { muse::Val(videoService()->attachedPath()) }) }
    });
}

/*
* Audacity: A Digital Audio Editor
*/
#ifndef AU_VIDEO_VIDEOPANELMENUMODEL_H
#define AU_VIDEO_VIDEOPANELMENUMODEL_H

#include "uicomponents/qml/Muse/UiComponents/abstractmenumodel.h"

#include "global/async/asyncable.h"
#include "framework/interactive/iinteractive.h"
#include "modularity/ioc.h"
#include "rcommand/icommanddispatcher.h"

#include "../ivideoservice.h"

namespace au::video {
//! The "..." menu in the video panel's title bar.
//!
//! Detach lives here rather than on a button: it is a rare and destructive
//! action, and the panel is narrow enough that a button competing with the
//! picture for width is not worth it.
//!
//! The items are built by hand rather than through the action registry
//! because they are only ever reachable from this one menu, so a global
//! action code and a shortcut would be scope nobody asked for. DockPanelView
//! forwards ids it does not recognise here, which is what makes that work.
class VideoPanelMenuModel : public muse::uicomponents::AbstractMenuModel
{
    Q_OBJECT

    Q_PROPERTY(bool keepUndocked READ keepUndocked WRITE setKeepUndocked NOTIFY keepUndockedChanged FINAL)
    Q_PROPERTY(bool undockedOnce READ undockedOnce WRITE setUndockedOnce NOTIFY undockedOnceChanged FINAL)

public:
    explicit VideoPanelMenuModel(QObject* parent = nullptr);

    //! Q_INVOKABLE because nothing calls it for us: DockPanelView wires a
    //! custom model up but never loads it, so an unloaded model reports no
    //! rows and its items are silently left out of the menu.
    Q_INVOKABLE void load() override;
    void handleMenuItem(const QString& itemId) override;

    bool keepUndocked() const;
    void setKeepUndocked(bool keep);

    bool undockedOnce() const;
    void setUndockedOnce(bool undocked);

signals:
    void keepUndockedChanged();
    void undockedOnceChanged();
    void fullScreenToggleRequested();

private:
    muse::ContextInject<IVideoService> videoService { this };
    muse::ContextInject<muse::IInteractive> interactive { this };
    muse::ContextInject<muse::rcommand::ICommandDispatcher> commandDispatcher { this };

    void attach();
    void importAudio();

    bool m_subscribed = false;
};
}

#endif // AU_VIDEO_VIDEOPANELMENUMODEL_H

/*
* Audacity: A Digital Audio Editor
*/
#include "appshortcutsscopes.h"

#include "../shortcutscopes.h"

using namespace au::context;
using namespace muse;
using namespace muse::shortcuts;

static const QString TRACK_VIEW_SECTION_NAME("TrackViewSection");

void AppShortcutsScopes::init()
{
    if (!shortcutsResolver()) {
        return;
    }

    std::weak_ptr<const AppShortcutsScopes> weakSelf = weak_from_this();

    auto when = [weakSelf](Condition condition) {
        return [weakSelf, condition]() {
            std::shared_ptr<const AppShortcutsScopes> self = weakSelf.lock();
            return self && (self.get()->*condition)();
        };
    };

    IShortcutsResolver* resolver = shortcutsResolver().get();

    //: Group heading in Preferences > Shortcuts for shortcuts that move the keyboard focus between panels and controls
    resolver->setScope({ NAVIGATION_SHORTCUT_SCOPE, TranslatableString("shortcuts", "Navigation"), 1 });
    //: Group heading in Preferences > Shortcuts for shortcuts that work while a project is open: playback, recording, editing, view and effects
    resolver->setScope({ PROJECT_PAGE_SHORTCUT_SCOPE, TranslatableString("shortcuts", "Project page"), 2,
                         when(&AppShortcutsScopes::isProjectPageShown) });
    //: Group heading in Preferences > Shortcuts for shortcuts that work only while the timeline has the keyboard focus
    resolver->setScope({ TIMELINE_SHORTCUT_SCOPE, TranslatableString("shortcuts", "Timeline"), 3,
                         when(&AppShortcutsScopes::isProjectFocused) });
    //: Group heading in Preferences > Shortcuts for shortcuts that work only while a track or a track item has the keyboard focus
    resolver->setScope({ TRACK_NAVIGATION_SECTION_SHORTCUT_SCOPE, TranslatableString("shortcuts", "Track view"), 4,
                         when(&AppShortcutsScopes::isTrackViewFocused) });

    //: Group heading in Preferences > Shortcuts for shortcuts that work on the home page and on the project page: new, open, preferences, updates
    resolver->setScope({ APP_SHORTCUT_SCOPE, TranslatableString("shortcuts", "App") });
}

bool AppShortcutsScopes::isProjectPageShown() const
{
    return uiContextResolver()->matchWithCurrent(UiCtxProjectOpened);
}

bool AppShortcutsScopes::isProjectFocused() const
{
    return uiContextResolver()->matchWithCurrent(UiCtxProjectFocused);
}

bool AppShortcutsScopes::isTrackViewFocused() const
{
    const muse::ui::INavigationSection* section = navigationController()->activeSection();
    return section && section->name() == TRACK_VIEW_SECTION_NAME && isProjectFocused();
}

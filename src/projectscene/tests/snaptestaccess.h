/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <memory>

#include "modularity/ioc.h"
#include "context/iglobalcontext.h"
#include "playback/iplayback.h"
#include "playback/iplaybackcontroller.h"
#include "global/iapplication.h"
#include "rcommand/icommanddispatcher.h"

#include "trackedit/iselectioncontroller.h"
#include "trackedit/internal/itracknavigationcontroller.h"
#include "spectrogram/iglobalspectrogramconfiguration.h"
#include "spectrogram/ifrequencyselectioncontroller.h"

#include "projectscene/view/timeline/timelinecontext.h"
#include "projectscene/view/playcursor/playcursorcontroller.h"
#include "projectscene/view/playcursor/playpositionactioncontroller.h"
#include "projectscene/view/tracksitemsview/selectionviewcontroller.h"

namespace au::projectscene {
//! Test-only helper that reaches the private injects of TimelineContext,
//! PlayCursorController and SelectionViewController so the snapping/guideline
//! and selection logic can be exercised without running their full init() machinery.
struct SnapTestAccess {
    static void wireContext(TimelineContext* ctx,
                            const std::shared_ptr<context::IGlobalContext>& globalContext,
                            const std::shared_ptr<playback::IPlayback>& playback)
    {
        ctx->globalContext.set(globalContext);
        ctx->playback.set(playback);
    }

    //! The part of the timeline that the view shows
    static void setFrame(TimelineContext* ctx, double startTime, double endTime)
    {
        ctx->m_frameStartTime = startTime;
        ctx->m_frameEndTime = endTime;
    }

    static bool isAutoScrolling(const TimelineContext* ctx)
    {
        return ctx->m_scrollTimer.isActive();
    }

    static void wireCursor(PlayCursorController* cursor,
                           const std::shared_ptr<context::IGlobalContext>& globalContext,
                           const std::shared_ptr<muse::rcommand::ICommandDispatcher>& commandDispatcher,
                           const std::shared_ptr<playback::IPlaybackController>& playbackController = nullptr)
    {
        cursor->globalContext.set(globalContext);
        cursor->commandDispatcher.set(commandDispatcher);
        if (playbackController) {
            cursor->playbackController.set(playbackController);
        }
    }

    //! Feeds a playback position tick to the private handler
    static void updatePositionX(PlayCursorController* cursor, muse::secs_t secs)
    {
        cursor->updatePositionX(secs);
    }

    static void wirePlayPosition(PlayPositionActionController* controller,
                                 const std::shared_ptr<context::IGlobalContext>& globalContext,
                                 const std::shared_ptr<muse::rcommand::ICommandDispatcher>& commandDispatcher,
                                 const std::shared_ptr<trackedit::ISelectionController>& selectionController)
    {
        controller->globalContext.set(globalContext);
        controller->commandDispatcher.set(commandDispatcher);
        controller->selectionController.set(selectionController);
    }

    static void wireSelection(SelectionViewController* controller,
                              const std::shared_ptr<context::IGlobalContext>& globalContext,
                              const std::shared_ptr<trackedit::ISelectionController>& selectionController,
                              const std::shared_ptr<trackedit::ITrackNavigationController>& trackNavigationController,
                              const std::shared_ptr<spectrogram::IGlobalSpectrogramConfiguration>& spectrogramConfiguration,
                              const std::shared_ptr<spectrogram::IFrequencySelectionController>& frequencySelectionController,
                              const std::shared_ptr<muse::IApplication>& application,
                              const std::shared_ptr<playback::IPlaybackController>& playbackController = nullptr)
    {
        controller->globalContext.set(globalContext);
        controller->selectionController.set(selectionController);
        controller->trackNavigationController.set(trackNavigationController);
        controller->spectrogramConfiguration.set(spectrogramConfiguration);
        controller->frequencySelectionController.set(frequencySelectionController);
        controller->application.set(application);
        if (playbackController) {
            controller->playbackController.set(playbackController);
        }
    }

    static double maxFrameEndTime(const TimelineContext* ctx)
    {
        return ctx->maxFrameEndTime();
    }
};
}

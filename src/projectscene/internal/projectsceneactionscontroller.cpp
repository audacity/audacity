/*
* Audacity: A Digital Audio Editor
*/

#include "project/iaudacityproject.h"

#include "projectsceneactionscontroller.h"
#include <QFileDialog>
#include <QMessageBox>
#include <QString>
#include "../projectscenecommands.h"

#include "framework/global/types/uri.h"
#include "framework/dockwindow/dockcommands.h"

#include "../view/midi/pianorollpanelmodel.h"

using namespace muse;
using namespace au::projectscene;
using namespace muse::rcommand;

static const muse::Uri EDIT_PITCH_AND_SPEED_URI("audacity://projectscene/editpitchandspeed");
static const muse::Uri EDIT_CLIP_FADES_URI("audacity://projectscene/editclipfades");

void ProjectSceneActionsController::init()
{
    auto cd = commandDispatcher();
    registerViewCommand(PROJECTSCENE_ZOOM_IN_COMMAND, &ProjectSceneActionsController::m_timelineViewController,
                        &ITimelineViewController::zoomIn);
    registerViewCommand(PROJECTSCENE_ZOOM_OUT_COMMAND, &ProjectSceneActionsController::m_timelineViewController,
                        &ITimelineViewController::zoomOut);
    registerViewCommand(PROJECTSCENE_ZOOM_DEFAULT_COMMAND, &ProjectSceneActionsController::m_timelineViewController,
                        &ITimelineViewController::zoomDefault);
    registerViewCommand(PROJECTSCENE_ZOOM_TO_SELECTION_COMMAND, &ProjectSceneActionsController::m_timelineViewController,
                        &ITimelineViewController::fitSelectionToWidth);
    registerViewCommand(PROJECTSCENE_ZOOM_TO_FIT_PROJECT_COMMAND, &ProjectSceneActionsController::m_timelineViewController,
                        &ITimelineViewController::fitProjectToWidth);
    registerViewCommand(PROJECTSCENE_ZOOM_TOGGLE_COMMAND, &ProjectSceneActionsController::m_timelineViewController,
                        &ITimelineViewController::zoomToggle);
    registerViewCommand(PROJECTSCENE_TIMELINE_PAGE_LEFT_COMMAND, &ProjectSceneActionsController::m_timelineViewController,
                        &ITimelineViewController::pageLeft);
    registerViewCommand(PROJECTSCENE_TIMELINE_PAGE_RIGHT_COMMAND, &ProjectSceneActionsController::m_timelineViewController,
                        &ITimelineViewController::pageRight);
    cd->onRequest(this, PROJECTSCENE_TIMELINE_CONTEXT_MENU_COMMAND, [this]() {
        m_timelineContextMenuRequested.notify();
        return make_ok();
    });
    cd->onRequest(this, PROJECTSCENE_CENTER_VIEW_ON_PLAYHEAD_COMMAND, [this](const Params& params) {
        return centerViewOnPlayhead(params);
    });

    registerViewCommand(PROJECTSCENE_PLAY_POSITION_DECREASE_COMMAND, &ProjectSceneActionsController::m_playPositionViewController,
                        &IPlayPositionViewController::playPositionDecrease);
    registerViewCommand(PROJECTSCENE_PLAY_POSITION_INCREASE_COMMAND, &ProjectSceneActionsController::m_playPositionViewController,
                        &IPlayPositionViewController::playPositionIncrease);
    registerViewCommand(PROJECTSCENE_SELECTION_EXTEND_LEFT_COMMAND, &ProjectSceneActionsController::m_playPositionViewController,
                        &IPlayPositionViewController::selectionExtendLeft);
    registerViewCommand(PROJECTSCENE_SELECTION_EXTEND_RIGHT_COMMAND, &ProjectSceneActionsController::m_playPositionViewController,
                        &IPlayPositionViewController::selectionExtendRight);
    registerViewCommand(PROJECTSCENE_SELECTION_CONTRACT_LEFT_COMMAND, &ProjectSceneActionsController::m_playPositionViewController,
                        &IPlayPositionViewController::selectionContractLeft);
    registerViewCommand(PROJECTSCENE_SELECTION_CONTRACT_RIGHT_COMMAND, &ProjectSceneActionsController::m_playPositionViewController,
                        &IPlayPositionViewController::selectionContractRight);
    registerViewCommand(PROJECTSCENE_CURSOR_TO_SELECTION_START_COMMAND, &ProjectSceneActionsController::m_playPositionViewController,
                        &IPlayPositionViewController::cursorToSelectionStart);
    registerViewCommand(PROJECTSCENE_CURSOR_TO_SELECTION_END_COMMAND, &ProjectSceneActionsController::m_playPositionViewController,
                        &IPlayPositionViewController::cursorToSelectionEnd);
    registerViewCommand(PROJECTSCENE_CURSOR_TO_TRACK_START_COMMAND, &ProjectSceneActionsController::m_playPositionViewController,
                        &IPlayPositionViewController::cursorToTrackStart);
    registerViewCommand(PROJECTSCENE_CURSOR_TO_TRACK_END_COMMAND, &ProjectSceneActionsController::m_playPositionViewController,
                        &IPlayPositionViewController::cursorToTrackEnd);

    cd->onRequest(this, PROJECTSCENE_TOGGLE_EFFECTS_PANEL_COMMAND, [this]() { return toggleEffectsPanel(); });
    cd->onRequest(this, PROJECTSCENE_AUDIO_SETUP_COMMAND, [this]() { return requestAudioSetupContextMenu(); });
    cd->onRequest(this, PROJECTSCENE_TOGGLE_SPLIT_TOOL_COMMAND, [this]() {
        m_splitToolToggleRequested.notify();
        return make_ok();
    });
    cd->onRequest(this, PROJECTSCENE_REALTIME_EFFECT_MOVE_UP_COMMAND, [this]() {
        m_realtimeEffectMoveUpRequested.notify();
        return make_ok();
    });
    cd->onRequest(this, PROJECTSCENE_REALTIME_EFFECT_MOVE_DOWN_COMMAND, [this]() {
        m_realtimeEffectMoveDownRequested.notify();
        return make_ok();
    });

    cd->onRequest(this, PROJECTSCENE_MINUTES_SECONDS_RULER_COMMAND, [this]() { return toggleMinutesSecondsRuler(); });
    cd->onRequest(this, PROJECTSCENE_BEATS_MEASURES_RULER_COMMAND, [this]() { return toggleBeatsMeasuresRuler(); });
    cd->onRequest(this, PROJECTSCENE_TOGGLE_VERTICAL_RULERS_COMMAND, [this]() { return toggleVerticalRulers(); });
    cd->onRequest(this, PROJECTSCENE_TOGGLE_RMS_IN_WAVEFORM_COMMAND, [this]() { return toggleRMSInWaveform(); });
    cd->onRequest(this, PROJECTSCENE_TOGGLE_CLIPPING_IN_WAVEFORM_COMMAND, [this]() { return toggleClippingInWaveform(); });
    cd->onRequest(this, PROJECTSCENE_TOGGLE_UPDATE_DISPLAY_WHILE_PLAYING_COMMAND, [this]() { return toggleUpdateDisplayWhilePlaying(); });
    cd->onRequest(this, PROJECTSCENE_TOGGLE_PINNED_PLAY_HEAD_COMMAND, [this]() { return togglePinnedPlayHead(); });
    cd->onRequest(this, PROJECTSCENE_TOGGLE_PLAYBACK_ON_RULER_CLICK_COMMAND, [this]() { return togglePlaybackOnRulerClickEnabled(); });
    cd->onRequest(this, PROJECTSCENE_TOGGLE_TRACK_HALF_WAVE_COMMAND, [this](const Params& params) { return toggleTrackHalfWave(params); });
    cd->onRequest(this, PROJECTSCENE_TOGGLE_CLIP_GAIN_AUTOMATION_COMMAND, [this]() { return toggleAutomation(); });
    cd->onRequest(this, PROJECTSCENE_CLIP_PITCH_AND_SPEED_COMMAND, [this](const Params& params) {
        return openClipPitchAndSpeedEdit(params);
    });
    cd->onRequest(this, PROJECTSCENE_CLIP_EDIT_FADES_COMMAND, [this]() { return openClipFadesEdit(); });
    cd->onRequest(this, PROJECTSCENE_OPEN_LABEL_EDITOR_COMMAND, [this]() { return openLabelEditor(); });
    cd->onRequest(this, PROJECTSCENE_OPEN_MIDI_PIANO_ROLL_COMMAND, [this](const Params& params) { return openMidiPianoRoll(params); });
    cd->onRequest(this, PROJECTSCENE_TOGGLE_MIDI_PIANO_ROLL_COMMAND, [this]() { return toggleMidiPianoRoll(); });
    cd->onRequest(this, PROJECTSCENE_IMPORT_SOUNDFONT_COMMAND, [this](const Params& params) { return importSoundFont(params); });
    cd->onRequest(this, PROJECTSCENE_OPEN_CUSTOM_TONE_DIALOG_COMMAND, [this](const Params& params) { return openCustomToneDialog(params); });
}

void ProjectSceneActionsController::setTimelineViewController(ITimelineViewController* controller)
{
    m_timelineViewController = controller;
}

ITimelineViewController* ProjectSceneActionsController::timelineViewController() const
{
    return m_timelineViewController;
}

void ProjectSceneActionsController::setPlayPositionViewController(IPlayPositionViewController* controller)
{
    m_playPositionViewController = controller;
}

IPlayPositionViewController* ProjectSceneActionsController::playPositionViewController() const
{
    return m_playPositionViewController;
}

muse::async::Notification ProjectSceneActionsController::effectsPanelFocusRequested() const
{
    return m_effectsPanelFocusRequested;
}

muse::async::Notification ProjectSceneActionsController::audioSetupContextMenuRequested() const
{
    return m_audioSetupContextMenuRequested;
}

muse::async::Notification ProjectSceneActionsController::timelineContextMenuRequested() const
{
    return m_timelineContextMenuRequested;
}

muse::async::Notification ProjectSceneActionsController::splitToolToggleRequested() const
{
    return m_splitToolToggleRequested;
}

muse::async::Notification ProjectSceneActionsController::realtimeEffectMoveUpRequested() const
{
    return m_realtimeEffectMoveUpRequested;
}

muse::async::Notification ProjectSceneActionsController::realtimeEffectMoveDownRequested() const
{
    return m_realtimeEffectMoveDownRequested;
}

muse::Ret ProjectSceneActionsController::toggleEffectsPanel()
{
    const muse::ui::INavigationSection* section = navigationController()->activeSection();
    if (section && section->type() == muse::ui::INavigationSection::Type::Exclusive) {
        return make_ret(Ret::Code::NotSupported);
    }

    const bool shouldShow = !configuration()->isEffectsPanelVisible();
    configuration()->setIsEffectsPanelVisible(shouldShow);
    if (shouldShow) {
        m_effectsPanelFocusRequested.notify();
    }

    return make_ok();
}

muse::Ret ProjectSceneActionsController::requestAudioSetupContextMenu()
{
    m_audioSetupContextMenuRequested.notify();
    return make_ok();
}

template<typename ViewController>
void ProjectSceneActionsController::registerViewCommand(const Command& command, ViewController* ProjectSceneActionsController::* view,
                                                        void (ViewController::* handler)())
{
    commandDispatcher()->onRequest(this, command, [this, view, handler]() {
        ViewController* controller = this->*view;
        if (!controller) {
            return make_ret(Ret::Code::NotSupported);
        }

        (controller->*handler)();
        return make_ok();
    });
}

muse::Ret ProjectSceneActionsController::centerViewOnPlayhead(const Params& params)
{
    if (!params.contains(PROJECTSCENE_CENTER_VIEW_ON_PLAYHEAD_ONLY_IF_NOT_VISIBLE_PARAM)) {
        return make_ret(Ret::Code::BadArgs);
    }

    if (!m_timelineViewController) {
        return make_ret(Ret::Code::NotSupported);
    }

    m_timelineViewController->centerViewOnPlayhead(params.at(PROJECTSCENE_CENTER_VIEW_ON_PLAYHEAD_ONLY_IF_NOT_VISIBLE_PARAM).toBool());
    return make_ok();
}

muse::Ret ProjectSceneActionsController::toggleMinutesSecondsRuler()
{
    projectSceneUiState()->setTimelineRulerMode(TimelineRulerMode::MINUTES_AND_SECONDS);
    return make_ok();
}

muse::Ret ProjectSceneActionsController::toggleBeatsMeasuresRuler()
{
    projectSceneUiState()->setTimelineRulerMode(TimelineRulerMode::BEATS_AND_MEASURES);
    return make_ok();
}

muse::Ret ProjectSceneActionsController::toggleVerticalRulers()
{
    bool verticalRulersVisible = configuration()->isVerticalRulersVisible();
    configuration()->setVerticalRulersVisible(!verticalRulersVisible);
    return make_ok();
}

muse::Ret ProjectSceneActionsController::toggleRMSInWaveform()
{
    bool rmsVisible = configuration()->isRMSInWaveformVisible();
    configuration()->setRMSInWaveformVisible(!rmsVisible);
    return make_ok();
}

muse::Ret ProjectSceneActionsController::toggleClippingInWaveform()
{
    bool clippingVisible = configuration()->isClippingInWaveformVisible();
    configuration()->setClippingInWaveformVisible(!clippingVisible);
    return make_ok();
}

muse::Ret ProjectSceneActionsController::toggleUpdateDisplayWhilePlaying()
{
    bool enabled = configuration()->updateDisplayWhilePlayingEnabled();
    configuration()->setUpdateDisplayWhilePlayingEnabled(!enabled);
    return make_ok();
}

muse::Ret ProjectSceneActionsController::togglePinnedPlayHead()
{
    bool enabled = configuration()->pinnedPlayHeadEnabled();
    configuration()->setPinnedPlayHeadEnabled(!enabled);
    return make_ok();
}

muse::Ret ProjectSceneActionsController::openClipPitchAndSpeedEdit(const Params& params)
{
    if (interactive()->isOpened(EDIT_PITCH_AND_SPEED_URI).val) {
        return make_ret(Ret::Code::Busy);
    }

    IF_ASSERT_FAILED(params.contains(PROJECTSCENE_CLIP_PITCH_AND_SPEED_TRACK_ID_PARAM)
                     && params.contains(PROJECTSCENE_CLIP_PITCH_AND_SPEED_CLIP_ID_PARAM)) {
        return make_ret(Ret::Code::BadArgs);
    }

    const trackedit::ClipKey clipKey(params.at(PROJECTSCENE_CLIP_PITCH_AND_SPEED_TRACK_ID_PARAM).toInt64(),
                                     params.at(PROJECTSCENE_CLIP_PITCH_AND_SPEED_CLIP_ID_PARAM).toInt64());
    if (!clipKey.isValid()) {
        return make_ret(Ret::Code::BadArgs);
    }

    muse::UriQuery query(EDIT_PITCH_AND_SPEED_URI);
    query.addParam("trackId", muse::Val(std::to_string(clipKey.trackId)));
    query.addParam("clipId", muse::Val(std::to_string(clipKey.itemId)));
    query.addParam("focusItemName", muse::Val("pitch"));

    interactive()->open(query);
    return make_ok();
}

muse::Ret ProjectSceneActionsController::openClipFadesEdit()
{
    if (interactive()->isOpened(EDIT_CLIP_FADES_URI).val) {
        return make_ret(Ret::Code::Busy);
    }

    interactive()->open(EDIT_CLIP_FADES_URI);
    return make_ok();
}

muse::Ret ProjectSceneActionsController::openLabelEditor()
{
    interactive()->open("audacity://projectscene/openlabeleditor");
    return make_ok();
}

muse::Ret ProjectSceneActionsController::openMidiPianoRoll(const Params& params)
{
    const trackedit::TrackId trackId = resolveMidiTrackId(params);

    const PianoRollOpenRequest req { trackId == trackedit::INVALID_TRACK ? -1 : trackId, -1.0, true };
    lastPianoRollOpenRequest() = req;
    pianoRollOpenRequests().send(req);

    commandDispatcher()->dispatch(muse::dock::DOCK_SET_OPEN_COMMAND, {
        { "dock_name", Val(PROJECTSCENE_PIANO_ROLL_DOCK_NAME) },
        { "open", Val(true) }
    });
    return make_ok();
}

au::trackedit::TrackId ProjectSceneActionsController::resolveMidiTrackId(const Params& params) const
{
        trackedit::TrackId trackId = params.at(PROJECTSCENE_OPEN_MIDI_PIANO_ROLL_TRACK_ID_PARAM, Val(static_cast<int64_t>(-1))).toInt64();

    const auto prj = globalContext() ? globalContext()->currentTrackeditProject() : nullptr;
    const auto isMidiTrack = [&prj](trackedit::TrackId id) {
        if (id == trackedit::INVALID_TRACK || !prj) {
            return false;
        }
        const auto track = prj->track(id);
        return track && track->type == trackedit::TrackType::Midi;
    };

    if (isMidiTrack(trackId)) {
        return trackId;
    }
    if (trackNavigationController()) {
        const trackedit::TrackId focused = trackNavigationController()->focusedTrack();
        if (isMidiTrack(focused)) {
            return focused;
        }
    }
    if (selectionController()) {
        for (const trackedit::TrackId id : selectionController()->selectedTracks()) {
            if (isMidiTrack(id)) {
                return id;
            }
        }
    }
    if (prj) {
        for (const trackedit::Track& track : prj->trackList()) {
            if (track.type == trackedit::TrackType::Midi) {
                return track.id;
            }
        }
    }
    return trackedit::INVALID_TRACK;
}

muse::Ret ProjectSceneActionsController::toggleMidiPianoRoll()
{
    // Keep the pending target track fresh so reopening from View menu follows the focused track.
    const auto prj = globalContext() ? globalContext()->currentTrackeditProject() : nullptr;
    if (prj) {
        PianoRollOpenRequest req = lastPianoRollOpenRequest();
        const trackedit::TrackId focused = trackNavigationController()->focusedTrack();
        if (focused != trackedit::INVALID_TRACK) {
            const auto t = prj->track(focused);
            if (t.has_value() && t->type == trackedit::TrackType::Midi) {
                req.trackId = focused;
            }
        }
        lastPianoRollOpenRequest() = req;
    }

    commandDispatcher()->dispatch(muse::dock::DOCK_TOGGLE_COMMAND, {
        { "dock_name", Val(PROJECTSCENE_PIANO_ROLL_DOCK_NAME) }
    });
    return make_ok();
}


muse::Ret ProjectSceneActionsController::importSoundFont(const Params& params)
{
    const trackedit::TrackId trackId = resolveMidiTrackId(params);

    // Use Qt's non-blocking file dialog directly (Muse's FileDialog.qml selectExisting URI currently fails to open)
    auto* dlg = new QFileDialog(nullptr, QString::fromStdString(muse::trc("projectscene", "Import SoundFont")),
                                QString(), QStringLiteral("SoundFont libraries (*.sf2);;All files (*)"));
    dlg->setOption(QFileDialog::DontUseNativeDialog, true);
    dlg->setFileMode(QFileDialog::ExistingFile);
    dlg->setWindowModality(Qt::ApplicationModal);
    dlg->setAttribute(Qt::WA_DeleteOnClose);

    QObject::connect(dlg, &QFileDialog::fileSelected, dlg, [this, trackId](const QString& filePath) {
        if (filePath.isEmpty() || !trackeditInteraction()) {
            return;
        }
        const auto ret = trackeditInteraction()->importSoundFont(filePath.toStdString());
        if (!ret.ret.success()) {
            QMessageBox::warning(nullptr, QString::fromStdString(muse::trc("projectscene", "Import SoundFont")),
                                 QString::fromStdString(muse::trc("projectscene", "Could not import SoundFont file.")));
            return;
        }
        if (trackId != trackedit::INVALID_TRACK) {
            trackeditInteraction()->setTrackInstrument(trackId, ret.val);
        }
    });

    dlg->open();
    return make_ok();
}

muse::Ret ProjectSceneActionsController::openCustomToneDialog(const Params& params)
{
    const trackedit::TrackId trackId = resolveMidiTrackId(params);
    muse::UriQuery query("audacity://projectscene/customtonedialog");
    query.addParam("trackId", Val(static_cast<int64_t>(trackId == trackedit::INVALID_TRACK ? -1 : trackId)));
    interactive()->open(query);
    return make_ok();
}

muse::Ret ProjectSceneActionsController::togglePlaybackOnRulerClickEnabled()
{
    bool isEnabled = configuration()->playbackOnRulerClickEnabled();
    configuration()->setPlaybackOnRulerClickEnabled(!isEnabled);
    return make_ok();
}

muse::Ret ProjectSceneActionsController::toggleAutomation()
{
    project::IAudacityProjectPtr prj = globalContext()->currentProject();
    if (!prj) {
        return make_ret(Ret::Code::NotSupported);
    }

    const auto viewState = prj->viewState();
    if (viewState == nullptr) {
        return make_ret(Ret::Code::NotSupported);
    }

    const bool automationState = viewState->clipGainAutomationEnabled().val;
    const bool enablingAutomation = !automationState;
    if (enablingAutomation && viewState->globalSpectrogramToggleIsOn()) {
        viewState->toggleGlobalSpectrogramView();
    }

    viewState->setClipGainAutomationEnabled(enablingAutomation);
    return make_ok();
}

muse::Ret ProjectSceneActionsController::toggleTrackHalfWave(const Params& params)
{
    IF_ASSERT_FAILED(params.contains(PROJECTSCENE_TOGGLE_TRACK_HALF_WAVE_TRACK_ID_PARAM)) {
        return make_ret(Ret::Code::BadArgs);
    }
    const int trackId = params.at(PROJECTSCENE_TOGGLE_TRACK_HALF_WAVE_TRACK_ID_PARAM).toInt();

    project::IAudacityProjectPtr prj = globalContext()->currentProject();
    if (!prj) {
        return make_ret(Ret::Code::NotSupported);
    }

    const auto viewState = prj->viewState();
    if (viewState == nullptr) {
        return make_ret(Ret::Code::NotSupported);
    }

    viewState->toggleHalfWave(trackId);
    return make_ok();
}

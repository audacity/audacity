/*
* Audacity: A Digital Audio Editor
*/
#include "projectscenemodule.h"

#include <algorithm>
#include <iterator>
#include <vector>

#include <QtQml>

#include "types/projectscenetypes.h"

#include "framework/interactive/iinteractiveuriregister.h"
#include "framework/rcommand/icommandsregister.h"
#include "framework/rcommand/icommandsstate.h"

#include "macromanager/imacroarguiregister.h"
#include "trackedit/trackeditcommands.h"

#include "internal/projectsceneactionscontroller.h"
#include "internal/projectscenecommandsregister.h"
#include "internal/projectscenecommandsstate.h"
#include "internal/projectsceneuistate.h"
#include "internal/projectsceneconfiguration.h"
#include "internal/projectviewstatecreator.h"
#include "internal/realtimeeffectpaneltrackselection.h"
#include "internal/trackheightcontroller.h"

#include "view/common/tracksviewstatemodel.h"
#include "view/common/trackviewstatemodel.h"
#include "view/common/customcursor.h"
#include "view/tracksitemsview/au3/clipfadecurveitem.h"

#include "view/toolbars/audiosetupcontextmenumodel.h"
#include "view/toolbars/projecttoolbarmodel.h"
#include "view/toolbars/undoredotoolbarmodel.h"
#include "view/toolbars/workspacestoolbarmodel.h"

#include "view/trackspanel/addeffectmenumodel.h"
#include "view/trackspanel/paneltrackslistmodel.h"
#include "view/trackspanel/realtimeeffectlistitemmenumodel.h"
#include "view/trackspanel/realtimeeffectlistmodel.h"
#include "view/trackspanel/realtimeeffectrowactionscontroller.h"
#include "view/trackspanel/realtimeeffectsectionmodel.h"
#include "view/trackspanel/trackcontextmenumodel.h"
#include "view/trackspanel/trackspanelcontextmenumodel.h"
#include "view/trackspanel/trackitem.h"
#include "view/trackspanel/volumepressuremeteritem.h"

#include "view/tracksitemsview/viewtrackslistmodel.h"
#include "view/tracksitemsview/trackclipslistmodel.h"
#include "view/tracksitemsview/trackitemsmovecontroller.h"
#include "view/tracksitemsview/trackclipitem.h"
#include "view/tracksitemsview/tracklabelslistmodel.h"
#include "view/tracksitemsview/tracklabelslayoutmanager.h"
#include "view/tracksitemsview/tracklabelitem.h"
#include "view/tracksitemsview/waveview.h"
#include "view/tracksitemsview/clipcontextmenumodel.h"
#include "view/tracksitemsview/multiclipcontextmenumodel.h"
#include "view/tracksitemsview/labelcontextmenumodel.h"
#include "view/tracksitemsview/canvascontextmenumodel.h"
#include "view/tracksitemsview/selectioncontextmenumodel.h"
#include "view/tracksitemsview/selectionviewcontroller.h"
#include "view/tracksitemsview/splittoolcontroller.h"
#include "view/tracksitemsview/pitchandspeedchangemodel.h"
#include "view/tracksitemsview/clipfadeseditmodel.h"
#include "view/tracksitemsview/wavepainterproxy.h"
#include "view/tracksitemsview/au3/connectingdotspainter.h"
#include "view/tracksitemsview/au3/minmaxrmspainter.h"
#include "view/tracksitemsview/au3/samplespainter.h"
#include "view/tracksitemsview/mousehelper.h"
#include "view/tracksitemsview/dropcontroller.h"
#include "view/tracksitemsview/labeleditor/labelstableviewmodel.h"
#include "view/tracksitemsview/labeleditor/addnewlabeltrackmodel.h"

#include "view/timeline/timelinecontext.h"
#include "view/timeline/timelineruler.h"
#include "view/timeline/timelinecontextmenumodel.h"
#include "view/timeline/playregioncontroller.h"
#include "view/timeline/playregionmodel.h"

#include "view/timeline/gridlines.h"

#include "view/playcursor/playcursorcontroller.h"

#include "view/statusbar/selectionstatusmodel.h"

#include "view/toolbars/playbacktoolbarmodel.h"
#include "view/toolbars/playbacktoolbarcustomisemodel.h"
#include "view/toolbars/playbacktoolbarcustomiseitem.h"

#include "view/historypanel/historypanelmodel.h"

#include "view/trackruler/trackrulermodel.h"

using namespace au::projectscene;
using namespace muse::modularity;
using namespace muse::ui;
using namespace muse::interactive;

static const std::string mname("projectscene");

static void projectscene_init_qrc()
{
    Q_INIT_RESOURCE(projectscene);
}

std::string ProjectSceneModule::moduleName() const
{
    return mname;
}

void ProjectSceneModule::registerResources()
{
    projectscene_init_qrc();
}

void ProjectSceneModule::registerExports()
{
    m_configuration = std::make_shared<ProjectSceneConfiguration>();

    globalIoc()->registerExport<IProjectSceneConfiguration>(mname, m_configuration);
    globalIoc()->registerExport<IProjectViewStateCreator>(mname, std::make_shared<ProjectViewStateCreator>());
}

void ProjectSceneModule::resolveImports()
{
    auto ir = globalIoc()->resolve<IInteractiveUriRegister>(mname);
    if (ir) {
        ir->registerQmlUri(muse::Uri("audacity://projectscene/editpitchandspeed"),
                           "Audacity/ProjectScene/tracksitemsview/pitchandspeed/PitchAndSpeedChangeDialog.qml");
        ir->registerQmlUri(muse::Uri("audacity://projectscene/editclipfades"),
                           "Audacity/ProjectScene/tracksitemsview/clipfades/ClipFadesEditDialog.qml");
        ir->registerQmlUri(muse::Uri("audacity://projectscene/insertsilence"),
                           "Audacity/ProjectScene/common/InsertSilence.qml");
        ir->registerQmlUri(muse::Uri("audacity://projectscene/openlabeleditor"),
                           "Audacity/ProjectScene/tracksitemsview/labeleditor/LabelEditorDialog.qml");
        ir->registerQmlUri(muse::Uri("audacity://projectscene/addnewlabeltrack"),
                           "Audacity/ProjectScene/tracksitemsview/labeleditor/AddNewLabelTrackDialog.qml");
    }

    auto cr = globalIoc()->resolve<muse::rcommand::ICommandsRegister>(mname);
    if (cr) {
        cr->reg(std::make_shared<ProjectSceneCommandsRegister>());
    }
}

void ProjectSceneModule::registerUiTypes()
{
    // types
    qmlRegisterUncreatableType<TrackTypes>("Audacity.ProjectScene", 1, 0, "TrackType", "Not creatable from QML");
    qmlRegisterUncreatableType<ClipKey>("Audacity.ProjectScene", 1, 0, "ClipKey", "Not creatable from QML");
    qmlRegisterUncreatableType<ClipStyles>("Audacity.ProjectScene", 1, 0, "ClipStyle", "Not creatable from QML");
    qmlRegisterUncreatableType<FadeTypes>("Audacity.ProjectScene", 1, 0, "FadeType", "Not creatable from QML");
    qmlRegisterUncreatableType<ClipSides>("Audacity.ProjectScene", 1, 0, "ClipSide", "Not creatable from QML");
    qmlRegisterUncreatableType<StereoHeightsPref>("Audacity.ProjectScene", 1, 0, "AsymmetricStereoHeights", "Not creatable from QML");
    qmlRegisterUncreatableType<ClipBoundary>("Audacity.ProjectScene", 1, 0, "ClipBoundaryAction", "Not creatable from QML");
    qmlRegisterUncreatableType<DirectionType>("Audacity.ProjectScene", 1, 0, "Direction", "Not creatable from QML");

    // common
    qmlRegisterType<TracksViewStateModel>("Audacity.ProjectScene", 1, 0, "TracksViewStateModel");
    qmlRegisterType<TrackViewStateModel>("Audacity.ProjectScene", 1, 0, "TrackViewStateModel");
    qmlRegisterType<CustomCursor>("Audacity.ProjectScene", 1, 0, "CustomCursor");
    qmlRegisterSingletonType<CustomCursorProvider>("Audacity.ProjectScene", 1, 0, "CustomCursorProvider",
                                                   [](QQmlEngine*, QJSEngine*) -> QObject* {
        return new CustomCursorProvider();
    });
    qmlRegisterType<ClipFadeCurveItem>("Audacity.ProjectScene", 1, 0, "ClipFadeCurveItem");

    // toolbars
    qmlRegisterType<ProjectToolBarModel>("Audacity.ProjectScene", 1, 0, "ProjectToolBarModel");
    qmlRegisterType<UndoRedoToolBarModel>("Audacity.ProjectScene", 1, 0, "UndoRedoToolBarModel");
    qmlRegisterType<WorkspacesToolBarModel>("Audacity.ProjectScene", 1, 0, "WorkspacesToolBarModel");
    qmlRegisterType<AudioSetupContextMenuModel>("Audacity.ProjectScene", 1, 0, "AudioSetupContextMenuModel");

    qmlRegisterType<PlaybackToolBarModel>("Audacity.ProjectScene", 1, 0, "PlaybackToolBarModel");
    qmlRegisterType<PlaybackToolBarCustomiseModel>("Audacity.ProjectScene", 1, 0, "PlaybackToolBarCustomiseModel");
    qmlRegisterUncreatableType<PlaybackToolBarCustomiseItem>("Audacity.ProjectScene", 1, 0, "PlaybackToolBarCustomiseItem",
                                                             "Cannot create");

    // tracks panel
    qmlRegisterType<PanelTracksListModel>("Audacity.ProjectScene", 1, 0, "PanelTracksListModel");
    qmlRegisterType<AddEffectMenuModel>("Audacity.ProjectScene", 1, 0, "AddEffectMenuModel");
    qmlRegisterType<RealtimeEffectListModel>("Audacity.ProjectScene", 1, 0, "RealtimeEffectListModel");
    qmlRegisterType<RealtimeEffectListItemMenuModel>("Audacity.ProjectScene", 1, 0, "RealtimeEffectListItemMenuModel");
    qmlRegisterType<RealtimeEffectRowActionsController>("Audacity.ProjectScene", 1, 0, "RealtimeEffectRowActionsController");
    qmlRegisterType<RealtimeEffectSectionModel>("Audacity.ProjectScene", 1, 0, "RealtimeEffectSectionModel");
    qmlRegisterType<TrackContextMenuModel>("Audacity.ProjectScene", 1, 0, "TrackContextMenuModel");
    qmlRegisterType<TracksPanelContextMenuModel>("Audacity.ProjectScene", 1, 0, "TracksPanelContextMenuModel");
    qmlRegisterType<VolumePressureMeterItem>("Audacity.ProjectScene", 1, 0, "VolumePressureMeterItem");

    // clips view
    qmlRegisterType<ViewTracksListModel>("Audacity.ProjectScene", 1, 0, "ViewTracksListModel");
    qmlRegisterType<TrackItemsMoveController>("Audacity.ProjectScene", 1, 0, "TrackItemsMoveController");
    qmlRegisterType<TrackClipsListModel>("Audacity.ProjectScene", 1, 0, "TrackClipsListModel");
    qmlRegisterUncreatableType<TrackClipItem>("Audacity.ProjectScene", 1, 0, "TrackClipItem", "Not creatable from QML");
    qmlRegisterType<MouseHelper>("Audacity.ProjectScene", 1, 0, "MouseHelper");
    qmlRegisterType<TrackLabelsListModel>("Audacity.ProjectScene", 1, 0, "TrackLabelsListModel");
    qmlRegisterType<TrackLabelsLayoutManager>("Audacity.ProjectScene", 1, 0, "TrackLabelsLayoutManager");
    qmlRegisterUncreatableType<TrackLabelItem>("Audacity.ProjectScene", 1, 0, "TrackLabelItem", "Not creatable from QML");
    qmlRegisterType<WaveView>("Audacity.ProjectScene", 1, 0, "WaveView");
    qmlRegisterType<ClipContextMenuModel>("Audacity.ProjectScene", 1, 0, "ClipContextMenuModel");
    qmlRegisterType<MultiClipContextMenuModel>("Audacity.ProjectScene", 1, 0, "MultiClipContextMenuModel");
    qmlRegisterType<LabelContextMenuModel>("Audacity.ProjectScene", 1, 0, "LabelContextMenuModel");
    qmlRegisterType<SelectionContextMenuModel>("Audacity.ProjectScene", 1, 0, "SelectionContextMenuModel");
    qmlRegisterType<CanvasContextMenuModel>("Audacity.ProjectScene", 1, 0, "CanvasContextMenuModel");
    qmlRegisterType<SelectionViewController>("Audacity.ProjectScene", 1, 0, "SelectionViewController");
    qmlRegisterType<PitchAndSpeedChangeModel>("Audacity.ProjectScene", 1, 0, "PitchAndSpeedChangeModel");
    qmlRegisterType<ClipFadesEditModel>("Audacity.ProjectScene", 1, 0, "ClipFadesEditModel");
    qmlRegisterType<SplitToolController>("Audacity.ProjectScene", 1, 0, "SplitToolController");
    qmlRegisterType<DropController>("Audacity.ProjectScene", 1, 0, "DropController");
    qmlRegisterType<LabelsTableViewModel>("Audacity.ProjectScene", 1, 0, "LabelsTableViewModel");
    qmlRegisterUncreatableMetaObject(LabelsTableViewCellType::staticMetaObject,
                                     "Audacity.ProjectScene", 1, 0, "LabelsTableViewCellType", "");
    qmlRegisterType<AddNewLabelTrackModel>("Audacity.ProjectScene", 1, 0, "AddNewLabelTrackModel");

    // timeline
    qmlRegisterType<TimelineContext>("Audacity.ProjectScene", 1, 0, "TimelineContext");
    qmlRegisterType<TimelineRuler>("Audacity.ProjectScene", 1, 0, "TimelineRuler");
    qmlRegisterType<TimelineContextMenuModel>("Audacity.ProjectScene", 1, 0, "TimelineContextMenuModel");
    qmlRegisterType<PlayRegionController>("Audacity.ProjectScene", 1, 0, "PlayRegionController");
    qmlRegisterType<PlayRegionModel>("Audacity.ProjectScene", 1, 0, "PlayRegionModel");

    // gridlines
    qmlRegisterType<GridLines>("Audacity.ProjectScene", 1, 0, "GridLines");

    // play cursor
    qmlRegisterType<PlayCursorController>("Audacity.ProjectScene", 1, 0, "PlayCursorController");

    // status bar
    qmlRegisterType<SelectionStatusModel>("Audacity.ProjectScene", 1, 0, "SelectionStatusModel");

    // history panel
    qmlRegisterType<HistoryPanelModel>("Audacity.ProjectScene", 1, 0, "HistoryPanelModel");

    //track ruler
    qmlRegisterType<TrackRulerModel>("Audacity.ProjectScene", 1, 0, "TrackRulerModel");
}

void ProjectSceneModule::onInit(const muse::IApplication::RunMode&)
{
    m_configuration->init();
}

IContextSetup* ProjectSceneModule::newContext(const muse::modularity::ContextPtr& ctx) const
{
    return new ProjectSceneContext(ctx);
}

// =====================================================
// ProjectSceneContext
// =====================================================

void ProjectSceneContext::registerExports()
{
    m_projectSceneActionsController = std::make_shared<ProjectSceneActionsController>(iocContext());
    m_realtimeEffectPanelTrackSelection = std::make_shared<RealtimeEffectPanelTrackSelection>(iocContext());
    m_uiState = std::make_shared<ProjectSceneUiState>(iocContext());
    m_trackHeightController = std::make_shared<TrackHeightController>(iocContext());

    ioc()->registerExport<IProjectSceneActionsController>(mname, m_projectSceneActionsController);
    ioc()->registerExport<IProjectSceneUiState>(mname, m_uiState);
    ioc()->registerExport<IRealtimeEffectPanelTrackSelection>(mname, m_realtimeEffectPanelTrackSelection);
    ioc()->registerExport<IWavePainter>(mname, std::make_shared<WavePainterProxy>(iocContext()));
    ioc()->registerExport<IConnectingDotsPainter>(mname, std::make_shared<ConnectingDotsPainter>(iocContext()));
    ioc()->registerExport<IMinMaxRMSPainter>(mname, std::make_shared<MinMaxRMSPainter>(iocContext()));
    ioc()->registerExport<ISamplesPainter>(mname, std::make_shared<SamplesPainter>(iocContext()));
}

void ProjectSceneContext::resolveImports()
{
    auto cs = ioc()->resolve<muse::rcommand::ICommandsState>(mname);
    if (cs) {
        cs->reg(std::make_shared<ProjectSceneCommandsState>(iocContext()));
    }

    auto ar = ioc()->resolve<macromanager::IMacroArgUiRegister>(mname);
    if (ar) {
        const std::vector<ClipColorInfo>& colorInfos = globalIoc()->resolve<IProjectSceneConfiguration>(mname)->clipColorInfos();

        std::vector<macromanager::Choice> colors;
        std::ranges::transform(colorInfos, std::back_inserter(colors), [](const ClipColorInfo& info) {
            return macromanager::Choice { .value = muse::Val(info.index), .label = info.title };
        });
        const macromanager::ArgUi color { .widget = macromanager::ChoiceWidget { .choices = colors } };

        ar->reg(trackedit::TRACKEDIT_CLIP_CHANGE_COLOR_COMMAND, macromanager::CommandUi {
            .args = {
                { trackedit::TRACKEDIT_COLOR_INDEX_PARAM, color },
            }
        });
        ar->reg(trackedit::TRACKEDIT_TRACK_CHANGE_COLOR_COMMAND, macromanager::CommandUi {
            .args = {
                { trackedit::TRACKEDIT_COLOR_INDEX_PARAM, color },
            }
        });
    }
}

void ProjectSceneContext::onInit(const muse::IApplication::RunMode& mode)
{
    if (mode != muse::IApplication::RunMode::GuiApp) {
        return;
    }

    m_projectSceneActionsController->init();
    m_realtimeEffectPanelTrackSelection->init();
    m_uiState->init();
    m_trackHeightController->init();
}

void ProjectSceneContext::onDeinit()
{
}

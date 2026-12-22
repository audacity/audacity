/**********************************************************************

Audacity: A Digital Audio Editor

ProjectAudioIO.h

Paul Licameli split from AudacityProject.h

**********************************************************************/

#ifndef __PROJECT_AUDIO_IO__
#define __PROJECT_AUDIO_IO__

#include "au3-registries/ClientData.h" // to inherit
#include "au3-utility/GlobalVariable.h"
#include "au3-audio-devices/IMeterSender.h"
#include <wx/weakref.h>

#include <memory>
class AudacityProject;
struct AudioIOStartTransportOptions;
class Meter;

///\ brief Holds per-project state needed for interaction with AudioIO,
/// including the audio stream token and pointers to meters
class AUDIO_IO_API ProjectAudioIO final : public ClientData::Base
{
public:
    //! Default factory function ignores the second argument
    static AudioIOStartTransportOptions
    DefaultOptionsFactory(AudacityProject& project, bool newDefaults);

    //! Global hook making AudioIOStartTransportOptions for a project, which
    //! has a non-trivial default implementation
    struct AUDIO_IO_API DefaultOptions : DefaultedGlobalHook<DefaultOptions,
                                                             DefaultOptionsFactory
                                                             > {};

    //! Invoke the global hook, supplying a default argument
    static AudioIOStartTransportOptions GetDefaultOptions(
        AudacityProject& project, bool newDefaults = false /*!< if true, policy is meant to respond to
         looping region; but specifying that is outside this library's scope
      */
        );

    static ProjectAudioIO& Get(AudacityProject& project);
    static const ProjectAudioIO& Get(const AudacityProject& project);

    explicit ProjectAudioIO(AudacityProject& project);
    ProjectAudioIO(const ProjectAudioIO&) = delete;
    ProjectAudioIO& operator=(const ProjectAudioIO&) = delete;
    ~ProjectAudioIO();

    int GetAudioIOToken() const;
    bool IsAudioActive() const;
    void SetAudioIOToken(int token);

    const std::shared_ptr<IMeterSender>& GetPlaybackMeter() const;
    void SetPlaybackMeter(
        const std::shared_ptr<IMeterSender>& playback);
    const std::shared_ptr<IMeterSender>& GetCaptureMeter() const;
    void SetCaptureMeter(
        const std::shared_ptr<IMeterSender>& capture);

private:
    AudacityProject& mProject;

    // Project owned meters
    std::shared_ptr<IMeterSender> mPlaybackMeter;
    std::shared_ptr<IMeterSender> mCaptureMeter;

    int mAudioIOToken{ -1 };
};

#endif

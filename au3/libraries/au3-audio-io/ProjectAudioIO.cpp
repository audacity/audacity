/**********************************************************************

Audacity: A Digital Audio Editor

ProjectAudioIO.cpp

Paul Licameli split from AudacityProject.cpp

**********************************************************************/

#include "ProjectAudioIO.h"

#include "au3-audio-io/AudioIOBase.h"
#include "au3-mixer/Mix.h"
#include "au3-project/Project.h"
#include "au3-project-rate/ProjectRate.h"

AudioIOStartTransportOptions
ProjectAudioIO::DefaultOptionsFactory(AudacityProject& project, bool)
{
    AudioIOStartTransportOptions options{
        project.shared_from_this(), ProjectRate::Get(project).GetRate()
    };
    options.envelope
        =Mixer::WarpOptions::DefaultWarp::Call(&project);
    // options.listener remains null
    // boolean argument is ignored
    return options;
}

AudioIOStartTransportOptions ProjectAudioIO::GetDefaultOptions(
    AudacityProject& project, bool newDefaults)
{
    return DefaultOptions::Call(project, newDefaults);
}

static const AudacityProject::AttachedObjects::RegisteredFactory sAudioIOKey{
    []( AudacityProject& ){
        return std::make_shared< ProjectAudioIO >();
    }
};

ProjectAudioIO& ProjectAudioIO::Get(AudacityProject& project)
{
    return project.AttachedObjects::Get< ProjectAudioIO >(sAudioIOKey);
}

const ProjectAudioIO& ProjectAudioIO::Get(const AudacityProject& project)
{
    return Get(const_cast<AudacityProject&>(project));
}

ProjectAudioIO::ProjectAudioIO()
{
}

ProjectAudioIO::~ProjectAudioIO()
{
}

int ProjectAudioIO::GetAudioIOToken() const
{
    return mAudioIOToken;
}

void ProjectAudioIO::SetAudioIOToken(int token)
{
    mAudioIOToken = token;
}

bool ProjectAudioIO::IsAudioActive() const
{
    auto gAudioIO = AudioIOBase::Get();
    return GetAudioIOToken() > 0
           && gAudioIO->IsStreamActive(GetAudioIOToken());
}

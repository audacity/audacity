/*
 * Audacity: A Digital Audio Editor
 */
#pragma once

#include <string>
#include <vector>

#include "framework/global/io/path.h"
#include "framework/global/types/ret.h"
#include "framework/global/types/retval.h"

#include "au3wrap/au3types.h"

#include "../../types/noreencodetypes.h"

class Tags;

namespace au::importexport {
//! Captures tracks, clips, labels, realtime effects, and undo import history
//! from a live AU3/AU4 project into a plain snapshot.
NoReencodeProjectSnapshot captureNoReencodeSnapshot(au::au3::Au3Project& project, const muse::io::path_t& projectPath,
                                                    const muse::io::path_t& importedFilePath,
                                                    const std::vector<muse::io::path_t>& recentFiles);

//! Probes an input media file using Audacity's dynamically loaded FFmpeg
//! libraries (libavformat/libavcodec) without spawning external executables.
muse::RetVal<NoReencodeMediaInfo> probeNoReencodeMedia(const muse::io::path_t& sourcePath);

//! Executes an in-process libavformat stream-copy export of the planned
//! segments into outputPath, preserving original compressed packet bytes
//! verbatim and synthesizing silent frames for timeline gap segments.
muse::Ret exportStreamCopy(const muse::io::path_t& sourcePath, const std::vector<NoReencodeSegment>& segments,
                           const muse::io::path_t& outputPath, const Tags* tags = nullptr, bool replaceMetadata = true);
}

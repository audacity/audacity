/*
 * Audacity: A Digital Audio Editor
 */
#include "au3noreencodeexporter.h"

#include <algorithm>
#include <cmath>
#include <cstring>
#include <limits>
#include <memory>
#include <optional>
#include <string>
#include <utility>
#include <vector>

#include <QtCore/QDir>
#include <QtCore/QFile>
#include <QtCore/QFileInfo>
#include <QtCore/QString>

#include "framework/global/defer.h"

#include "au3-label-track/LabelTrack.h"
#include "au3-mixer/Envelope.h"
#include "au3-project/Project.h"
#include "au3-project-history/UndoManager.h"
#include "au3-realtime-effects/RealtimeEffectList.h"
#include "au3-realtime-effects/RealtimeEffectState.h"
#include "au3-tags/Tags.h"
#include "au3-track/Track.h"
#include "au3-wave-track/WaveClip.h"
#include "au3-wave-track/WaveTrack.h"
#include "mod-ffmpeg/FFmpegMetadata.h"
#include "mod-ffmpeg/lib-ffmpeg-support/FFmpegFunctions.h"

#include "au3wrap/internal/wxtypes_convert.h"

#include "../noreencodeplan.h"

namespace au::importexport {
namespace {
constexpr double END_EOF_MARGIN_SEC = 0.02;
constexpr double SEEK_THRESHOLD_SEC = 0.5;
constexpr double SEEK_BACKOFF_SEC = 0.5;
constexpr double SEEK_OVERSHOOT_TOLERANCE_SEC = 0.05;

std::string ffmpegErrorString(const FFmpegFunctions& ffmpeg, int errnum)
{
    char buf[128] = {};
    if (ffmpeg.av_strerror) {
        ffmpeg.av_strerror(errnum, buf, sizeof(buf));
    }
    if (buf[0] != '\0') {
        return std::string(buf);
    }
    return "FFmpeg error " + std::to_string(errnum);
}

bool hasNonUnityEnvelope(const Envelope& env)
{
    if (std::abs(env.GetDefaultValue() - 1.0) > 1e-4) {
        return true;
    }
    const size_t count = env.GetNumberOfPoints();
    for (size_t i = 0; i < count; ++i) {
        if (std::abs(env[static_cast<int>(i)].GetVal() - 1.0) > 1e-4) {
            return true;
        }
    }
    return false;
}

std::vector<std::string> collectActiveEffects(const RealtimeEffectList& list)
{
    std::vector<std::string> active;
    if (!list.IsActive()) {
        return active;
    }

    const size_t count = list.GetStatesCount();
    for (size_t i = 0; i < count; ++i) {
        const auto state = list.GetStateAt(i);
        if (state && state->IsEnabled()) {
            const std::string id = au3::wxToStdString(state->GetID());
            active.push_back(id.empty() ? "effect" : id);
        }
    }
    return active;
}

int findPrimaryAudioStreamIndex(const AVFormatContextWrapper& ctx)
{
    const unsigned int count = ctx.GetStreamsCount();
    for (unsigned int i = 0; i < count; ++i) {
        const AVStreamWrapper* stream = ctx.GetStream(static_cast<int>(i));
        if (stream && stream->IsAudio()) {
            return static_cast<int>(i);
        }
    }
    return -1;
}

double computeDurationSec(const AVFormatContextWrapper& ctx, const AVStreamWrapper* audioStream)
{
    if (ctx.GetDuration() != AUDACITY_AV_NOPTS_VALUE && ctx.GetDuration() > 0) {
        return static_cast<double>(ctx.GetDuration()) / static_cast<double>(AUDACITY_AV_TIME_BASE);
    }

    if (audioStream && audioStream->GetDuration() != AUDACITY_AV_NOPTS_VALUE && audioStream->GetDuration() > 0) {
        const AudacityAVRational tb = audioStream->GetTimeBase();
        if (tb.den > 0) {
            return static_cast<double>(audioStream->GetDuration()) * static_cast<double>(tb.num) / static_cast<double>(tb.den);
        }
    }

    return 0.0;
}

std::unique_ptr<AVOutputFormatWrapper> guessOutputFormat(FFmpegFunctions& ffmpeg,
                                                         const muse::io::path_t& outputPath,
                                                         const AVFormatContextWrapper& inCtx)
{
    const std::string outUtf8 = outputPath.toStdString();
    auto fmt = ffmpeg.GuessOutputFormat(nullptr, outUtf8.c_str(), nullptr);
    if (fmt && fmt->GetWrappedValue() != nullptr) {
        return fmt;
    }

    if (const AVInputFormatWrapper* inFmt = inCtx.GetInputFormat()) {
        if (const char* rawNames = inFmt->GetName()) {
            std::string names(rawNames);
            size_t start = 0;
            while (start < names.size()) {
                size_t comma = names.find(',', start);
                if (comma == std::string::npos) {
                    comma = names.size();
                }
                const std::string candidate = names.substr(start, comma - start);
                if (!candidate.empty()) {
                    auto guessed = ffmpeg.GuessOutputFormat(candidate.c_str(), nullptr, nullptr);
                    if (guessed && guessed->GetWrappedValue() != nullptr) {
                        return guessed;
                    }
                }
                start = comma + 1;
            }
        }
    }

    return {};
}

int fallbackSamplesPerFrame(AudacityAVCodecID codecId, int sampleRate)
{
    switch (codecId.value) {
    case AUDACITY_AV_CODEC_ID_MP3:
        return sampleRate >= 32000 ? 1152 : 576;
    case AUDACITY_AV_CODEC_ID_AAC:
        return 1024;
    case AUDACITY_AV_CODEC_ID_OPUS:
        return 960;
    default:
        return 1024;
    }
}

bool isPcmOrLosslessCodec(const char* codecName, AudacityAVCodecID codecId)
{
    if (codecId == AUDACITY_AV_CODEC_ID_FLAC) {
        return true;
    }
    if (codecName != nullptr && std::strncmp(codecName, "pcm_", 4) == 0) {
        return true;
    }
    return false;
}

muse::io::path_t makeSiblingTempPath(const muse::io::path_t& outputPath)
{
    const QFileInfo info(outputPath.toQString());
    const QString dir = info.absolutePath();
    const QString base = info.completeBaseName();
    const QString suffix = info.suffix();

    const QString fileName = suffix.isEmpty()
                             ? (base + ".audacity_noreencode_tmp")
                             : (base + ".audacity_noreencode_tmp." + suffix);
    return muse::io::path_t(QDir(dir).filePath(fileName));
}

std::unique_ptr<AVFormatContextWrapper> openInputFile(const FFmpegFunctions& ffmpeg,
                                                      const muse::io::path_t& sourcePath,
                                                      std::string& errorOut)
{
    auto ctx = ffmpeg.CreateAVFormatContext();
    if (!ctx) {
        errorOut = "Could not allocate FFmpeg input format context.";
        return {};
    }

    const auto res = ctx->OpenInputContext(au3::wxFromPath(sourcePath), nullptr, AVDictionaryWrapper(ffmpeg));
    if (res != AVIOContextWrapper::OpenResult::Success) {
        errorOut = "Could not open source media file: " + sourcePath.toStdString();
        return {};
    }

    return ctx;
}

muse::Ret writeAudioSegment(const FFmpegFunctions& ffmpeg,
                            const muse::io::path_t& sourcePath,
                            int audioStreamIdx,
                            double sourceDurationSec,
                            int sampleRate,
                            AudacityAVCodecID audacityCodecId,
                            const NoReencodeSegment& segment,
                            AVFormatContextWrapper& outCtx,
                            const AVStreamWrapper& outAudioStream,
                            int64_t& outputTimelinePts,
                            int64_t& lastWrittenDts)
{
    std::string openError;
    auto inCtx = openInputFile(ffmpeg, sourcePath, openError);
    if (!inCtx) {
        return muse::make_ret(muse::Ret::Code::InternalError, openError);
    }

    const AVStreamWrapper* inAudioStream = inCtx->GetStream(audioStreamIdx);
    if (!inAudioStream || !inAudioStream->IsAudio()) {
        return muse::make_ret(muse::Ret::Code::InternalError, "Audio stream disappeared while reading source file.");
    }

    const AudacityAVRational inTB = inAudioStream->GetTimeBase();
    const AudacityAVRational outTB = outAudioStream.GetTimeBase();
    if (inTB.num <= 0 || inTB.den <= 0 || outTB.num <= 0 || outTB.den <= 0) {
        return muse::make_ret(muse::Ret::Code::InternalError, "Invalid FFmpeg stream timebase.");
    }

    const int64_t streamStartPts
        = (inAudioStream->GetStartTime() != AUDACITY_AV_NOPTS_VALUE && inAudioStream->GetStartTime() > 0)
          ? inAudioStream->GetStartTime()
          : 0;

    bool didSeek = false;
    if (segment.start > SEEK_THRESHOLD_SEC && ffmpeg.av_seek_frame != nullptr) {
        const double seekSec = std::max(0.0, segment.start - SEEK_BACKOFF_SEC);
        const int64_t seekPts = streamStartPts + static_cast<int64_t>(std::llround(
                                                                          seekSec * static_cast<double>(inTB.den)
                                                                          / static_cast<double>(inTB.num)));
        if (ffmpeg.av_seek_frame(inCtx->GetWrappedValue(), audioStreamIdx, seekPts, AUDACITY_AVSEEK_FLAG_BACKWARD) >= 0) {
            didSeek = true;
        }
    }

    const int effectiveSampleRate = sampleRate > 0 ? sampleRate : 44100;
    const int64_t fallbackDurIn = ffmpeg.av_rescale_q(
        fallbackSamplesPerFrame(audacityCodecId, effectiveSampleRate),
        AudacityAVRational { 1, effectiveSampleRate },
        inTB);
    const bool readToEof = (sourceDurationSec > 0.0 && segment.end >= sourceDurationSec - END_EOF_MARGIN_SEC);

    for (int attempt = 0; attempt < 2; ++attempt) {
        bool checkedFirstPacket = false;
        bool needReopenFromStart = false;
        bool haveFirstInPts = false;
        int64_t firstInPts = 0;
        int64_t runningInPts = streamStartPts;
        int64_t segEndOutPts = outputTimelinePts;
        bool wroteAny = false;

        while (auto pkt = inCtx->ReadNextPacket()) {
            if (pkt->GetStreamIndex() != audioStreamIdx) {
                continue;
            }

            int64_t rawPts = pkt->GetPresentationTimestamp();
            if (rawPts == AUDACITY_AV_NOPTS_VALUE) {
                rawPts = pkt->GetDecompressionTimestamp();
            }
            if (rawPts == AUDACITY_AV_NOPTS_VALUE) {
                rawPts = runningInPts;
            }

            int64_t pktDurIn = pkt->GetConvergenceDuration();
            if (pktDurIn <= 0) {
                pktDurIn = static_cast<int64_t>(pkt->GetDuration());
            }
            if (pktDurIn <= 0) {
                pktDurIn = std::max<int64_t>(1, fallbackDurIn);
            }

            const double pktStartSec
                = static_cast<double>(rawPts - streamStartPts) * static_cast<double>(inTB.num) / static_cast<double>(inTB.den);

            if (!checkedFirstPacket) {
                checkedFirstPacket = true;
                if (didSeek && segment.start > 1e-3 && pktStartSec > segment.start + SEEK_OVERSHOOT_TOLERANCE_SEC) {
                    needReopenFromStart = true;
                    break;
                }
            }

            runningInPts = rawPts + pktDurIn;

            if (segment.start > 1e-3 && pktStartSec < segment.start - 1e-6) {
                continue;
            }

            if (!readToEof && pktStartSec >= segment.end - 1e-6) {
                break;
            }

            if (!haveFirstInPts) {
                firstInPts = rawPts;
                haveFirstInPts = true;
            }

            const int64_t relPtsIn = rawPts - firstInPts;
            const int64_t rawDts
                = (pkt->GetDecompressionTimestamp() != AUDACITY_AV_NOPTS_VALUE) ? pkt->GetDecompressionTimestamp() : rawPts;
            const int64_t relDtsIn = rawDts - firstInPts;

            int64_t newPts = outputTimelinePts + ffmpeg.av_rescale_q(relPtsIn, inTB, outTB);
            int64_t newDts = outputTimelinePts + ffmpeg.av_rescale_q(relDtsIn, inTB, outTB);
            const int64_t newDur = std::max<int64_t>(1, ffmpeg.av_rescale_q(pktDurIn, inTB, outTB));

            if (newDts > newPts) {
                newDts = newPts;
            }
            if (lastWrittenDts != AUDACITY_AV_NOPTS_VALUE && newDts <= lastWrittenDts) {
                const int64_t bump = (lastWrittenDts + 1) - newDts;
                newDts += bump;
                newPts += bump;
            }
            if (newDts < 0) {
                const int64_t shift = -newDts;
                newDts += shift;
                newPts += shift;
            }

            pkt->SetStreamIndex(outAudioStream.GetIndex());
            pkt->SetPresentationTimestamp(newPts);
            pkt->SetDecompressionTimestamp(newDts);
            pkt->SetDuration(newDur);
            pkt->SetPos(-1);

            const int writeErr = ffmpeg.av_interleaved_write_frame(outCtx.GetWrappedValue(), pkt->GetWrappedValue());
            if (writeErr < 0) {
                return muse::make_ret(muse::Ret::Code::InternalError,
                                      "FFmpeg failed while writing stream-copied packet: " + ffmpegErrorString(ffmpeg, writeErr));
            }

            lastWrittenDts = newDts;
            segEndOutPts = std::max(segEndOutPts, newPts + newDur);
            wroteAny = true;
        }

        if (needReopenFromStart && attempt == 0) {
            didSeek = false;
            inCtx = openInputFile(ffmpeg, sourcePath, openError);
            if (!inCtx) {
                return muse::make_ret(muse::Ret::Code::InternalError, openError);
            }
            continue;
        }

        if (wroteAny) {
            outputTimelinePts = segEndOutPts;
        }
        return muse::make_ok();
    }

    return muse::make_ok();
}

muse::Ret writeMp3SilenceSegment(const FFmpegFunctions& ffmpeg,
                                 double durationSec,
                                 int sampleRate,
                                 int channels,
                                 int64_t bitRate,
                                 AVFormatContextWrapper& outCtx,
                                 const AVStreamWrapper& outAudioStream,
                                 int64_t& outputTimelinePts,
                                 int64_t& lastWrittenDts)
{
    const SilentMp3Frames synth = synthesizeSilentMp3Frames(durationSec, sampleRate, channels, bitRate);
    const AudacityAVRational sampleTB { 1, synth.sampleRate };
    const AudacityAVRational outTB = outAudioStream.GetTimeBase();
    const int64_t basePts = outputTimelinePts;

    for (int i = 0; i < synth.frameCount; ++i) {
        auto pkt = ffmpeg.CreateAVPacketWrapper();
        if (!pkt || !pkt->AllocateData(synth.frameBytes.data(), static_cast<int>(synth.frameBytes.size()))) {
            return muse::make_ret(muse::Ret::Code::InternalError, "Could not allocate packet for synthesized MP3 silence.");
        }

        const int64_t sampleStart = static_cast<int64_t>(i) * static_cast<int64_t>(synth.samplesPerFrame);
        const int64_t sampleEnd = sampleStart + static_cast<int64_t>(synth.samplesPerFrame);

        int64_t pktPts = basePts + ffmpeg.av_rescale_q(sampleStart, sampleTB, outTB);
        const int64_t nextPts = basePts + ffmpeg.av_rescale_q(sampleEnd, sampleTB, outTB);
        const int64_t pktDur = std::max<int64_t>(1, nextPts - pktPts);

        if (lastWrittenDts != AUDACITY_AV_NOPTS_VALUE && pktPts <= lastWrittenDts) {
            pktPts = lastWrittenDts + 1;
        }

        pkt->SetStreamIndex(outAudioStream.GetIndex());
        pkt->SetPresentationTimestamp(pktPts);
        pkt->SetDecompressionTimestamp(pktPts);
        pkt->SetDuration(pktDur);
        pkt->SetFlags(AUDACITY_AV_PKT_FLAG_KEY);
        pkt->SetPos(-1);

        const int writeErr = ffmpeg.av_interleaved_write_frame(outCtx.GetWrappedValue(), pkt->GetWrappedValue());
        if (writeErr < 0) {
            return muse::make_ret(muse::Ret::Code::InternalError,
                                  "FFmpeg failed while writing synthesized MP3 silence: " + ffmpegErrorString(ffmpeg, writeErr));
        }

        lastWrittenDts = pktPts;
        outputTimelinePts = std::max(outputTimelinePts, pktPts + pktDur);
    }

    return muse::make_ok();
}

AVSampleFormatFwd chooseSilenceSampleFormat(const AVCodecWrapper& codec)
{
    const AVSampleFormatFwd* fmts = codec.GetSampleFmts();
    if (fmts == nullptr) {
        return static_cast<AVSampleFormatFwd>(AUDACITY_AV_SAMPLE_FMT_FLTP);
    }

    static constexpr AudacityAVSampleFormat PREFERRED[] = {
        AUDACITY_AV_SAMPLE_FMT_FLTP,
        AUDACITY_AV_SAMPLE_FMT_FLT,
        AUDACITY_AV_SAMPLE_FMT_S16P,
        AUDACITY_AV_SAMPLE_FMT_S16,
        AUDACITY_AV_SAMPLE_FMT_S32P,
        AUDACITY_AV_SAMPLE_FMT_S32,
        AUDACITY_AV_SAMPLE_FMT_U8P,
        AUDACITY_AV_SAMPLE_FMT_U8,
    };

    for (AudacityAVSampleFormat pref : PREFERRED) {
        for (int i = 0; fmts[i] != AUDACITY_AV_SAMPLE_FMT_NONE; ++i) {
            if (fmts[i] == static_cast<AVSampleFormatFwd>(pref)) {
                return fmts[i];
            }
        }
    }

    return fmts[0] != AUDACITY_AV_SAMPLE_FMT_NONE
           ? fmts[0]
           : static_cast<AVSampleFormatFwd>(AUDACITY_AV_SAMPLE_FMT_FLTP);
}

muse::Ret writeEncodedSilenceSegment(const FFmpegFunctions& ffmpeg,
                                     double durationSec,
                                     const AVCodecContextWrapper& srcCodecCtx,
                                     AudacityAVCodecID audacityCodecId,
                                     int outFormatFlags,
                                     AVFormatContextWrapper& outCtx,
                                     const AVStreamWrapper& outAudioStream,
                                     int64_t& outputTimelinePts,
                                     int64_t& lastWrittenDts)
{
    const AVCodecIDFwd codecId = srcCodecCtx.GetCodecId();
    std::unique_ptr<AVCodecWrapper> encoder = ffmpeg.CreateEncoder(codecId);
    if (!encoder && audacityCodecId == AUDACITY_AV_CODEC_ID_OPUS) {
        encoder = ffmpeg.CreateEncoder("libopus");
        if (!encoder) {
            encoder = ffmpeg.CreateEncoder("opus");
        }
    }
    if (!encoder && audacityCodecId == AUDACITY_AV_CODEC_ID_AAC) {
        encoder = ffmpeg.CreateEncoder("aac");
    }
    if (!encoder) {
        const char* codecName = ffmpeg.avcodec_get_name ? ffmpeg.avcodec_get_name(codecId) : nullptr;
        return muse::make_ret(
            muse::Ret::Code::InternalError,
            std::string("Cannot synthesize silence for codec '") + (codecName ? codecName : "unknown")
            + "': no matching FFmpeg encoder is available.");
    }

    const AVSampleFormatFwd sampleFmt = chooseSilenceSampleFormat(*encoder);
    const char* encoderName = encoder->GetName();
    const bool supportsSmallLastFrame = (encoder->GetCapabilities() & AUDACITY_AV_CODEC_CAP_SMALL_LAST_FRAME) != 0;

    auto encCtx = ffmpeg.CreateAVCodecContextWrapperFromCodec(std::move(encoder));
    if (!encCtx) {
        return muse::make_ret(muse::Ret::Code::InternalError, "Could not allocate FFmpeg silence encoder context.");
    }

    const int sampleRate = srcCodecCtx.GetSampleRate() > 0 ? srcCodecCtx.GetSampleRate() : 48000;
    const int channels = srcCodecCtx.GetChannels() > 0 ? srcCodecCtx.GetChannels() : 2;

    encCtx->SetSampleRate(sampleRate);
    if (const AVChannelLayoutWrapper* srcLayout = srcCodecCtx.GetChannelLayout()) {
        encCtx->SetChannelLayout(srcLayout);
    } else {
        auto defaultLayout = ffmpeg.CreateDefaultChannelLayout(channels);
        encCtx->SetChannelLayout(defaultLayout.get());
    }
    encCtx->SetTimeBase(AudacityAVRational { 1, sampleRate });
    encCtx->SetSampleFmt(sampleFmt);
    encCtx->SetStrictStdCompliance(AUDACITY_FF_COMPLIANCE_EXPERIMENTAL);

    if (!isPcmOrLosslessCodec(encoderName, audacityCodecId)) {
        const int srcBitRate = srcCodecCtx.GetBitRate();
        if (srcBitRate > 0) {
            encCtx->SetBitRate(srcBitRate);
        }
        if (audacityCodecId == AUDACITY_AV_CODEC_ID_AAC) {
            encCtx->SetProfile(AUDACITY_FF_PROFILE_AAC_LOW);
        }
    }

    if ((outFormatFlags & AUDACITY_AVFMT_GLOBALHEADER) != 0) {
        encCtx->SetFlags(encCtx->GetFlags() | AUDACITY_AV_CODEC_FLAG_GLOBAL_HEADER);
    }

    const int openErr = encCtx->Open(encCtx->GetCodec());
    if (openErr < 0) {
        return muse::make_ret(muse::Ret::Code::InternalError,
                              "Could not open FFmpeg silence encoder: " + ffmpegErrorString(ffmpeg, openErr));
    }

    const int rawFrameSize = encCtx->GetFrameSize();
    const int frameSize = rawFrameSize > 0 ? rawFrameSize : 1024;
    const bool variableFrameSize = (rawFrameSize <= 1) || supportsSmallLastFrame;
    const int64_t targetSamples = std::max<int64_t>(1, static_cast<int64_t>(std::llround(std::max(0.0, durationSec) * sampleRate)));

    const AudacityAVRational encTB = encCtx->GetTimeBase();
    const AudacityAVRational outTB = outAudioStream.GetTimeBase();
    const int64_t basePts = outputTimelinePts;

    int64_t writtenSamples = 0;
    const int64_t maxEmitSamples = targetSamples + frameSize / 2;

    const auto emitEncodedPacket = [&](AVPacketWrapper& pkt) -> muse::Ret {
        if (writtenSamples >= maxEmitSamples && writtenSamples >= targetSamples) {
            return muse::make_ok();
        }

        int64_t pktDurEnc = pkt.GetConvergenceDuration();
        if (pktDurEnc <= 0) {
            pktDurEnc = static_cast<int64_t>(pkt.GetDuration());
        }
        if (pktDurEnc <= 0) {
            pktDurEnc = frameSize;
        }

        const AudacityAVRational sampleTB { 1, sampleRate };
        int64_t pktPts = basePts + ffmpeg.av_rescale_q(writtenSamples, sampleTB, outTB);
        const int64_t pktDurSamples = ffmpeg.av_rescale_q(pktDurEnc, encTB, sampleTB);
        const int64_t effectiveSamples = std::max<int64_t>(1, pktDurSamples);
        const int64_t nextPts = basePts + ffmpeg.av_rescale_q(writtenSamples + effectiveSamples, sampleTB, outTB);
        const int64_t pktDurOut = std::max<int64_t>(1, nextPts - pktPts);

        if (lastWrittenDts != AUDACITY_AV_NOPTS_VALUE && pktPts <= lastWrittenDts) {
            pktPts = lastWrittenDts + 1;
        }

        pkt.SetStreamIndex(outAudioStream.GetIndex());
        pkt.SetPresentationTimestamp(pktPts);
        pkt.SetDecompressionTimestamp(pktPts);
        pkt.SetDuration(pktDurOut);
        pkt.SetPos(-1);

        const int writeErr = ffmpeg.av_interleaved_write_frame(outCtx.GetWrappedValue(), pkt.GetWrappedValue());
        if (writeErr < 0) {
            return muse::make_ret(muse::Ret::Code::InternalError,
                                  "FFmpeg failed while writing encoded silence: " + ffmpegErrorString(ffmpeg, writeErr));
        }

        lastWrittenDts = pktPts;
        writtenSamples += effectiveSamples;
        outputTimelinePts = std::max(outputTimelinePts, pktPts + pktDurOut);
        return muse::make_ok();
    };

    const auto drainEncoder = [&](AVFrameWrapper* frame) -> muse::Ret {
        if (ffmpeg.avcodec_send_frame != nullptr && ffmpeg.avcodec_receive_packet != nullptr) {
            const int sendErr = ffmpeg.avcodec_send_frame(encCtx->GetWrappedValue(), frame ? frame->GetWrappedValue() : nullptr);
            if (sendErr < 0 && sendErr != AUDACITY_AVERROR_EOF) {
                return muse::make_ret(muse::Ret::Code::InternalError,
                                      "FFmpeg silence encoder rejected frame: " + ffmpegErrorString(ffmpeg, sendErr));
            }

            while (true) {
                auto pkt = ffmpeg.CreateAVPacketWrapper();
                const int recvErr = ffmpeg.avcodec_receive_packet(encCtx->GetWrappedValue(), pkt->GetWrappedValue());
                if (recvErr == AUDACITY_AVERROR(EAGAIN) || recvErr == AUDACITY_AVERROR_EOF) {
                    break;
                }
                if (recvErr < 0) {
                    return muse::make_ret(muse::Ret::Code::InternalError,
                                          "FFmpeg silence encoder failed: " + ffmpegErrorString(ffmpeg, recvErr));
                }

                const muse::Ret emitRet = emitEncodedPacket(*pkt);
                if (!emitRet) {
                    return emitRet;
                }
            }
            return muse::make_ok();
        }

        if (ffmpeg.avcodec_encode_audio2 != nullptr) {
            auto pkt = ffmpeg.CreateAVPacketWrapper();
            int gotOutput = 0;
            const int encErr = ffmpeg.avcodec_encode_audio2(
                encCtx->GetWrappedValue(), pkt->GetWrappedValue(),
                frame ? frame->GetWrappedValue() : nullptr, &gotOutput);
            if (encErr < 0) {
                return muse::make_ret(muse::Ret::Code::InternalError,
                                      "FFmpeg legacy silence encoder failed: " + ffmpegErrorString(ffmpeg, encErr));
            }
            if (gotOutput) {
                return emitEncodedPacket(*pkt);
            }
            return muse::make_ok();
        }

        return muse::make_ret(muse::Ret::Code::InternalError, "FFmpeg encoding functions are unavailable.");
    };

    const uint8_t silenceFillByte
        = (sampleFmt == AUDACITY_AV_SAMPLE_FMT_U8 || sampleFmt == AUDACITY_AV_SAMPLE_FMT_U8P) ? 0x80 : 0x00;

    int64_t sentSamples = 0;
    while (sentSamples < targetSamples) {
        const int64_t remaining = targetSamples - sentSamples;
        const int nbSamples = variableFrameSize
                              ? static_cast<int>(std::min<int64_t>(frameSize, remaining))
                              : frameSize;

        const int bufferSize = ffmpeg.av_samples_get_buffer_size(nullptr, channels, nbSamples, sampleFmt, 0);
        if (bufferSize <= 0) {
            return muse::make_ret(muse::Ret::Code::InternalError, "Could not compute FFmpeg silence frame buffer size.");
        }

        AVDataBuffer<uint8_t> sampleBuffer = ffmpeg.CreateMemoryBuffer<uint8_t>(bufferSize);
        if (sampleBuffer.empty()) {
            return muse::make_ret(muse::Ret::Code::InternalError, "Could not allocate FFmpeg silence sample buffer.");
        }
        std::memset(sampleBuffer.data(), silenceFillByte, static_cast<size_t>(bufferSize));

        auto frame = ffmpeg.CreateAVFrameWrapper();
        if (!frame) {
            return muse::make_ret(muse::Ret::Code::InternalError, "Could not allocate FFmpeg silence frame.");
        }
        frame->SetSamplesCount(nbSamples);
        frame->SetFormat(sampleFmt);
        frame->SetSampleRate(sampleRate);
        frame->SetChannelLayout(encCtx->GetChannelLayout());
        frame->SetPresentationTimestamp(sentSamples);

        const int fillErr = ffmpeg.avcodec_fill_audio_frame(
            frame->GetWrappedValue(), channels, sampleFmt, sampleBuffer.data(), bufferSize, 0);
        if (fillErr < 0) {
            return muse::make_ret(muse::Ret::Code::InternalError,
                                  "Could not fill FFmpeg silence audio frame: " + ffmpegErrorString(ffmpeg, fillErr));
        }

        const muse::Ret sendRet = drainEncoder(frame.get());
        if (!sendRet) {
            return sendRet;
        }
        sentSamples += nbSamples;
    }

    // Flush delayed packets from the encoder
    const muse::Ret flushRet = drainEncoder(nullptr);
    if (!flushRet) {
        return flushRet;
    }

    return muse::make_ok();
}
}

NoReencodeProjectSnapshot captureNoReencodeSnapshot(au::au3::Au3Project& project,
                                                    const muse::io::path_t& projectPath,
                                                    const muse::io::path_t& importedFilePath,
                                                    const std::vector<muse::io::path_t>& recentFiles)
{
    NoReencodeProjectSnapshot snapshot;
    snapshot.projectName = au3::wxToStdString(project.GetProjectName());
    snapshot.projectPath = projectPath;
    snapshot.importedFilePath = importedFilePath;
    snapshot.recentFiles = recentFiles;

    const std::string initialImport = au3::wxToStdString(project.GetInitialImportPath());
    if (!initialImport.empty()) {
        snapshot.initialImportDir = muse::io::path_t(initialImport);
    }

    snapshot.masterActiveEffects = collectActiveEffects(RealtimeEffectList::Get(project));

    UndoManager::Get(project).VisitStates([&snapshot](const UndoStackElem& elem) {
        const std::string desc = au3::wxToStdString(elem.description.Translation());
        if (!desc.empty()) {
            snapshot.undoDescriptions.push_back(desc);
        }
    }, true /*newestFirst*/);

    const TrackList& tracks = TrackList::Get(project);
    int waveIdx = 0;
    for (const WaveTrack* waveTrack : tracks.Any<const WaveTrack>()) {
        NoReencodeTrack trackInfo;
        trackInfo.index = waveIdx++;
        trackInfo.name = au3::wxToStdString(waveTrack->GetName());
        trackInfo.muted = waveTrack->GetMute();
        trackInfo.solo = waveTrack->GetSolo();
        trackInfo.volume = static_cast<double>(waveTrack->GetVolume());
        trackInfo.pan = static_cast<double>(waveTrack->GetPan());
        trackInfo.activeEffects = collectActiveEffects(RealtimeEffectList::Get(*waveTrack));

        const double trackRate = waveTrack->GetRate();
        for (const auto& clip : waveTrack->SortedIntervalArray()) {
            if (!clip) {
                continue;
            }
            NoReencodeClip clipInfo;
            clipInfo.playStart = clip->GetPlayStartTime();
            clipInfo.playEnd = clip->GetPlayEndTime();
            clipInfo.sequenceStart = clip->GetSequenceStartTime();
            clipInfo.trimLeft = clip->GetTrimLeft();
            clipInfo.trimRight = clip->GetTrimRight();

            const double clipRate = clip->GetRate() > 0 ? static_cast<double>(clip->GetRate()) : trackRate;
            if (clipRate > 0.0) {
                clipInfo.sequenceDuration = clip->GetSequenceSamplesCount().as_double() / clipRate;
            }

            clipInfo.stretchRatio = clip->GetStretchRatio();
            clipInfo.centShift = clip->GetCentShift();
            clipInfo.hasNonUnitEnvelope = hasNonUnityEnvelope(clip->GetEnvelope());
            clipInfo.name = au3::wxToStdString(clip->GetName());
            trackInfo.clips.push_back(std::move(clipInfo));
        }

        snapshot.tracks.push_back(std::move(trackInfo));
    }

    int labelIdx = 0;
    for (const LabelTrack* labelTrack : tracks.Any<const LabelTrack>()) {
        NoReencodeLabelTrack labelTrackInfo;
        labelTrackInfo.index = labelIdx++;
        labelTrackInfo.name = au3::wxToStdString(labelTrack->GetName());
        for (const LabelStruct& lbl : labelTrack->GetLabels()) {
            NoReencodeLabel labelInfo;
            labelInfo.start = lbl.getT0();
            labelInfo.end = lbl.getT1();
            labelInfo.title = au3::wxToStdString(lbl.title);
            labelTrackInfo.labels.push_back(std::move(labelInfo));
        }
        snapshot.labelTracks.push_back(std::move(labelTrackInfo));
    }

    return snapshot;
}

muse::RetVal<NoReencodeMediaInfo> probeNoReencodeMedia(const muse::io::path_t& sourcePath)
{
    std::shared_ptr<FFmpegFunctions> ffmpeg = FFmpegFunctions::Load();
    if (!ffmpeg) {
        return muse::make_ret(muse::Ret::Code::NotSupported,
                              "FFmpeg libraries are required for Export without re-encoding.");
    }

    std::string openError;
    auto inCtx = openInputFile(*ffmpeg, sourcePath, openError);
    if (!inCtx) {
        return muse::make_ret(muse::Ret::Code::InternalError, openError);
    }

    const int audioIdx = findPrimaryAudioStreamIndex(*inCtx);
    if (audioIdx < 0) {
        return muse::make_ret(muse::Ret::Code::InternalError,
                              "Source file contains no audio stream: " + sourcePath.toStdString());
    }

    const AVStreamWrapper* audioStream = inCtx->GetStream(audioIdx);
    auto audioCodecCtx = audioStream->GetAVCodecContext();

    NoReencodeMediaInfo info;
    info.durationSec = computeDurationSec(*inCtx, audioStream);
    const AVInputFormatWrapper* inFmt = inCtx->GetInputFormat();
    if (inFmt && inFmt->GetName()) {
        info.containerName = inFmt->GetName();
    }

    const AVCodecIDFwd codecId = audioStream->GetAVCodecID();
    if (ffmpeg->avcodec_get_name) {
        if (const char* name = ffmpeg->avcodec_get_name(codecId)) {
            info.audioCodecName = name;
        }
    }

    if (audioCodecCtx) {
        info.sampleRate = audioCodecCtx->GetSampleRate();
        info.channels = audioCodecCtx->GetChannels();
        info.bitRate = audioCodecCtx->GetBitRate();
    }
    if (info.bitRate <= 0 && inCtx->GetBitRate() > 0) {
        info.bitRate = inCtx->GetBitRate();
    }

    const unsigned int streamCount = inCtx->GetStreamsCount();
    for (unsigned int i = 0; i < streamCount; ++i) {
        const AVStreamWrapper* stream = inCtx->GetStream(static_cast<int>(i));
        if (!stream || !stream->IsVideo()) {
            continue;
        }
        if ((stream->GetDisposition() & AUDACITY_AV_DISPOSITION_ATTACHED_PIC) != 0) {
            info.hasAttachedPic = true;
        } else {
            info.hasRealVideo = true;
        }
    }

    return muse::RetVal<NoReencodeMediaInfo>::make_ok(info);
}

muse::Ret exportStreamCopy(const muse::io::path_t& sourcePath,
                           const std::vector<NoReencodeSegment>& segments,
                           const muse::io::path_t& outputPath,
                           const Tags* tags,
                           bool replaceMetadata)
{
    if (segments.empty()) {
        return muse::make_ret(muse::Ret::Code::BadArgs, "No segments to export.");
    }

    std::shared_ptr<FFmpegFunctions> ffmpeg = FFmpegFunctions::Load();
    if (!ffmpeg) {
        return muse::make_ret(muse::Ret::Code::NotSupported,
                              "FFmpeg libraries are required for Export without re-encoding.");
    }

    std::string openError;
    auto probeCtx = openInputFile(*ffmpeg, sourcePath, openError);
    if (!probeCtx) {
        return muse::make_ret(muse::Ret::Code::InternalError, openError);
    }

    const int audioStreamIdx = findPrimaryAudioStreamIndex(*probeCtx);
    if (audioStreamIdx < 0) {
        return muse::make_ret(muse::Ret::Code::InternalError, "Source media file contains no audio stream.");
    }

    const AVStreamWrapper* inAudioStream = probeCtx->GetStream(audioStreamIdx);
    auto srcAudioCodecCtx = inAudioStream->GetAVCodecContext();
    if (!srcAudioCodecCtx) {
        return muse::make_ret(muse::Ret::Code::InternalError, "Could not inspect source audio stream parameters.");
    }

    const double sourceDurationSec = computeDurationSec(*probeCtx, inAudioStream);
    const int sampleRate = srcAudioCodecCtx->GetSampleRate();
    const int channels = srcAudioCodecCtx->GetChannels();
    const int64_t bitRate = srcAudioCodecCtx->GetBitRate() > 0 ? srcAudioCodecCtx->GetBitRate() : probeCtx->GetBitRate();
    const AudacityAVCodecID audacityCodecId = ffmpeg->GetAudacityCodecID
                                              ? ffmpeg->GetAudacityCodecID(inAudioStream->GetAVCodecID())
                                              : AudacityAVCodecID(AUDACITY_AV_CODEC_ID_NONE);

    const muse::io::path_t tempPath = makeSiblingTempPath(outputPath);
    bool succeeded = false;
    muse::Defer cleanupTemp([&]() {
        if (!succeeded) {
            QFile::remove(tempPath.toQString());
        }
    });

    {
        auto outFormat = guessOutputFormat(*ffmpeg, outputPath, *probeCtx);
        if (!outFormat || outFormat->GetWrappedValue() == nullptr) {
            return muse::make_ret(muse::Ret::Code::InternalError,
                                  "Could not determine FFmpeg output container for: " + outputPath.toStdString());
        }

        const int outFormatFlags = outFormat->GetFlags();
        const std::string outFormatName = outFormat->GetName() ? outFormat->GetName() : std::string();

        auto outCtx = ffmpeg->CreateAVFormatContext();
        if (!outCtx) {
            return muse::make_ret(muse::Ret::Code::InternalError, "Could not allocate FFmpeg output format context.");
        }

        outCtx->SetOutputFormat(std::move(outFormat));
        outCtx->SetFilename(tempPath.toStdString().c_str());

        auto outAudioStream = outCtx->CreateStream();
        if (!outAudioStream) {
            return muse::make_ret(muse::Ret::Code::InternalError, "Could not create FFmpeg output audio stream.");
        }

        const int copyErr = outAudioStream->CopyParametersFrom(*inAudioStream);
        if (copyErr < 0) {
            return muse::make_ret(muse::Ret::Code::InternalError,
                                  "Could not copy audio stream parameters: " + ffmpegErrorString(*ffmpeg, copyErr));
        }

        outAudioStream->SetTimeBase(inAudioStream->GetTimeBase());
        outAudioStream->SetId(0);

        if (tags != nullptr && replaceMetadata) {
            AVDictionaryWrapper metadata(*ffmpeg);
            for (const auto& [key, value] : FFmpegMetadata::ExportEntries(*tags)) {
                metadata.Set(key, value, 0);
            }
            outCtx->SetMetadata(metadata);
            outAudioStream->SetMetadata(metadata);
        } else if (!replaceMetadata) {
            outCtx->SetMetadata(probeCtx->GetMetadata());
            outAudioStream->SetMetadata(inAudioStream->GetMetadata());
        }

        if ((outFormatFlags & AUDACITY_AVFMT_NOFILE) == 0) {
            const auto ioRes = outCtx->OpenOutputContext(au3::wxFromPath(tempPath));
            if (ioRes != AVIOContextWrapper::OpenResult::Success) {
                return muse::make_ret(muse::Ret::Code::InternalError,
                                      "Could not open output file for writing: " + outputPath.toStdString());
            }
        }

        AVDictionaryWrapper muxOpts(*ffmpeg);
        if (outFormatName == "mp3") {
            muxOpts.Set("id3v2_version", "3", 0);
        }
        AVDictionary* optDict = muxOpts.Release();
        const int headerErr = ffmpeg->avformat_write_header(outCtx->GetWrappedValue(), optDict ? &optDict : nullptr);
        AVDictionaryWrapper cleanupOpts(*ffmpeg, optDict);
        if (headerErr < 0) {
            return muse::make_ret(muse::Ret::Code::InternalError,
                                  "Could not write output container header: " + ffmpegErrorString(*ffmpeg, headerErr));
        }

        int64_t outputTimelinePts = 0;
        int64_t lastWrittenDts = AUDACITY_AV_NOPTS_VALUE;

        for (const NoReencodeSegment& segment : segments) {
            muse::Ret segRet = muse::make_ok();
            if (segment.isSilence) {
                if (audacityCodecId == AUDACITY_AV_CODEC_ID_MP3) {
                    segRet = writeMp3SilenceSegment(
                        *ffmpeg, segment.duration(), sampleRate, channels, bitRate,
                        *outCtx, *outAudioStream, outputTimelinePts, lastWrittenDts);
                } else {
                    segRet = writeEncodedSilenceSegment(
                        *ffmpeg, segment.duration(), *srcAudioCodecCtx, audacityCodecId, outFormatFlags,
                        *outCtx, *outAudioStream, outputTimelinePts, lastWrittenDts);
                }
            } else {
                segRet = writeAudioSegment(
                    *ffmpeg, sourcePath, audioStreamIdx, sourceDurationSec, sampleRate, audacityCodecId,
                    segment, *outCtx, *outAudioStream, outputTimelinePts, lastWrittenDts);
            }

            if (!segRet) {
                return segRet;
            }
        }

        const int trailerErr = ffmpeg->av_write_trailer(outCtx->GetWrappedValue());
        if (trailerErr < 0) {
            return muse::make_ret(muse::Ret::Code::InternalError,
                                  "Could not write output container trailer: " + ffmpegErrorString(*ffmpeg, trailerErr));
        }
    }

    // Release input context before renaming so overwriting sourcePath in-place works on Windows too.
    srcAudioCodecCtx.reset();
    probeCtx.reset();

    const QString destQPath = outputPath.toQString();
    const QString tempQPath = tempPath.toQString();
    if (QFile::exists(destQPath) && !QFile::remove(destQPath)) {
        return muse::make_ret(muse::Ret::Code::InternalError,
                              "Could not replace existing output file: " + outputPath.toStdString());
    }
    if (!QFile::rename(tempQPath, destQPath)) {
        return muse::make_ret(muse::Ret::Code::InternalError,
                              "Could not move exported file into place: " + outputPath.toStdString());
    }

    succeeded = true;
    return muse::make_ok();
}
}

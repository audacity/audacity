/**********************************************************************

  Audacity: A Digital Audio Editor

  WaveClip.cpp

  ?? Dominic Mazzoni
  ?? Markus Meyer

*******************************************************************//**

\class WaveClip
\brief This allows multiple clips to be a part of one WaveTrack.

*//*******************************************************************/
#include "WaveClip.h"

#include <atomic>
#include <math.h>
#include <numeric>
#include <optional>
#include <vector>
#include <wx/log.h>

#include "au3-basic-ui/BasicUI.h"
#include "au3-mixer/Envelope.h"
#include "au3-exceptions/InconsistencyException.h"
#include "au3-math/Resample.h"
#include "Sequence.h"
#include "au3-time-and-pitch/TimeAndPitchInterface.h"
#include "au3-exceptions/UserException.h"

#include "framework/global/realfn.h"

#ifdef _OPENMP
#include <omp.h>
#endif

const char* WaveClip::WaveClip_tag = "waveclip";

WaveClipListener::~WaveClipListener() = default;

void WaveClipListener::WriteXMLAttributes(XMLWriter&) const
{
}

bool WaveClipListener::HandleXMLAttribute(
    const std::string_view&, const XMLAttributeValueView&)
{
    return false;
}

void WaveClipListener::MakeStereo(WaveClipListener&&, bool)
{
}

void WaveClipListener::SwapChannels()
{
}

void WaveClipListener::Erase(size_t)
{
}

WaveClipChannel::~WaveClipChannel() = default;

Envelope& WaveClipChannel::GetEnvelope()
{
    return GetClip().GetEnvelope();
}

const Envelope& WaveClipChannel::GetEnvelope() const
{
    return GetClip().GetEnvelope();
}

bool WaveClipChannel::Intersects(double t0, double t1) const
{
    return GetClip().IntersectsPlayRegion(t0, t1);
}

double WaveClipChannel::Start() const
{
    return GetClip().GetPlayStartTime();
}

double WaveClipChannel::End() const
{
    return GetClip().GetCommittedEndTime();
}

AudioSegmentSampleView
WaveClipChannel::GetSampleView(double t0, double t1, bool mayThrow) const
{
    return GetClip().GetSampleView(miChannel, t0, t1, mayThrow);
}

bool WaveClipChannel::WithinPlayRegion(double t) const
{
    return GetClip().WithinPlayRegion(t);
}

double WaveClipChannel::SamplesToTime(sampleCount s) const noexcept
{
    return GetClip().SamplesToTime(s);
}

bool WaveClipChannel::HasPitchOrSpeed() const
{
    return GetClip().HasPitchOrSpeed();
}

double WaveClipChannel::GetTrimLeft() const
{
    return GetClip().GetTrimLeft();
}

bool WaveClipChannel::GetSamples(samplePtr buffer, sampleFormat format,
                                 sampleCount start, size_t len, bool mayThrow) const
{
    return GetClip().GetSamples(miChannel, buffer, format, start, len, mayThrow);
}

AudioSegmentSampleView WaveClipChannel::GetSampleView(
    sampleCount start, size_t length, bool mayThrow) const
{
    return GetClip().GetSampleView(miChannel, start, length, mayThrow);
}

const Sequence& WaveClipChannel::GetSequence() const
{
    const auto pSequence = GetClip().GetSequence(miChannel);
    // Assume sufficiently wide clip
    assert(pSequence);
    return *pSequence;
}

constSamplePtr WaveClipChannel::GetAppendBuffer() const
{
    return GetClip().GetAppendBuffer(miChannel);
}

size_t WaveClipChannel::GetAppendBufferLen() const
{
    return GetClip().GetAppendBufferLen(miChannel);
}

const BlockArray* WaveClipChannel::GetSequenceBlockArray() const
{
    return GetClip().GetSequenceBlockArray(miChannel);
}

std::pair<float, float>
WaveClipChannel::GetMinMax(double t0, double t1, bool mayThrow) const
{
    return GetClip().GetMinMax(miChannel, t0, t1, mayThrow);
}

float WaveClipChannel::GetRMS(double t0, double t1, bool mayThrow) const
{
    return GetClip().GetRMS(miChannel, t0, t1, mayThrow);
}

sampleCount WaveClipChannel::GetPlayStartSample() const
{
    return GetClip().GetPlayStartSample();
}

sampleCount WaveClipChannel::GetPlayEndSample() const
{
    return GetClip().GetPlayEndSample();
}

void WaveClipChannel::SetSamples(constSamplePtr buffer, sampleFormat format,
                                 sampleCount start, size_t len, sampleFormat effectiveFormat)
{
    return GetClip().SetSamples(miChannel,
                                buffer, format, start, len, effectiveFormat);
}

void WaveClipChannel::WriteXML(XMLWriter& xmlFile) const
{
    GetClip().WriteXML(miChannel, xmlFile);
}

double WaveClipChannel::GetTrimRight() const
{
    return GetClip().GetTrimRight();
}

sampleCount WaveClipChannel::GetVisibleSampleCount() const
{
    return GetClip().GetVisibleSampleCount();
}

int WaveClipChannel::GetRate() const
{
    return GetClip().GetRate();
}

double WaveClipChannel::GetPlayStartTime() const
{
    return GetClip().GetPlayStartTime();
}

double WaveClipChannel::GetPlayEndTime() const
{
    return GetClip().GetPlayEndTime();
}

double WaveClipChannel::GetPlayDuration() const
{
    return GetPlayEndTime() - GetPlayStartTime();
}

sampleCount WaveClipChannel::TimeToSamples(double time) const
{
    return GetClip().TimeToSamples(time);
}

double WaveClipChannel::GetStretchRatio() const
{
    return GetClip().GetStretchRatio();
}

static int64_t s_lastClipId = 0;
//! StaffPad until the application says otherwise: what clips did before
static std::atomic<StretchMethod> s_defaultStretchMethod { StretchMethod::StaffPad };

int64_t WaveClip::NewID()
{
    return ++s_lastClipId;
}

WaveClip::WaveClip(size_t width,
                   const SampleBlockFactoryPtr& factory,
                   sampleFormat format, int rate)
    : mStretchMethod{s_defaultStretchMethod.load()}
{
    mId = ++s_lastClipId;
    assert(width > 0);
    mRate = rate;
    mSequences.resize(width);
    for (auto& pSequence : mSequences) {
        pSequence = std::make_unique<Sequence>(factory,
                                               SampleFormats { narrowestSampleFormat, format });
    }

    mEnvelope = std::make_unique<Envelope>(true, 1e-7, 4.0, 1.0);
    assert(CheckInvariants());
}

WaveClip::WaveClip(
    const WaveClip& orig, const SampleBlockFactoryPtr& factory,
    bool copyGroupId, CreateToken token)
    : mCentShift{orig.mCentShift}
    , mPitchAndSpeedPreset{orig.mPitchAndSpeedPreset}
    , mStretchMethod{orig.mStretchMethod}
    , mClipStretchRatio{orig.mClipStretchRatio}
    , mVersion{orig.mVersion + 1}
{
    // essentially a copy constructor - but you must pass in the
    // current sample block factory, because we might be copying
    // from one project to another

    mId = orig.mId;
    mSequenceOffset = orig.mSequenceOffset;
    mTrimLeft = orig.mTrimLeft;
    mTrimRight = orig.mTrimRight;
    mRate = orig.mRate;
    mStretchToMatchProjectTempo = orig.mStretchToMatchProjectTempo;

    // Deep copy of attachments
    Attachments& attachments = *this;
    attachments = orig;
    ClipAttachments& clipAttachments = *this;
    clipAttachments = orig;
    ClipAttachments::ForEach([this](ClipInterfaceAttachment& attachment) {
        attachment.Reparent(*this);
    });

    mSequences.reserve(orig.NChannels());
    if (!token.emptyCopy) {
        for (auto& pSequence : orig.mSequences) {
            mSequences.push_back(std::make_unique<Sequence>(*pSequence, factory));
        }
    }

    mEnvelope = std::make_unique<Envelope>(*orig.mEnvelope);

    mName = orig.mName;

    if (copyGroupId) {
        mGroupId = orig.mGroupId;
    }

    mIsPlaceholder = orig.GetIsPlaceholder();

    mColorIndex = orig.mColorIndex;

    mSelected = orig.mSelected;

    assert(NChannels() == (token.emptyCopy ? 0 : orig.NChannels()));
    assert(token.emptyCopy || CheckInvariants());
}

WaveClip::WaveClip(
    const WaveClip& orig, const SampleBlockFactoryPtr& factory,
    bool copyGroupId, double t0, double t1)
    : mCentShift{orig.mCentShift}
    , mStretchMethod{orig.mStretchMethod}
    , mClipStretchRatio{orig.mClipStretchRatio}
    , mVersion{orig.mVersion + 1}
{
    assert(orig.CountSamples(t0, t1) > 0);

    mId = orig.mId;
    mSequenceOffset = orig.mSequenceOffset;

    //Adjust trim values to sample-boundary
    if (t0 > orig.GetPlayStartTime()) {
        const auto s0 = orig.TimeToSamples(t0 - orig.GetSequenceStartTime());
        mTrimLeft = orig.SamplesToTime(s0);
    } else {
        mTrimLeft = orig.mTrimLeft;
    }

    if (t1 < orig.GetPlayEndTime()) {
        const auto s1 = orig.TimeToSamples(orig.GetSequenceEndTime() - t1);
        mTrimRight = orig.SamplesToTime(s1);
    } else {
        mTrimRight = orig.mTrimRight;
    }

    mRate = orig.mRate;
    mStretchToMatchProjectTempo = orig.mStretchToMatchProjectTempo;

    // Deep copy of attachments
    Attachments& attachments = *this;
    attachments = orig;
    ClipAttachments& clipAttachments = *this;
    clipAttachments = orig;
    ClipAttachments::ForEach([this](ClipInterfaceAttachment& attachment) {
        attachment.Reparent(*this);
    });

    mIsPlaceholder = orig.GetIsPlaceholder();

    mSequences.reserve(orig.NChannels());
    for (auto& pSequence : orig.mSequences) {
        mSequences.push_back(
            std::make_unique<Sequence>(*pSequence, factory));
    }

    mEnvelope = std::make_unique<Envelope>(*orig.mEnvelope);

    if (copyGroupId) {
        mGroupId = orig.mGroupId;
    }

    mColorIndex = orig.mColorIndex;

    mSelected = orig.mSelected;

    assert(NChannels() == orig.NChannels());
    assert(CheckInvariants());
}

WaveClip::~WaveClip()
{
    Observer::Publisher<WaveClipDtorCalled>::Publish(WaveClipDtorCalled {});
}

int64_t WaveClip::GetId() const
{
    return mId;
}

void WaveClip::SetId(int64_t id)
{
    mId = id;
}

int64_t WaveClip::GetVersion() const
{
    return mVersion;
}

double WaveClip::Start() const
{
    return GetPlayStartTime();
}

double WaveClip::End() const
{
    return GetPlayEndTime();
}

std::shared_ptr<ChannelInterval> WaveClip::DoGetChannel(size_t iChannel)
{
    return std::make_shared<Channel>(*this, iChannel);
}

AudioSegmentSampleView WaveClip::GetSampleView(
    size_t ii, sampleCount start, size_t length, bool mayThrow) const
{
    assert(ii < NChannels());
    return mSequences[ii]->GetFloatSampleView(
        start + TimeToSamples(mTrimLeft), length, mayThrow);
}

AudioSegmentSampleView WaveClip::GetSampleView(
    size_t iChannel, double t0, double t1, bool mayThrow) const
{
    assert(iChannel < NChannels());
    const auto start = TimeToSamples(std::max(0., t0));
    const auto length
        =(std::min(GetNumSamples(), TimeToSamples(t1)) - start).as_size_t();
    return GetSampleView(iChannel, start, length, mayThrow);
}

size_t WaveClip::NChannels() const
{
    return mSequences.size();
}

bool WaveClip::GetSamples(size_t ii,
                          samplePtr buffer, sampleFormat format,
                          sampleCount start, size_t len, bool mayThrow) const
{
    assert(ii < NChannels());
    return mSequences[ii]
           ->Get(buffer, format, start + TimeToSamples(mTrimLeft), len, mayThrow);
}

bool WaveClip::GetSamples(samplePtr buffers[], sampleFormat format,
                          sampleCount start, size_t len, bool mayThrow) const
{
    bool result = true;
    for (size_t ii = 0, width = NChannels(); result && ii < width; ++ii) {
        result = GetSamples(ii, buffers[ii], format, start, len, mayThrow);
    }
    return result;
}

/*! @excsafety{Strong} */
void WaveClip::SetSamples(size_t ii,
                          constSamplePtr buffer, sampleFormat format,
                          sampleCount start, size_t len, sampleFormat effectiveFormat)
{
    StrongInvariantScope scope{ *this };
    assert(ii < NChannels());

    mVersion++;

    // use Strong-guarantee
    mSequences[ii]->SetSamples(buffer, format,
                               start + TimeToSamples(mTrimLeft), len, effectiveFormat);

    // use No-fail-guarantee
    MarkChanged();
}

void WaveClip::SetEnvelope(std::unique_ptr<Envelope> p)
{
    assert(p);
    mEnvelope = move(p);
}

const BlockArray* WaveClip::GetSequenceBlockArray(size_t ii) const
{
    assert(ii < NChannels());
    return &mSequences[ii]->GetBlockArray();
}

size_t WaveClip::GetAppendBufferLen(size_t iChannel) const
{
    assert(iChannel < NChannels());
    return mSequences[iChannel]->GetAppendBufferLen();
}

void WaveClip::DiscardRightChannel()
{
    mSequences.resize(1);
    this->Attachments::ForEach([](WaveClipListener& attachment){
        attachment.Erase(1);
    });
    assert(NChannels() == 1);
    assert(CheckInvariants());
}

void WaveClip::SwapChannels()
{
    assert(NChannels() == 2);
    this->Attachments::ForEach([](WaveClipListener& attachment){
        attachment.SwapChannels();
    });
    std::swap(mSequences[0], mSequences[1]);
    mVersion++;
    assert(CheckInvariants());
    MarkChanged();
}

// Used with recording so clip points to the same
// data as pending clip
void WaveClip::LinkToOtherSource(WaveClip& srcClip)
{
    mSequences = srcClip.GetSequences();
}

void WaveClip::TransferSequence(WaveClip& origClip, WaveClip& newClip)
{
    // Move right channel into result
    newClip.mSequences.resize(1);
    newClip.mSequences[0] = move(origClip.mSequences[1]);
    // Delayed satisfaction of the class invariants after the empty construction
    newClip.CheckInvariants();
}

std::shared_ptr<WaveClip> WaveClip::SplitChannels()
{
    assert(NChannels() == 2);

    // Make empty copy of this
    CreateToken token{ true };
    auto result = std::make_shared<WaveClip>(*this, GetFactory(), true, token);

    // Move one Sequence
    TransferSequence(*this, *result);

    // Fix attachments in the new clip
    result->Attachments::ForEach([](WaveClipListener& attachment){
        attachment.Erase(0);
    });
    assert(result->CheckInvariants());

    // This call asserts invariants for this clip
    DiscardRightChannel();

    // Assign new IDs from newly created clips
    SetId(NewID());
    result->SetId(NewID());

    // Assert postconditions
    assert(NChannels() == 1);
    assert(result->NChannels() == 1);
    return result;
}

void WaveClip::MakeStereo(WaveClip&& other, bool mustAlign)
{
    assert(NChannels() == 1);
    assert(other.NChannels() == 1);
    assert(GetSampleFormats() == other.GetSampleFormats());
    assert(GetFactory() == other.GetFactory());
    assert(!mustAlign || GetNumSamples() == other.GetNumSamples());

    mSequences.resize(2);
    mSequences[1] = move(other.mSequences[0]);

    this->Attachments::ForCorresponding(other,
                                        [mustAlign](WaveClipListener* pLeft, WaveClipListener* pRight){
        // Precondition of callback from ClientData::Site
        assert(pLeft && pRight);
        pLeft->MakeStereo(std::move(*pRight), mustAlign);
    });

    if (mustAlign) {
        assert(StrongInvariant());
    } else {
        assert(CheckInvariants());
    }
}

void WaveClip::MakeStereo()
{
    if (NChannels() == 2) {
        return;
    }
    constexpr auto mustAlign = true; // Since they're the same ...
    MakeStereo(WaveClip(*this, GetFactory(), true, CreateToken {}), mustAlign);
}

bool WaveClip::MakeMono(const std::function<void(double)>& progress, const std::function<bool()>& cancel, float leftWeight,
                        float rightWeight)
{
    if (NChannels() == 1) {
        return true;
    }
    constexpr auto blockSize = 1024;
    auto n = 0;

    auto mix = std::make_unique<Sequence>(GetFactory(), SampleFormats { floatSample, floatSample });
    std::optional<AudioSegmentSampleView> leftView;
    std::optional<AudioSegmentSampleView> rightView;
    const auto nSamples = mSequences[0]->GetNumSamples();
    while (n < nSamples)
    {
        const auto len
            =std::min<sampleCount>(blockSize, nSamples - n)
              .as_size_t();
        leftView.emplace(mSequences[0]->GetFloatSampleView(n, len, true));
        rightView.emplace(mSequences[1]->GetFloatSampleView(n, len, true));
        std::array<float, blockSize> buffer;
        std::array<float, blockSize> right;
        buffer.fill(0);
        right.fill(0);
        leftView->AddTo(buffer.data(), len);
        rightView->AddTo(right.data(), len);
        for (size_t i = 0; i < len; ++i) {
            buffer[i] = buffer[i] * leftWeight + right[i] * rightWeight;
        }
        mix->Append(
            reinterpret_cast<constSamplePtr>(buffer.data()), floatSample, len, 1,
            floatSample);
        n += len;
        progress(n / nSamples.as_double());
        if (cancel()) {
            return false;
        }
    }
    mix->Flush();

    mSequences.resize(1);
    mSequences[0] = std::move(mix);

    return true;
}

size_t WaveClip::GreatestAppendBufferLen() const
{
    size_t result = 0;
    for (size_t iChannel = 0; iChannel < NChannels(); ++iChannel) {
        result = std::max(result, mSequences[iChannel]->GetAppendBufferLen());
    }
    return result;
}

void WaveClip::OnProjectTempoChange(
    const std::optional<double>& oldTempo, double newTempo)
{
    if (!oldTempo.has_value()) {
        return;
    }

    const auto ratioChange = oldTempo.value() / newTempo;
    mSequenceOffset *= ratioChange;
    if (!mStretchToMatchProjectTempo) {
        // Keep the clip where it is musically, but leave its speed alone.
        mSequenceOffset += ((mTrimLeft * ratioChange) - mTrimLeft);
        return;
    }
    mTrimLeft *= ratioChange;
    mTrimRight *= ratioChange;
    mEnvelope->RescaleTimesBy(ratioChange);
    const auto oldStretchRatio = mClipStretchRatio;
    mClipStretchRatio *= ratioChange;
    Observer::Publisher<StretchRatioChange>::Publish(
        StretchRatioChange { oldStretchRatio, mClipStretchRatio });
}

void WaveClip::StretchLeftTo(double to)
{
    const auto pet = GetPlayEndTime();
    if (to >= pet) {
        return;
    }
    const auto oldPlayDuration = pet - GetPlayStartTime();
    const auto newPlayDuration = pet - to;
    const auto ratioChange = newPlayDuration / oldPlayDuration;
    mSequenceOffset = pet - (pet - mSequenceOffset) * ratioChange;
    mTrimLeft *= ratioChange;
    mTrimRight *= ratioChange;
    const auto oldStretchRatio = mClipStretchRatio;
    mClipStretchRatio *= ratioChange;
    mEnvelope->SetOffset(mSequenceOffset);
    mEnvelope->RescaleTimesBy(ratioChange);
    Observer::Publisher<StretchRatioChange>::Publish(
        StretchRatioChange { oldStretchRatio, mClipStretchRatio });
}

void WaveClip::StretchRightTo(double to)
{
    const auto pst = GetPlayStartTime();
    if (to <= pst) {
        return;
    }
    const auto oldPlayDuration = GetPlayEndTime() - pst;
    const auto newPlayDuration = to - pst;
    const auto ratioChange = newPlayDuration / oldPlayDuration;
    StretchBy(ratioChange);
}

void WaveClip::StretchBy(double ratio)
{
    const auto pst = GetPlayStartTime();
    mSequenceOffset = pst - mTrimLeft * ratio;
    mTrimLeft *= ratio;
    mTrimRight *= ratio;
    const auto oldStretchRatio = mClipStretchRatio;
    mClipStretchRatio *= ratio;
    mEnvelope->SetOffset(mSequenceOffset);
    mEnvelope->RescaleTimesBy(ratio);
    Observer::Publisher<StretchRatioChange>::Publish(
        StretchRatioChange { oldStretchRatio, mClipStretchRatio });
}

double WaveClip::GetStretchRatio() const
{
    return mClipStretchRatio;
}

int WaveClip::GetCentShift() const
{
    return mCentShift;
}

Observer::Subscription
WaveClip::SubscribeToCentShiftChange(std::function<void(int)> cb) const
{
    // Consider the list of subcribers as a mutable member that doesn't change
    // real state
    return const_cast<WaveClip*>(this)->
           Observer::Publisher<CentShiftChange>::Subscribe(
        [cb](const CentShiftChange& cents) { cb(cents.newValue); });
}

Observer::Subscription WaveClip::SubscribeToStretchRatioChange(
    std::function<void(double oldRatio, double newRatio)> cb) const
{
    // Consider the list of subcribers as a mutable member that doesn't change
    // real state
    return const_cast<WaveClip*>(this)->
           Observer::Publisher<StretchRatioChange>::Subscribe(
        [cb](const StretchRatioChange& change) {
        cb(change.oldValue, change.newValue);
    });
}

Observer::Subscription WaveClip::SubscribeToPitchAndSpeedPresetChange(
    std::function<void(PitchAndSpeedPreset)> cb) const
{
    // Consider the list of subcribers as a mutable member that doesn't change
    // real state
    return const_cast<WaveClip*>(this)->
           Observer::Publisher<PitchAndSpeedPresetChange>::Subscribe(
        [cb](const PitchAndSpeedPresetChange& formant) {
        cb(formant.newValue);
    });
}

bool WaveClip::HasEqualPitchAndSpeed(const WaveClip& other) const
{
    return StretchRatioEquals(other.GetStretchRatio())
           && GetCentShift() == other.GetCentShift()
           // Unstretched, every method sounds the same
           && (StretchRatioEquals(1.0) || GetStretchMethod() == other.GetStretchMethod());
}

bool WaveClip::HasPitchOrSpeed() const
{
    return !StretchRatioEquals(1.0) || GetCentShift() != 0;
}

bool WaveClip::GetStretchToMatchProjectTempo() const
{
    return mStretchToMatchProjectTempo;
}

void WaveClip::SetStretchToMatchProjectTempo(bool enabled)
{
    if (mStretchToMatchProjectTempo == enabled) {
        return;
    }
    mStretchToMatchProjectTempo = enabled;
}

void WaveClip::SetProjectTempoForDeserialization(double tempo)
{
    mProjectTempoForDeserialization = tempo;
}

bool WaveClip::StretchRatioEquals(double value) const
{
    return TimeAndPitchInterface::IsPassThroughMode(
        1 + GetStretchRatio() - value);
}

sampleCount WaveClip::GetNumSamples() const
{
    // Assume only the weak invariant
    sampleCount result = 0;
    for (auto& pSequence: mSequences) {
        result = std::max(result, pSequence->GetNumSamples());
    }
    return result;
}

SampleFormats WaveClip::GetSampleFormats() const
{
    // All sequences have the same formats by class invariant
    return mSequences[0]->GetSampleFormats();
}

size_t WaveClip::CountBlocks() const
{
    return std::accumulate(mSequences.begin(), mSequences.end(), size_t {},
                           [](size_t acc, auto& pSequence){
        return acc + pSequence->GetBlockArray().size();
    });
}

//! A hint for sizing of well aligned fetches
size_t WaveClip::GetBestBlockSize(sampleCount t) const
{
    return mSequences[0]->GetBestBlockSize(t);
}

size_t WaveClip::GetMaxBlockSize() const
{
    return std::accumulate(mSequences.begin(), mSequences.end(), size_t {},
                           [](size_t acc, auto& pSequence){
        return std::max(acc, pSequence->GetMaxBlockSize());
    });
}

const SampleBlockFactoryPtr& WaveClip::GetFactory() const
{
    // All sequences have the same factory by class invariant
    return mSequences[0]->GetFactory();
}

std::vector<std::shared_ptr<Sequence> > WaveClip::GetEmptySequenceCopies() const
{
    decltype(mSequences) newSequences;
    newSequences.reserve(mSequences.size());
    for (auto& pSequence : mSequences) {
        newSequences.push_back(std::make_shared<Sequence>(
                                   pSequence->GetFactory(), pSequence->GetSampleFormats()));
    }
    return newSequences;
}

constSamplePtr WaveClip::GetAppendBuffer(size_t ii) const
{
    assert(ii < NChannels());
    return mSequences[ii]->GetAppendBuffer();
}

void WaveClip::MarkChanged() noexcept // NOFAIL-GUARANTEE
{
    Attachments::ForEach(std::mem_fn(&WaveClipListener::MarkChanged));
}

std::pair<float, float> WaveClip::GetMinMax(size_t ii,
                                            double t0, double t1, bool mayThrow) const
{
    assert(ii < NChannels());
    t0 = std::max(t0, GetPlayStartTime());
    t1 = std::min(t1, GetPlayEndTime());
    if (t0 > t1) {
        if (mayThrow) {
            THROW_INCONSISTENCY_EXCEPTION;
        }
        return {
            0.f, // harmless, but unused since Sequence::GetMinMax does not use these values
            0.f // harmless, but unused since Sequence::GetMinMax does not use these values
        };
    }

    if (t0 == t1) {
        return{ 0.f, 0.f };
    }

    auto s0 = TimeToSequenceSamples(t0);
    auto s1 = TimeToSequenceSamples(t1);

    return mSequences[ii]->GetMinMax(s0, s1 - s0, mayThrow);
}

float WaveClip::GetRMS(size_t ii, double t0, double t1, bool mayThrow) const
{
    assert(ii < NChannels());
    if (t0 > t1) {
        if (mayThrow) {
            THROW_INCONSISTENCY_EXCEPTION;
        }
        return 0.f;
    }

    if (t0 == t1) {
        return 0.f;
    }

    auto s0 = TimeToSequenceSamples(t0);
    auto s1 = TimeToSequenceSamples(t1);

    return mSequences[ii]->GetRMS(s0, s1 - s0, mayThrow);
}

void WaveClip::ConvertToSampleFormat(sampleFormat format,
                                     const std::function<void(size_t)>& progressReport)
{
    // This mutator does not require the strong invariant.  It leaves sample
    // counts unchanged in each sequence.

    Transaction transaction{ *this };

    auto bChanged = mSequences[0]->ConvertToSampleFormat(format, progressReport);
    for (size_t ii = 1, width = NChannels(); ii < width; ++ii) {
        bool alsoChanged
            =mSequences[ii]->ConvertToSampleFormat(format, progressReport);
        // Class invariant implies:
        assert(bChanged == alsoChanged);
    }
    if (bChanged) {
        MarkChanged();
    }

    transaction.Commit();
}

/*! @excsafety{No-fail} */
void WaveClip::UpdateEnvelopeTrackLen()
{
    // The envelope time points account for stretching.
    const auto len = GetNumSamples().as_double() * GetStretchRatio() / mRate;
    if (len != mEnvelope->GetTrackLen()) {
        mEnvelope->SetTrackLen(len, 1.0 / GetRate());
    }
}

/*! @excsafety{Strong} */
std::shared_ptr<SampleBlock>
WaveClip::AppendToChannel(size_t iChannel,
                          constSamplePtr buffer, sampleFormat format, size_t len)
{
    assert(iChannel < NChannels());
    return mSequences[iChannel]->AppendNewBlock(buffer, format, len);
}

/*! @excsafety{Strong} */
std::shared_ptr<SampleBlock>
WaveClip::AppendLegacyNewBlock(constSamplePtr buffer, sampleFormat format, size_t len)
{
    // This is a special use function for legacy files only and this assertion
    // does not need to be relaxed.  The clip is in a still unzipped track.
    assert(NChannels() == 1);
    return AppendToChannel(0, buffer, format, len);
}

/*! @excsafety{Strong} */
void WaveClip::AppendLegacySharedBlock(
    const std::shared_ptr<SampleBlock>& pBlock)
{
    // This is a special use function for legacy files only and this assertion
    // does not need to be relaxed.  The clip is in a still unzipped track.
    assert(NChannels() == 1);
    mSequences[0]->AppendSharedBlock(pBlock);
}

bool WaveClip::Append(size_t iChannel, const size_t nChannels,
                      constSamplePtr buffers[], sampleFormat format,
                      size_t len, unsigned int stride, sampleFormat effectiveFormat)
{
    assert(iChannel < NChannels());
    assert(iChannel + nChannels <= NChannels());

    // No requirement or promise of the strong invariant, and therefore no
    // need for Transaction

    //wxLogDebug(wxT("Append: len=%lli"), (long long) len);

    bool appended = false;
    for (size_t ii = 0; ii < nChannels; ++ii) {
        appended = mSequences[iChannel + ii]->Append(
            buffers[ii], format, len, stride, effectiveFormat)
                   || appended;
    }

    // use No-fail-guarantee
    UpdateEnvelopeTrackLen();
    MarkChanged();

    return appended;
}

bool WaveClip::Append(constSamplePtr buffers[], sampleFormat format,
                      size_t len, unsigned int stride, sampleFormat effectiveFormat)
{
    StrongInvariantScope scope{ *this };

    Transaction transaction{ *this };

    //wxLogDebug(wxT("Append: len=%lli"), (long long) len);

    size_t ii = 0;
    bool appended = false;
    for (auto& pSequence : mSequences) {
        appended
            =pSequence->Append(buffers[ii++], format, len, stride, effectiveFormat)
              || appended;
    }

    transaction.Commit();
    // use No-fail-guarantee
    UpdateEnvelopeTrackLen();
    MarkChanged();

    return appended;
}

void WaveClip::Flush()
{
    // Does not require or guarantee the strong invariant

    //wxLogDebug(wxT("WaveClip::Flush"));
    //wxLogDebug(wxT("   mAppendBufferLen=%lli"), (long long) mAppendBufferLen);
    //wxLogDebug(wxT("   previous sample count %lli"), (long long) mSequence->GetNumSamples());

    if (GreatestAppendBufferLen() > 0) {
        Transaction transaction{ *this };

        for (auto& pSequence : mSequences) {
            pSequence->Flush();
        }

        transaction.Commit();

        // No-fail operations
        UpdateEnvelopeTrackLen();
        MarkChanged();
    }

    //wxLogDebug(wxT("now sample count %lli"), (long long) mSequence->GetNumSamples());
}

void WaveClip::RepairChannels()
{
    if (NChannels() < 2) {
        return;
    }
    // Be sure of consistency of sample counts
    // We may be here because the drive can't hold another megabyte, but
    // note that InsertSilence makes silent blocks that don't occupy
    // space in the database table of blocks.
    // (However autosave may want to rewrite the document blob, so this solution
    // may yet not be perfect.)
    Transaction transaction{ *this };
    const auto maxSamples = GetNumSamples();
    for (const auto& pSequence: mSequences) {
        const auto numSamples = pSequence->GetNumSamples();
        if (pSequence->GetNumSamples() != maxSamples) {
            pSequence->InsertSilence(numSamples, maxSamples - numSamples);
        }
    }
    transaction.Commit();
}

static constexpr auto Offset_attr = "offset";
static constexpr auto TrimLeft_attr = "trimLeft";
static constexpr auto TrimRight_attr = "trimRight";
static constexpr auto CentShiftAttr = "centShift";
static constexpr auto PitchAndSpeedPreset_attr = "pitchAndSpeedPreset";
static constexpr auto StretchMethod_attr = "stretchMethod";
static constexpr auto RawAudioTempo_attr = "rawAudioTempo";
static constexpr auto ClipStretchRatio_attr = "clipStretchRatio";
static constexpr auto ClipStretchToMatchTempo_attr = "clipStretchToMatchTempo";
static constexpr auto ClipTempo_attr = "clipTempo";
static constexpr auto Name_attr = "name";
static constexpr auto GroupId_attr = "groupId";
static constexpr auto ColorIndex_attr = "colorindex";
static constexpr auto Selected_attr = "isSelected";

bool WaveClip::HandleXMLTag(const std::string_view& tag, const AttributesList& attrs)
{
    if (tag == WaveClip_tag) {
        // Attachments are built lazily, so we need to ensure they are all constructed before handling XML attributes.
        ClipAttachments::BuildAll();

        // Tempi of clips saved before the stretch ratio became absolute; see
        // the end of this function.
        std::optional<double> legacyRawAudioTempo;
        std::optional<double> legacyClipTempo;
        double dblValue;
        long longValue;
        bool boolValue;
        // Clips saved before there was a choice were all stretched by StaffPad
        mStretchMethod = StretchMethod::StaffPad;
        for (auto pair : attrs) {
            auto attr = pair.first;
            auto value = pair.second;

            if (attr == Offset_attr) {
                if (!value.TryGet(dblValue)) {
                    return false;
                }
                SetSequenceStartTime(dblValue);
            } else if (attr == TrimLeft_attr) {
                if (!value.TryGet(dblValue)) {
                    return false;
                }
                SetTrimLeft(dblValue);
            } else if (attr == TrimRight_attr) {
                if (!value.TryGet(dblValue)) {
                    return false;
                }
                SetTrimRight(dblValue);
            } else if (attr == CentShiftAttr) {
                if (!value.TryGet(dblValue)) {
                    return false;
                }
                mCentShift = dblValue;
            } else if (attr == PitchAndSpeedPreset_attr) {
                if (!value.TryGet(longValue)) {
                    return false;
                }
                mPitchAndSpeedPreset = static_cast<PitchAndSpeedPreset>(longValue);
            } else if (attr == StretchMethod_attr) {
                if (!value.TryGet(longValue)) {
                    return false;
                }
                // A method from a newer version falls back to StaffPad
                mStretchMethod = IsValidStretchMethod(longValue)
                                 ? static_cast<StretchMethod>(longValue)
                                 : StretchMethod::StaffPad;
            } else if (attr == RawAudioTempo_attr) {
                if (!value.TryGet(dblValue)) {
                    return false;
                }
                if (dblValue != 0) {
                    legacyRawAudioTempo = dblValue;
                }
            } else if (attr == ClipStretchRatio_attr) {
                if (!value.TryGet(dblValue)) {
                    return false;
                }
                mClipStretchRatio = dblValue;
            } else if (attr == ClipStretchToMatchTempo_attr) {
                if (!value.TryGet(boolValue)) {
                    return false;
                }
                mStretchToMatchProjectTempo = boolValue;
            } else if (attr == ClipTempo_attr) {
                if (!value.TryGet(dblValue)) {
                    return false;
                }
                legacyClipTempo = dblValue;
            } else if (attr == Name_attr) {
                if (value.IsStringView()) {
                    SetName(value.ToWString());
                }
            } else if (attr == GroupId_attr) {
                if (!value.TryGet(longValue)) {
                    return false;
                }
                mGroupId = longValue;
            } else if (attr == ColorIndex_attr) {
                long colorIndexValue;
                if (value.TryGet(colorIndexValue)) {
                    SetColorIndex(static_cast<int>(colorIndexValue));
                }
            } else if (attr == Selected_attr && value.TryGet(boolValue)) {
                SetSelected(boolValue);
            } else if (Attachments::FindIf(
                           [&](WaveClipListener& listener){
                return listener.HandleXMLAttribute(attr, value);
            }
                           )) {
            } else if (ClipAttachments::FindIf(
                           [&](ClipInterfaceAttachment& attachment){
                return attachment.HandleXMLAttribute(attr, value);
            }
                           )) {
            }
        }
        // In AU3 (until 3.7.9 at least), `clipStretchRatio` used to hold only the stretch the user had applied.
        // Since there wasn't the "Stretch to tempo changes" option yet (everything got stretched on project
        // tempo change), the final stretch only needed `mRawAudioTempo` and `mProjectTempo`.
        // In 4.0.0, `mClipTempo` was introduced as a snapshot of `mProjectTempo` when the user decided to uncheck
        // "Stretch to tempo changes".
        // From 4.0.1, we simplify and factor everything in `mClipStretchRatio`.
        if (legacyRawAudioTempo) {
            const auto& tempo = legacyClipTempo ? legacyClipTempo
                                : (mStretchToMatchProjectTempo ? mProjectTempoForDeserialization : std::nullopt);
            if (tempo && std::isfinite(*tempo) && *tempo > 0.
                && legacyRawAudioTempo && std::isfinite(*legacyRawAudioTempo) && *legacyRawAudioTempo > 0.) {
                mClipStretchRatio *= *legacyRawAudioTempo / *tempo;
            }
        }
        mProjectTempoForDeserialization.reset();
        return true;
    }

    return false;
}

void WaveClip::HandleXMLEndTag(const std::string_view& tag)
{
    // All blocks were deserialized into new sequences; remove the one made
    // by the constructor which remains empty.
    mSequences.erase(mSequences.begin());
    mSequences.shrink_to_fit();
    if (tag == WaveClip_tag) {
        UpdateEnvelopeTrackLen();
    }
    // A proof of this assertion assumes that nothing has happened since
    // construction of this, besides calls to the other deserialization
    // functions
    assert(CheckInvariants());
}

XMLTagHandler* WaveClip::HandleXMLChild(const std::string_view& tag)
{
    auto& pFirst = mSequences[0];
    if (tag == Sequence::Sequence_tag) {
        // Push back a new sequence prototyped from the empty sequence made
        // by the constructor.  See also HandleXMLEndTag above.
        // Assume sequences were serialized in channel iteration order.
        mSequences.push_back(std::make_unique<Sequence>(
                                 pFirst->GetFactory(), pFirst->GetSampleFormats()));
        return mSequences.back().get();
    } else if (tag == "envelope") {
        return mEnvelope.get();
    } else if (tag == WaveClip_tag) {
        wxLogInfo("Legacy cutline found - dropping it");
        // This used to be a cut line. We dropped support as of 4.0. Skip.
        return nullptr;
    } else {
        return nullptr;
    }
}

void WaveClip::WriteXML(size_t ii, XMLWriter& xmlFile) const
// may throw
{
    assert(ii < NChannels());

    if (GetSequenceSamplesCount() <= 0) {
        // Oops, I'm empty? How did that happen? Anyway, I do nothing but causing
        // problems, don't save me.
        return;
    }

    xmlFile.StartTag(WaveClip_tag);
    xmlFile.WriteAttr(Offset_attr, mSequenceOffset, 8);
    xmlFile.WriteAttr(TrimLeft_attr, mTrimLeft, 8);
    xmlFile.WriteAttr(TrimRight_attr, mTrimRight, 8);
    xmlFile.WriteAttr(CentShiftAttr, mCentShift);
    xmlFile.WriteAttr(PitchAndSpeedPreset_attr,
                      static_cast<long>(mPitchAndSpeedPreset));
    xmlFile.WriteAttr(StretchMethod_attr, static_cast<long>(mStretchMethod));
    xmlFile.WriteAttr(ClipStretchRatio_attr, mClipStretchRatio, 8);
    xmlFile.WriteAttr(ClipStretchToMatchTempo_attr, mStretchToMatchProjectTempo);
    xmlFile.WriteAttr(Name_attr, mName);
    xmlFile.WriteAttr(GroupId_attr, static_cast<long>(mGroupId));
    xmlFile.WriteAttr(ColorIndex_attr, mColorIndex);
    xmlFile.WriteAttr(Selected_attr, mSelected);

    Attachments::ForEach([&](const WaveClipListener& listener){
        listener.WriteXMLAttributes(xmlFile);
    });
    ClipAttachments::ForEach([&](const ClipInterfaceAttachment& attachment){
        attachment.WriteXMLAttributes(xmlFile);
    });

    mSequences[ii]->WriteXML(xmlFile);
    mEnvelope->WriteXML(xmlFile);

    xmlFile.EndTag(WaveClip_tag);
}

/*! @excsafety{Strong} */
bool WaveClip::Paste(double t0, const WaveClip& o)
{
    const WaveClip* pOther = &o;
    WaveClipHolder dup;

    // None of the clips created here will survive, they are just temporary
    // placeholders. Whether we set backup to true or false doesn't matter much,
    // but setting it to `false` would increase the ID counter unnecessarily.
    constexpr auto backup = true;

    if (!o.StrongInvariant()) {
        assert(false); // precondition not honored
        // But try to repair it and continue in release
        dup = WaveClip::NewSharedFrom(o, o.GetFactory(), true, backup);
        dup->RepairChannels();
        pOther = dup.get();
    }
    auto& other = *pOther;

    if (NChannels() != other.NChannels()) {
        // post is satisfied
        return false;
    }

    if (GetSequenceSamplesCount() == 0) {
        // Empty clip: we're flexible and adopt the other's pitch and stretch.
        mPitchAndSpeedPreset = other.mPitchAndSpeedPreset;
        mStretchMethod = other.mStretchMethod;
        mCentShift = other.mCentShift;
        mClipStretchRatio = other.mClipStretchRatio;
    } else if (!HasEqualPitchAndSpeed(other)) {
        // post is satisfied
        return false;
    }

    StrongInvariantScope scope{ *this };

    Transaction transaction{ *this };

    const bool clipNeedsResampling = other.mRate != mRate;
    const bool clipNeedsNewFormat
        =other.GetSampleFormats().Stored() != GetSampleFormats().Stored();
    std::shared_ptr<WaveClip> newClip;

    t0 = std::clamp(t0, GetPlayStartTime(), GetPlayEndTime());
    // Delay the finish of the clearing of this clip
    ClearSequenceFinisher finisher;

    //seems like edge cases cannot happen, see WaveTrack::PasteWaveTrack
    double pastePositionShift = 0.0;
    double startPositionShift = 0.0;
    auto& factory = GetFactory();
    if (t0 == GetPlayStartTime()) {
        pastePositionShift = t0;
        startPositionShift = GetTrimLeft() - other.GetTrimLeft();

        finisher = ClearSequence(GetSequenceStartTime(), t0);
        SetTrimLeft(other.GetTrimLeft());

        auto copy = WaveClip::NewSharedFrom(other, factory, true, backup);
        copy->ClearSequence(copy->GetPlayEndTime(), copy->GetSequenceEndTime())
        .Commit();
        newClip = std::move(copy);
    } else if (t0 == GetPlayEndTime()) {
        finisher = ClearSequence(GetPlayEndTime(), GetSequenceEndTime());
        SetTrimRight(other.GetTrimRight());

        auto copy = WaveClip::NewSharedFrom(other, factory, true, backup);
        copy->ClearSequence(copy->GetSequenceStartTime(), copy->GetPlayStartTime())
        .Commit();
        newClip = std::move(copy);
    } else {
        newClip = WaveClip::NewSharedFrom(other, factory, true, backup);
        newClip->ClearSequence(newClip->GetPlayEndTime(), newClip->GetSequenceEndTime())
        .Commit();
        newClip->ClearSequence(newClip->GetSequenceStartTime(), newClip->GetPlayStartTime())
        .Commit();
        newClip->SetTrimLeft(0);
        newClip->SetTrimRight(0);
    }

    if (clipNeedsResampling || clipNeedsNewFormat) {
        auto copy = WaveClip::NewSharedFrom(*newClip.get(), factory, true, backup);

        if (clipNeedsResampling) {
            // The other clip's rate is different from ours, so resample
            copy->Resample(mRate);
        }

        if (clipNeedsNewFormat) {
            // Force sample formats to match.
            copy->ConvertToSampleFormat(GetSampleFormats().Stored());
        }
        newClip = std::move(copy);
    }

    sampleCount s0 = TimeToSequenceSamples(t0 - pastePositionShift);

    // Because newClip was made above as a copy of (a copy of) other
    assert(other.NChannels() == newClip->NChannels());
    // And other has the same width as this, so this loop is safe
    // Assume Strong-guarantee from Sequence::Paste
    for (size_t ii = 0, width = NChannels(); ii < width; ++ii) {
        mSequences[ii]->Paste(s0, newClip->mSequences[ii].get());
    }

    // Assume No-fail-guarantee in the remaining

    finisher.Commit();
    transaction.Commit();
    MarkChanged();

    SetSequenceStartTime(GetSequenceStartTime() + startPositionShift);

    const auto sampleTime = 1.0 / GetRate();
    const auto timeOffsetInEnvelope
        =s0.as_double() * GetStretchRatio() / mRate + GetSequenceStartTime();
    mEnvelope->PasteEnvelope(
        timeOffsetInEnvelope, newClip->mEnvelope.get(), sampleTime);

    return true;
}

/*! @excsafety{Strong} */
void WaveClip::InsertSilence(double t, double len, double* pEnvelopeValue)
{
    StrongInvariantScope scope{ *this };
    Transaction transaction{ *this };
    ClearSequenceFinisher finisher;

    if (t == GetPlayStartTime() && t > GetSequenceStartTime()) {
        finisher = ClearSequence(GetSequenceStartTime(), t);
    } else if (t == GetPlayEndTime() && t < GetSequenceEndTime()) {
        finisher = ClearSequence(t, GetSequenceEndTime());
        SetTrimRight(.0);
    }

    const auto s0 = TimeToSequenceSamples(t);
    const auto slen = TimeToSamples(len);

    // use Strong-guarantee
    for (auto& pSequence : mSequences) {
        pSequence->InsertSilence(s0, slen);
    }

    // use No-fail-guarantee in the rest
    finisher.Commit();
    transaction.Commit();

    const auto sampleTime = 1.0 / GetRate();
    auto& envelope = GetEnvelope();
    if (pEnvelopeValue) {
        // Preserve limit value at the end
        auto oldLen = envelope.GetTrackLen();
        auto newLen = oldLen + len;
        envelope.Cap(sampleTime);

        // Ramp across the silence to the given value
        envelope.SetTrackLen(newLen, sampleTime);
        envelope.InsertOrReplace
            (envelope.GetOffset() + newLen, *pEnvelopeValue);
    } else {
        envelope.InsertSpace(t, len);
    }

    MarkChanged();
}

/*! @excsafety{Strong} */
void WaveClip::AppendSilence(double len, double envelopeValue)
{
    auto t = GetPlayEndTime();
    InsertSilence(t, len, &envelopeValue);
}

/*! @excsafety{Strong} */
void WaveClip::Clear(double t0, double t1)
{
    auto st0 = t0;
    auto st1 = t1;
    auto offset = .0;
    if (st0 <= GetPlayStartTime()) {
        offset = (t0 - GetPlayStartTime()) + GetTrimLeft();
        st0 = GetSequenceStartTime();

        SetTrimLeft(.0);
    }
    if (st1 >= GetPlayEndTime()) {
        st1 = GetSequenceEndTime();
        SetTrimRight(.0);
    }
    Transaction transaction{ *this };
    ClearSequence(st0, st1)
    .Commit();
    transaction.Commit();
    MarkChanged();

    if (offset != .0) {
        ShiftBy(offset);
    }
}

void WaveClip::ClearLeft(double t)
{
    if (t > GetPlayStartTime() && t < GetPlayEndTime()) {
        Transaction transaction{ *this };
        ClearSequence(GetSequenceStartTime(), t)
        .Commit();
        transaction.Commit();
        SetTrimLeft(.0);
        SetSequenceStartTime(t);
        MarkChanged();
    }
}

void WaveClip::ClearRight(double t)
{
    if (t > GetPlayStartTime() && t < GetPlayEndTime()) {
        Transaction transaction{ *this };
        ClearSequence(t, GetSequenceEndTime())
        .Commit();
        transaction.Commit();
        SetTrimRight(.0);
        MarkChanged();
    }
}

auto WaveClip::ClearSequence(double t0, double t1) -> ClearSequenceFinisher
{
    StrongInvariantScope scope{ *this };

    auto clip_t0 = std::max(t0, GetSequenceStartTime());
    auto clip_t1 = std::min(t1, GetSequenceEndTime());

    auto s0 = TimeToSequenceSamples(clip_t0);
    auto s1 = TimeToSequenceSamples(clip_t1);

    if (s0 == s1) {
        return {};
    }

    // use Strong-guarantee
    for (auto& pSequence : mSequences) {
        pSequence->Delete(s0, s1 - s0);
    }

    return { this, t0, t1 };
}

WaveClip::ClearSequenceFinisher::~ClearSequenceFinisher() noexcept
{
    if (!pClip || !committed) {
        return;
    }

    // use No-fail-guarantee in the remaining

    // Collapse envelope
    auto sampleTime = 1.0 / pClip->GetRate();
    pClip->GetEnvelope().CollapseRegion(t0, t1, sampleTime);
}

void WaveClip::CloseLock() noexcept
{
    // Don't need a Transaction for noexcept operations
    for (auto& pSequence : mSequences) {
        pSequence->CloseLock();
    }
}

void WaveClip::SetRate(int rate)
{
    const auto trimLeftSampleNum = TimeToSamples(mTrimLeft);
    const auto trimRightSampleNum = TimeToSamples(mTrimRight);
    auto ratio = static_cast<double>(mRate) / rate;
    mRate = rate;
    mTrimLeft = SamplesToTime(trimLeftSampleNum);
    mTrimRight = SamplesToTime(trimRightSampleNum);
    const auto newLength
        =GetNumSamples().as_double() * GetStretchRatio() / mRate;
    mEnvelope->RescaleTimes(newLength);
    MarkChanged();
    SetSequenceStartTime(GetSequenceStartTime() * ratio);
}

void WaveClip::StretchToProjectTempo(double rawAudioTempo, double projectTempo)
{
    const auto oldStretchRatio = mClipStretchRatio;
    mClipStretchRatio = rawAudioTempo / projectTempo;
    Observer::Publisher<StretchRatioChange>::Publish(
        StretchRatioChange { oldStretchRatio, mClipStretchRatio });
}

bool WaveClip::SetCentShift(int cents)
{
    if (
        cents < TimeAndPitchInterface::MinCents
        || cents > TimeAndPitchInterface::MaxCents) {
        return false;
    }
    mCentShift = cents;
    Observer::Publisher<CentShiftChange>::Publish(CentShiftChange { cents });
    return true;
}

void WaveClip::SetPitchAndSpeedPreset(PitchAndSpeedPreset preset)
{
    mPitchAndSpeedPreset = preset;
    Observer::Publisher<PitchAndSpeedPresetChange>::Publish(
        PitchAndSpeedPresetChange { mPitchAndSpeedPreset });
}

PitchAndSpeedPreset WaveClip::GetPitchAndSpeedPreset() const
{
    return mPitchAndSpeedPreset;
}

StretchMethod WaveClip::GetStretchMethod() const
{
    return mStretchMethod;
}

void WaveClip::SetStretchMethod(StretchMethod method)
{
    if (mStretchMethod == method) {
        return;
    }
    mStretchMethod = method;
    Observer::Publisher<StretchMethodChange>::Publish(StretchMethodChange { method });
}

Observer::Subscription WaveClip::SubscribeToStretchMethodChange(
    std::function<void(StretchMethod)> cb) const
{
    // Consider the list of subcribers as a mutable member that doesn't change
    // real state
    return const_cast<WaveClip*>(this)->
           Observer::Publisher<StretchMethodChange>::Subscribe(
        [cb](const StretchMethodChange& change) { cb(change.newValue); });
}

StretchMethod WaveClip::GetDefaultStretchMethod()
{
    return s_defaultStretchMethod.load();
}

void WaveClip::SetDefaultStretchMethod(StretchMethod method)
{
    s_defaultStretchMethod.store(method);
}

/*! @excsafety{Strong} */
void WaveClip::Resample(int rate, const std::function<void(size_t)>& progressReport)
{
    // This mutator does not require the strong invariant.

    if (rate == mRate) {
        return; // Nothing to do
    }
    // This function does its own RAII without a Transaction

    double factor = (double)rate / (double)mRate;
    //Resample is always configured to have single channel.
    //Create Resample instance per each channel in the clip
    std::vector<::Resample> resample;
    for (unsigned n = 0; n < mSequences.size(); ++n) {
        resample.emplace_back(true, factor, factor);// constant rate resampling
    }
    const size_t bufsize = 65536;
    Floats inBuffer{ bufsize };
    Floats outBuffer{ bufsize };
    sampleCount pos = 0;
    bool error = false;
    int outGenerated = 0;
    const auto numSamples = GetNumSamples();

    // These sequences are appended to below
    auto newSequences = GetEmptySequenceCopies();

    /**
     * We want to keep going as long as we have something to feed the resampler
     * with OR as long as the resampler spews out samples (which could continue
     * for a few iterations after we stop feeding it)
     */
    while (pos < numSamples || outGenerated > 0) {
        const auto inLen = limitSampleBufferSize(bufsize, numSamples - pos);

        bool isLast = ((pos + inLen) == numSamples);

        auto ppNewSequence = newSequences.begin();
        std::optional<std::pair<size_t, size_t> > results{};
        size_t nSequence = 0;
        for (auto& pSequence : mSequences) {
            auto& pNewSequence = *ppNewSequence++;
            if (
                inLen > 0
                && !pSequence->Get(
                    (samplePtr)inBuffer.get(), floatSample, pos, inLen, true)) {
                error = true;
                break;
            }

            // Expect the same results for all channels, or else fail
            auto newResults = resample[nSequence].Process(factor, inBuffer.get(), inLen,
                                                          isLast, outBuffer.get(), bufsize);
            if (!results) {
                results.emplace(newResults);
            } else if (*results != newResults) {
                error = true;
                break;
            }

            outGenerated = results->second;
            if (outGenerated < 0) {
                error = true;
                break;
            }

            pNewSequence->Append((samplePtr)outBuffer.get(), floatSample,
                                 outGenerated, 1,
                                 widestSampleFormat /* computed samples need dither */
                                 );
            ++nSequence;
        }
        if (results) {
            pos += results->first;
            if (progressReport) {
                progressReport(results->first);
            }
        }
    }

    if (error) {
        throw SimpleMessageBoxException{
                  ExceptionType::Internal,
                  TranslatableString("wave-track", "Resampling failed."),
                  TranslatableString("wave-track", "Warning"),
                  "Error:_Resampling"
        };
    } else {
        // Use No-fail-guarantee in these steps
        mSequences = move(newSequences);
        mRate = rate;
        Flush();
        Attachments::ForEach(std::mem_fn(&WaveClipListener::Invalidate));
        MarkChanged();
    }
}

void WaveClip::SetName(const wxString& name)
{
    mName = name;
}

const wxString& WaveClip::GetName() const
{
    return mName;
}

int64_t WaveClip::GetGroupId() const
{
    return mGroupId;
}

void WaveClip::SetGroupId(int64_t id)
{
    mGroupId = id;
}

void WaveClip::SetColorIndex(int colorIndex)
{
    mColorIndex = colorIndex;
}

int WaveClip::GetColorIndex() const
{
    return mColorIndex;
}

void WaveClip::SetSelected(bool selected)
{
    mSelected = selected;
}

bool WaveClip::GetSelected() const
{
    return mSelected;
}

sampleCount WaveClip::TimeToSamples(double time) const
{
    return sampleCount(floor(time * mRate / GetStretchRatio() + 0.5));
}

double WaveClip::SamplesToTime(sampleCount s) const noexcept
{
    return s.as_double() * GetStretchRatio() / mRate;
}

double WaveClip::SnapToTrackSample(double t) const noexcept
{
    return std::round(t * mRate) / mRate;
}

void WaveClip::SetSilence(sampleCount offset, sampleCount length)
{
    StrongInvariantScope scope{ *this };
    const auto start = TimeToSamples(mTrimLeft) + offset;
    Transaction transaction{ *this };
    for (auto& pSequence : mSequences) {
        pSequence->SetSilence(start, length);
    }
    transaction.Commit();
    MarkChanged();
}

sampleCount WaveClip::GetSequenceSamplesCount() const
{
    return GetNumSamples() * NChannels();
}

double WaveClip::GetPlayStartTime() const noexcept
{
    return SnapToTrackSample(mSequenceOffset + mTrimLeft);
}

void WaveClip::SetPlayStartTime(double time)
{
    SetSequenceStartTime(time - mTrimLeft);
}

double WaveClip::GetPlayEndTime() const
{
    const auto numSamples = GetNumSamples();
    double maxLen = mSequenceOffset
                    + ((numSamples + GreatestAppendBufferLen()).as_double())
                    * GetStretchRatio() / mRate
                    - mTrimRight;
    // JS: calculated value is not the length;
    // it is a maximum value and can be negative; no clipping to 0
    return SnapToTrackSample(maxLen);
}

double WaveClip::GetCommittedEndTime() const
{
    const auto numSamples = GetNumSamples();
    double maxLen = mSequenceOffset - mTrimRight
                    + numSamples.as_double() * GetStretchRatio() / mRate;
    // JS: calculated value is not the length;
    // it is a maximum value and can be negative; no clipping to 0
    return SnapToTrackSample(maxLen);
}

double WaveClip::GetPlayDuration() const
{
    return GetPlayEndTime() - GetPlayStartTime();
}

bool WaveClip::IsEmpty() const
{
    return std::floor(GetPlayDuration() * mRate + 0.5) < 2.0;
}

sampleCount WaveClip::GetPlayStartSample() const
{
    return sampleCount { GetPlayStartTime() * mRate + 0.5 };
}

sampleCount WaveClip::GetPlayEndSample() const
{
    return sampleCount { GetPlayEndTime() * mRate + 0.5 };
}

sampleCount WaveClip::GetVisibleSampleCount() const
{
    return GetNumSamples()
           - TimeToSamples(mTrimRight) - TimeToSamples(mTrimLeft);
}

bool WaveClip::SetTrimLeft(double trim)
{
    const auto newTrim = std::max(.0, trim);
    if (mTrimLeft == newTrim) {
        return false;
    }

    mTrimLeft = newTrim;
    return true;
}

double WaveClip::GetTrimLeft() const noexcept
{
    return mTrimLeft;
}

bool WaveClip::SetTrimRight(double trim)
{
    const auto newTrim = std::max(.0, trim);
    if (mTrimRight == newTrim) {
        return false;
    }

    mTrimRight = newTrim;
    return true;
}

double WaveClip::GetTrimRight() const noexcept
{
    return mTrimRight;
}

bool WaveClip::TrimLeft(double deltaTime)
{
    return SetTrimLeft(mTrimLeft + deltaTime);
}

bool WaveClip::TrimRight(double deltaTime)
{
    return SetTrimRight(mTrimRight + deltaTime);
}

void WaveClip::TrimLeftTo(double to)
{
    mTrimLeft
        =std::clamp(to, SnapToTrackSample(mSequenceOffset), GetPlayEndTime())
          - mSequenceOffset;
}

void WaveClip::TrimRightTo(double to)
{
    const auto endTime = SnapToTrackSample(GetSequenceEndTime());
    mTrimRight = endTime - std::clamp(to, GetPlayStartTime(), endTime);
}

double WaveClip::GetSequenceStartTime() const noexcept
{
    // JS: mSequenceOffset is the minimum value and it is returned; no clipping to 0
    // Do we need to `SnapToTrackSample` before returning?
    return mSequenceOffset;
}

void WaveClip::SetSequenceStartTime(double startTime)
{
    mSequenceOffset = startTime;
    mEnvelope->SetOffset(startTime);
}

double WaveClip::GetSequenceEndTime() const
{
    const auto numSamples = GetNumSamples();
    double maxLen = GetSequenceStartTime()
                    + numSamples.as_double() * GetStretchRatio() / mRate;
    return maxLen;
}

sampleCount WaveClip::GetSequenceStartSample() const
{
    return TimeToSamples(mSequenceOffset);
}

void WaveClip::ShiftBy(double delta) noexcept
{
    SetSequenceStartTime(GetSequenceStartTime() + delta);
    MarkChanged();
}

bool WaveClip::SplitsPlayRegion(double t) const
{
    return GetPlayStartTime() < t && t < GetPlayEndTime();
}

bool WaveClip::WithinPlayRegion(double t) const
{
    return GetPlayStartTime() <= t && t < GetPlayEndTime();
}

bool WaveClip::EntirelyWithinPlayRegion(double t0, double t1) const
{
    assert(t0 <= t1);
    // t1 is the open end of the interval, hence it's ok if it's equal to the
    // open end of the play region.
    return !BeforePlayRegion(t0) && t1 <= GetPlayEndTime();
}

bool WaveClip::PartlyWithinPlayRegion(double t0, double t1) const
{
    assert(t0 <= t1);
    return WithinPlayRegion(t0) != WithinPlayRegion(t1);
}

bool WaveClip::IntersectsPlayRegion(double t0, double t1) const
{
    assert(t0 <= t1);
    // t1 is the open end of the interval, so it must be excluded from the closed
    // begin of the play region.
    return !muse::RealIsEqualOrMore(t0, GetPlayEndTime()) && !muse::RealIsEqualOrMore(GetPlayStartTime(), t1);
}

bool WaveClip::TouchesPlayRegion(double t0, double t1) const
{
    assert(t0 <= t1);
    return !(GetPlayEndTime() < t0 || GetPlayStartTime() > t1);
}

bool WaveClip::CoversEntirePlayRegion(double t0, double t1) const
{
    assert(t0 <= t1);
    return t0 <= GetPlayStartTime() && GetPlayEndTime() <= t1;
}

bool WaveClip::BeforePlayRegion(double t) const
{
    return t < GetPlayStartTime();
}

bool WaveClip::AtOrBeforePlayRegion(double t) const
{
    return t <= GetPlayStartTime();
}

bool WaveClip::AfterPlayRegion(double t) const
{
    return GetPlayEndTime() <= t;
}

sampleCount WaveClip::CountSamples(double t0, double t1) const
{
    if (t0 < t1) {
        t0 = std::max(t0, GetPlayStartTime());
        t1 = std::min(t1, GetPlayEndTime());
        const auto s0 = TimeToSamples(t0 - GetPlayStartTime());
        const auto s1 = TimeToSamples(t1 - GetPlayStartTime());
        return s1 - s0;
    }
    return { 0 };
}

sampleCount WaveClip::TimeToSequenceSamples(double t) const
{
    if (t < GetSequenceStartTime()) {
        return 0;
    } else if (t > GetSequenceEndTime()) {
        return GetNumSamples();
    }
    return TimeToSamples(t - GetSequenceStartTime());
}

bool WaveClip::CheckInvariants() const
{
    auto iter = mSequences.begin(),
         end = mSequences.end();
    // There must be at least one pointer
    if (iter != end) {
        // All pointers must be non-null
        auto& pFirst = *iter++;
        if (pFirst) {
            // All sequences must have the same sample formats, and sample block
            // factory
            return
                std::all_of(iter, end, [&](decltype(pFirst) pSequence) {
                return pSequence
                       && pSequence->GetSampleFormats() == pFirst->GetSampleFormats()
                       && pSequence->GetFactory() == pFirst->GetFactory();
            });
        }
    }
    return false;
}

bool WaveClip::StrongInvariant() const
{
    if (!CheckInvariants()) {
        return false;
    }
    const auto width = NChannels();
    auto iter = mSequences.begin(),
         end = mSequences.end();
    assert(iter != end); // because CheckInvariants is true
    auto& pFirst = *iter++;
    assert(pFirst); // likewise
    // All sequences must have the same lengths
    return all_of(iter, end, [&](decltype(pFirst) pSequence) {
        assert(pSequence); // likewise
        return pSequence->GetNumSamples() == pFirst->GetNumSamples();
    });
}

void WaveClip::AssertOrRepairStrongInvariant()
{
    if (!StrongInvariant()) {
        assert(false);
        RepairChannels();
        assert(StrongInvariant());
    }
}

WaveClip::StrongInvariantScope::StrongInvariantScope(WaveClip& clip)
    : mClip{clip}
{
    mClip.AssertOrRepairStrongInvariant();
}

WaveClip::StrongInvariantScope::~StrongInvariantScope()
{
    assert(mClip.StrongInvariant());
}

WaveClip::Transaction::Transaction(WaveClip& clip)
    : clip{clip}
    , mTrimLeft{clip.mTrimLeft}
    , mTrimRight{clip.mTrimRight}
{
    sequences.reserve(clip.mSequences.size());
    auto& factory = clip.GetFactory();
    for (auto& pSequence : clip.mSequences) {
        sequences.push_back(
            //! Does not copy un-flushed append buffer data
            std::make_unique<Sequence>(*pSequence, factory));
    }
}

WaveClip::Transaction::~Transaction()
{
    if (!committed) {
        clip.mSequences.swap(sequences);
        clip.mTrimLeft = mTrimLeft;
        clip.mTrimRight = mTrimRight;
    }
}

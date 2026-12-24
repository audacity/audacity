/*
 * Audacity: A Digital Audio Editor
 */
#include <gmock/gmock.h>
#include <gtest/gtest.h>

#include <memory>

#include "framework/global/settings.h"

#include "audio/internal/audioengineswitcher.h"
#include "audio/tests/mocks/audiodrivercontrollermock.h"
#include "mocks/audioenginemock.h"

using ::testing::NiceMock;
using ::testing::Return;

namespace {
const muse::Settings::Key TEST_BACKEND_KEY("audio", "audio/backend");
const std::string TEST_DEFAULT = "default";
const std::string TEST_OTHER = "other";
const std::string TEST_DEFAULT_TITLE = "Default";
constexpr float TEST_PLAYBACK_VOLUME = 0.25f;
constexpr float TEST_INPUT_VOLUME = 0.75f;
constexpr int64_t TEST_MONITORED_TRACK = 7;
}

namespace au::audio {
class AudioEngineSwitcherTests : public ::testing::Test
{
protected:
    struct Backend {
        std::shared_ptr<NiceMock<AudioEngineMock> > engine = std::make_shared<NiceMock<AudioEngineMock> >();
        std::shared_ptr<NiceMock<AudioDriverControllerMock> > driver = std::make_shared<NiceMock<AudioDriverControllerMock> >();
        //! What suspending the backend's stream returns
        AudioStreamRestorer restorer = [this] { ++restorations; return true; };
        int suspensions = 0;
        int restorations = 0;
        int activations = 0;

        AudioBackend backend(const std::string& id, const std::string& title = {})
        {
            return { id, engine, driver, [this] { ++suspensions; return restorer; }, title, [this] { ++activations; } };
        }
    };

    void SetUp() override
    {
        m_savedChoice = muse::settings()->value(TEST_BACKEND_KEY);
        muse::settings()->setSharedValue(TEST_BACKEND_KEY, muse::Val());
    }

    void TearDown() override
    {
        muse::settings()->setSharedValue(TEST_BACKEND_KEY, m_savedChoice);
    }

    std::unique_ptr<AudioEngineSwitcher> makeSwitcher()
    {
        auto switcher = std::make_unique<AudioEngineSwitcher>();
        switcher->registerBackend(m_other.backend(TEST_OTHER));
        switcher->registerBackend(m_default.backend(TEST_DEFAULT, TEST_DEFAULT_TITLE));
        switcher->onAllInited();
        return switcher;
    }

    Backend m_default;
    Backend m_other;
    muse::Val m_savedChoice;
};

TEST_F(AudioEngineSwitcherTests, TheLastRegisteredBackendIsActiveUnlessAnotherWasChosen)
{
    EXPECT_EQ(makeSwitcher()->activeBackend(), TEST_DEFAULT);

    makeSwitcher()->setActiveBackend(TEST_OTHER);
    EXPECT_EQ(makeSwitcher()->activeBackend(), TEST_OTHER);
}

TEST_F(AudioEngineSwitcherTests, SwitchingCarriesTheStreamAndVolumesOver)
{
    //! [GIVEN] the default backend streams
    const auto switcher = makeSwitcher();
    ON_CALL(*m_default.engine, currentStream()).WillByDefault(Return(AudioStreamDescriptor {}));
    ON_CALL(*m_default.engine, getPlaybackVolume()).WillByDefault(Return(TEST_PLAYBACK_VOLUME));
    ON_CALL(*m_default.engine, getInputVolume()).WillByDefault(Return(TEST_INPUT_VOLUME));
    auto notified = false;
    switcher->activeBackendChanged().onNotify(nullptr, [&notified] { notified = true; });

    //! [THEN] the other gets the volumes ...
    EXPECT_CALL(*m_other.engine, setPlaybackVolume(TEST_PLAYBACK_VOLUME));
    EXPECT_CALL(*m_other.engine, setInputVolume(TEST_INPUT_VOLUME));

    //! [WHEN] switching to the other
    const auto result = switcher->setActiveBackend(TEST_OTHER);

    //! ... and the stream, suspended on the default one, is restored
    EXPECT_EQ(result.status, ApplyStatus::Applied);
    EXPECT_EQ(m_default.suspensions, 1);
    EXPECT_EQ(m_default.restorations, 1);
    EXPECT_EQ(switcher->activeBackend(), TEST_OTHER);
    EXPECT_TRUE(notified);

    //! ... and the engine is the other's
    EXPECT_CALL(*m_other.engine, isBusy()).WillOnce(Return(true));
    EXPECT_TRUE(switcher->isBusy());
}

TEST_F(AudioEngineSwitcherTests, ABackendIsToldItIsActiveBeforeTheStreamIsRestored)
{
    const auto switcher = makeSwitcher();
    ON_CALL(*m_default.engine, currentStream()).WillByDefault(Return(AudioStreamDescriptor {}));
    auto activationsWhenRestored = 0;
    m_default.restorer = [this, &activationsWhenRestored] { activationsWhenRestored = m_other.activations; return true; };

    switcher->setActiveBackend(TEST_OTHER);

    EXPECT_EQ(m_other.activations, 1);
    EXPECT_EQ(activationsWhenRestored, 1);
}

TEST_F(AudioEngineSwitcherTests, ABackendWhoseStreamCantBeSuspendedStaysActive)
{
    const auto switcher = makeSwitcher();
    ON_CALL(*m_default.engine, currentStream()).WillByDefault(Return(AudioStreamDescriptor {}));
    m_default.restorer = nullptr;

    const auto result = switcher->setActiveBackend(TEST_OTHER);

    EXPECT_EQ(result.status, ApplyStatus::OwnerUnavailable);
    EXPECT_EQ(switcher->activeBackend(), TEST_DEFAULT);
    // Nor will be the other at the next start
    EXPECT_EQ(makeSwitcher()->activeBackend(), TEST_DEFAULT);
}

TEST_F(AudioEngineSwitcherTests, UnknownBackendsAreRefused)
{
    const auto switcher = makeSwitcher();
    EXPECT_EQ(switcher->setActiveBackend("unknown").status, ApplyStatus::InvalidConfiguration);
    EXPECT_EQ(switcher->activeBackend(), TEST_DEFAULT);
}

TEST_F(AudioEngineSwitcherTests, BackendsAreTitledAsRegisteredOrByTheirIds)
{
    const auto switcher = makeSwitcher();
    EXPECT_EQ(switcher->backendTitle(TEST_DEFAULT), TEST_DEFAULT_TITLE);
    EXPECT_EQ(switcher->backendTitle(TEST_OTHER), TEST_OTHER);
}

TEST_F(AudioEngineSwitcherTests, TheMonitoredTrackIsGivenToTheEngineSwitchedTo)
{
    //! [GIVEN] a track is monitored with the default backend
    const auto switcher = makeSwitcher();
    EXPECT_CALL(*m_default.engine, setMonitoredTrack(std::optional<int64_t> { TEST_MONITORED_TRACK }));
    switcher->setMonitoredTrack(TEST_MONITORED_TRACK);

    //! [THEN] the other gets it
    EXPECT_CALL(*m_other.engine, setMonitoredTrack(std::optional<int64_t> { TEST_MONITORED_TRACK }));

    //! [WHEN] switching to the other
    switcher->setActiveBackend(TEST_OTHER);
}
}

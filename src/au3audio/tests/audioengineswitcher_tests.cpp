/*
 * Audacity: A Digital Audio Editor
 */
#include <gmock/gmock.h>
#include <gtest/gtest.h>

#include <functional>
#include <memory>

#include "framework/global/settings.h"

#include "context/tests/mocks/globalcontextmock.h"
#include "global/tests/mocks/applicationmock.h"
#include "project/tests/mocks/audacityprojectmock.h"

#include "audio/iaudiostreamsuspender.h"
#include "audio/internal/audioconfiguration.h"
#include "audio/internal/audioengineswitcher.h"
#include "audio/internal/platform/stub/stubsystemaudiodeviceslistener.h"
#include "audio/tests/mocks/audiodevicesmock.h"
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
constexpr double TEST_SAMPLE_RATE = 44100.0;
constexpr int TEST_CONTEXT_ID = 101;
const std::string MODULE = "utests";
}

namespace au::audio {
class AudioEngineSwitcherTests : public ::testing::Test
{
protected:
    class TestSuspender final : public IAudioStreamSuspender
    {
    public:
        std::function<AudioStreamRestorer()> suspend;

        AudioStreamRestorer suspendForAudioConfiguration(AudioStreamKind) override { return suspend(); }
    };

    struct Backend {
        std::shared_ptr<NiceMock<AudioEngineMock> > engine = std::make_shared<NiceMock<AudioEngineMock> >();
        AudioStreamRestorer restorer = [this] { ++restorations; return true; };
        int suspensions = 0;
        int restorations = 0;
        int creations = 0;
        bool creationFails = false;
        //! Called on creation, before the instance is returned
        std::function<void()> onCreation;

        AudioBackend backend(const std::string& id, const std::string& title = {})
        {
            return { id, title, [this] {
                    ++creations;
                    if (onCreation) {
                        onCreation();
                    }
                    if (creationFails) {
                        return AudioBackendInstance {};
                    }
                    return AudioBackendInstance { engine, std::make_unique<NiceMock<AudioDevicesMock> >() };
                } };
        }
    };

    void SetUp() override
    {
        m_savedChoice = muse::settings()->value(TEST_BACKEND_KEY);
        muse::settings()->setSharedValue(TEST_BACKEND_KEY, muse::Val());

        ON_CALL(*m_ownerProject, au3ProjectPtr()).WillByDefault(Return(reinterpret_cast<uintptr_t>(&m_ownerProjectStorage)));
        ON_CALL(*m_ownerGlobalContext, currentProject()).WillByDefault(Return(m_ownerProject));
        m_suspender->suspend = [this] {
            Backend& active = m_activeBackend == TEST_OTHER ? m_other : m_default;
            ++active.suspensions;
            return active.restorer;
        };
        muse::modularity::ioc(m_ownerContext)->registerExport<context::IGlobalContext>(MODULE, m_ownerGlobalContext);
        muse::modularity::ioc(m_ownerContext)->registerExport<IAudioStreamSuspender>(MODULE, m_suspender);

        ON_CALL(*m_application, contexts()).WillByDefault(Return(std::vector<muse::modularity::ContextPtr> { m_ownerContext }));
        m_savedApplication = muse::modularity::globalIoc()->resolve<muse::IApplication>(MODULE);
        muse::modularity::globalIoc()->unregister<muse::IApplication>(MODULE);
        muse::modularity::globalIoc()->registerExport<muse::IApplication>(MODULE, m_application);
        muse::modularity::globalIoc()->registerExport<ISystemAudioDevicesListener>(MODULE,
                                                                                    std::make_shared<StubSystemAudioDevicesListener>());
    }

    void TearDown() override
    {
        muse::modularity::globalIoc()->unregister<IAudioEngine>(MODULE);
        muse::modularity::globalIoc()->unregister<ISystemAudioDevicesListener>(MODULE);
        muse::modularity::globalIoc()->unregister<muse::IApplication>(MODULE);
        if (m_savedApplication) {
            muse::modularity::globalIoc()->registerExport<muse::IApplication>(MODULE, m_savedApplication);
        }
        muse::modularity::removeIoC(m_ownerContext);
        muse::settings()->setSharedValue(TEST_BACKEND_KEY, m_savedChoice);
    }

    std::shared_ptr<AudioEngineSwitcher> makeSwitcher()
    {
        auto switcher = std::make_shared<AudioEngineSwitcher>(std::make_shared<AudioConfiguration>());
        muse::modularity::globalIoc()->unregister<IAudioEngine>(MODULE);
        muse::modularity::globalIoc()->registerExport<IAudioEngine>(MODULE, switcher);
        switcher->registerBackend(m_other.backend(TEST_OTHER));
        switcher->registerBackend(m_default.backend(TEST_DEFAULT, TEST_DEFAULT_TITLE));
        switcher->onAllInited();
        m_activeBackend = switcher->activeBackend();
        return switcher;
    }

    AudioStreamDescriptor ownedStream()
    {
        return { AudioStreamKind::Playback, reinterpret_cast<AudacityProject*>(&m_ownerProjectStorage), TEST_SAMPLE_RATE };
    }

    Backend m_default;
    Backend m_other;
    std::string m_activeBackend;
    muse::Val m_savedChoice;

    const muse::modularity::ContextPtr m_ownerContext = std::make_shared<muse::modularity::Context>(TEST_CONTEXT_ID);
    const std::shared_ptr<NiceMock<context::GlobalContextMock> > m_ownerGlobalContext
        = std::make_shared<NiceMock<context::GlobalContextMock> >();
    const std::shared_ptr<NiceMock<project::AudacityProjectMock> > m_ownerProject
        = std::make_shared<NiceMock<project::AudacityProjectMock> >();
    const std::shared_ptr<TestSuspender> m_suspender = std::make_shared<TestSuspender>();
    const std::shared_ptr<NiceMock<muse::ApplicationMock> > m_application = std::make_shared<NiceMock<muse::ApplicationMock> >();
    std::shared_ptr<muse::IApplication> m_savedApplication;
    int m_ownerProjectStorage = 0;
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
    ON_CALL(*m_default.engine, currentStream()).WillByDefault(Return(ownedStream()));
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

TEST_F(AudioEngineSwitcherTests, OnlyTheActiveBackendIsCreated)
{
    makeSwitcher();
    EXPECT_EQ(m_default.creations, 1);
    EXPECT_EQ(m_other.creations, 0);
}

TEST_F(AudioEngineSwitcherTests, TheActiveBackendIsTornDownBeforeTheNextIsCreatedAndTheStreamRestored)
{
    //! [GIVEN] the default backend streams
    const auto switcher = makeSwitcher();
    ON_CALL(*m_default.engine, currentStream()).WillByDefault(Return(ownedStream()));
    constexpr long onlyTheTestsReference = 1;
    long defaultEngineReferencesAtCreation = 0;
    m_other.onCreation = [this, &defaultEngineReferencesAtCreation] { defaultEngineReferencesAtCreation = m_default.engine.use_count(); };
    auto creationsWhenRestored = 0;
    m_default.restorer = [this, &creationsWhenRestored] { creationsWhenRestored = m_other.creations; return true; };

    //! [WHEN] switching to the other
    switcher->setActiveBackend(TEST_OTHER);

    //! [THEN] the default one was released before the other was created, and the stream restored on the other
    EXPECT_EQ(defaultEngineReferencesAtCreation, onlyTheTestsReference);
    EXPECT_EQ(creationsWhenRestored, 1);
}

TEST_F(AudioEngineSwitcherTests, ABackendThatCantBeCreatedLeavesThePreviousOneActive)
{
    //! [GIVEN] the default backend streams, and the other can't be created
    const auto switcher = makeSwitcher();
    ON_CALL(*m_default.engine, currentStream()).WillByDefault(Return(ownedStream()));
    m_other.creationFails = true;

    //! [WHEN] switching to the other
    const auto result = switcher->setActiveBackend(TEST_OTHER);

    //! [THEN] the default one is created again, and gets the stream back
    EXPECT_EQ(result.status, ApplyStatus::InternalError);
    EXPECT_FALSE(result.streamRestorationFailed);
    EXPECT_EQ(switcher->activeBackend(), TEST_DEFAULT);
    EXPECT_EQ(m_default.creations, 2);
    EXPECT_EQ(m_default.restorations, 1);
    // Nor is the other chosen for the next start
    m_other.creationFails = false;
    EXPECT_EQ(makeSwitcher()->activeBackend(), TEST_DEFAULT);
}

TEST_F(AudioEngineSwitcherTests, AnotherBackendIsActiveIfTheChosenOneCantBeCreated)
{
    m_default.creationFails = true;
    EXPECT_EQ(makeSwitcher()->activeBackend(), TEST_OTHER);
}

TEST_F(AudioEngineSwitcherTests, ABackendWhoseStreamCantBeSuspendedStaysActive)
{
    const auto switcher = makeSwitcher();
    ON_CALL(*m_default.engine, currentStream()).WillByDefault(Return(ownedStream()));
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

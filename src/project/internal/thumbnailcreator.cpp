#include "thumbnailcreator.h"

#include <utility>

using namespace au::project;

void ThumbnailCreator::onThumbnailCreated(std::vector<uint8_t> pngData)
{
    m_thumbnail = std::move(pngData);
}

muse::async::Notification ThumbnailCreator::captureThumbnailRequested() const
{
    return m_createThumbnailRequested;
}

std::optional<std::vector<uint8_t> > ThumbnailCreator::createThumbnail()
{
    m_thumbnail.reset();
    m_createThumbnailRequested.notify();
    return std::exchange(m_thumbnail, std::nullopt);
}

/*
 * Audacity: A Digital Audio Editor
 */
#include "customschemeregistrar.h"

namespace au::au3cloud {
// Dummy impl for macOS
// macOS register scheme via .plist
bool registerCustomScheme(const QString& /*scheme*/)
{
    return true;
}
}

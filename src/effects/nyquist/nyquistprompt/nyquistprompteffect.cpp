/*
 * Audacity: A Digital Audio Editor
 */
#include "nyquistprompteffect.h"

#include "framework/global/types/translatablestring.h"

#include "au3-effects/EffectBase.h"

namespace au::effects {
const ComponentInterfaceSymbol NyquistPromptEffect::Symbol { NYQUIST_PROMPT_ID, NYQUIST_PROMPT_NAME };

NyquistPromptEffect::NyquistPromptEffect()
    : NyquistBase(NYQUIST_PROMPT_ID) {}

ComponentInterfaceSymbol NyquistPromptEffect::GetSymbol() const
{
    return Symbol;
}

EffectFamilySymbol NyquistPromptEffect::GetFamily() const
{
    return { wxT("Audacity"), ::TranslatableString("effects-nyquist", "Built-in") };
}
}

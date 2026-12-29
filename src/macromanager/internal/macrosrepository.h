/*
* Audacity: A Digital Audio Editor
*/
#pragma once

#include <map>

#include "framework/global/modularity/ioc.h"
#include "framework/global/iapplication.h"
#include "framework/global/iglobalconfiguration.h"
#include "framework/global/io/ifilesystem.h"

#include "macromanager/imacrosrepository.h"

namespace au::macromanager {
class MacrosRepository : public IMacrosRepository
{
    muse::GlobalInject<muse::IApplication> application;
    muse::GlobalInject<muse::IGlobalConfiguration> globalConfiguration;
    muse::GlobalInject<muse::io::IFileSystem> fileSystem;

public:
    MacrosRepository() = default;

    void init();

    const MacroList& macros() const override;
    std::optional<Macro> macro(const std::string& name) const override;
    std::optional<Macro> macro(const MacroId& id) const override;
    std::optional<MacroId> macroId(const std::string& name) const override;
    std::vector<std::string> dependentMacros(const std::string& name) const override;
    std::vector<std::string> referencingMacros(const std::string& name) const override;
    muse::Ret validateReferences(const Macro& macro) const override;

    muse::Ret save(const Macro& macro) override;
    muse::Ret remove(const std::string& name) override;
    muse::Ret rename(const std::string& oldName, const std::string& newName) override;

    muse::RetVal<Macro> readMacroFile(const muse::io::path_t& path) const override;
    muse::Ret writeMacroFile(const Macro& macro, const muse::io::path_t& path) const override;

    muse::async::Notification macrosChanged() const override;
    muse::async::Notification macroListChanged() const override;
    muse::async::Channel<std::string> macroRemoved() const override;
    muse::async::Channel<std::string, std::string> macroRenamed() const override;

private:
    Macro edited(Macro macro) const;

    muse::io::path_t userMacrosPath() const;
    std::optional<muse::io::path_t> userMacroFilePath(const std::string& name) const;
    muse::io::path_t newUserMacroFilePath(const std::string& name) const;

    void reload();
    muse::Ret visitReferences(const Macro& macro, std::vector<std::string>& path) const;

    MacroList m_macros;
    std::map<std::string, muse::io::path_t> m_userMacroFiles;
    muse::async::Notification m_macrosChanged;
    muse::async::Notification m_macroListChanged;
    muse::async::Channel<std::string> m_macroRemoved;
    muse::async::Channel<std::string, std::string> m_macroRenamed;
};
}

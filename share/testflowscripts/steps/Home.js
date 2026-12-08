/*
 * Audacity: A Digital Audio Editor
 */

var Navigation = require("Navigation.js")
var u = require("steps/TestUtils.js")

function findRecentProject(name) {
    var controls = api.navigation.controls("RecentProjects", "RecentProjectsGrid")
    for (var i = 0; i < controls.length; ++i) {
        // api.testflow.saveProject prefixes the file name with a timestamp
        var n = controls[i].name
        if (n === name || n.endsWith("_" + name)) {
            return n
        }
    }
    return ""
}

module.exports = {
    // Go to main home screen
    goToHome: function () {
        Navigation.triggerControl("TopTool", "MainToolBar", "Home")
    },
    // Open first last project, create new project if no projects are available.
    openLastProject: function () {
        Navigation.goToControl("RecentProjects", "RecentProjectsGrid", "New project")
        api.navigation.right()
        api.navigation.trigger()
    },
    // Open a recent project by its name, without the extension; false if it is not there
    openRecentProject: function (name) {
        var found = ""
        u.waitFor(function () {
            found = findRecentProject(name)
            return found !== ""
        }, 5000)
        return found !== "" && api.navigation.triggerControl("RecentProjects", "RecentProjectsGrid", found)
    },
    // Create new project
    createNewProject: function () {
        Navigation.triggerControl("RecentProjects", "RecentProjectsGrid", "New project")
    }
}

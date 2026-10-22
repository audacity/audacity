/*
 * SPDX-License-Identifier: GPL-3.0-only
 * MuseScore-CLA-applies
 *
 * MuseScore
 * Music Composition & Notation
 *
 * Copyright (C) 2021 MuseScore BVBA and others
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License version 3 as
 * published by the Free Software Foundation.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program.  If not, see <https://www.gnu.org/licenses/>.
 */

pragma ComponentBehavior: Bound

import QtQuick
import Qt.labs.platform as PLATFORM

import Audacity.AppShell

Item {
    id: root

    readonly property bool available: menuModel.isGlobalMenuAvailable()

    PLATFORM.MenuBar {
        id: menuBar
    }

    PlatformAppMenuModel {
        id: menuModel
    }

    function load() {
        menuModel.load()

        var items = menuModel.items
        for (var i in items) {
            var item = items[i]
            var menu = makeMenu(item)

            menuBar.addMenu(menu)

            menu.load()

            item.subitemsChanged.connect(function (subitems, menuId) {
                for (var l in menuBar.menus) {
                    var menu = menuBar.menus[l]
                    if (menu.menuId === menuId) {
                        menu.subitems = subitems
                        menu.load()
                    }
                }
            })
        }

        menuModel.itemsChanged.connect(function () {
            for (var i in menuModel.items) {
                var menu = menuBar.menus[i]
                menu.subitems = menuModel.items[i].subitems
                menu.load()
            }
        })
    }

    //! NOTE A submenu may be empty at creation time (e.g. "Open recent" with no recent files),
    //! it still has to be created as a menu, otherwise it can't be populated later
    function isSubmenu(item) {
        return (Boolean(item.subitems) && item.subitems.length > 0) || String(item.id).startsWith("menu-")
    }

    function makeMenu(menuInfo) {
        var menu = menuComponent.createObject(menuBar)

        setUpMenu(menu, menuInfo)

        return menu
    }

    function setUpMenu(menu, menuInfo) {
        menu.menuId = menuInfo.id
        menu.menuInfo = menuInfo
        menu.title = menuInfo.title
        menu.subitems = menuInfo.subitems
        menu.menuItem.role = PLATFORM.MenuItem.NoRole

        menuInfo.subitemsChanged.connect(function (subitems, menuId) {
            if (menu.menuId === menuId) {
                menu.subitems = subitems
                menu.load()
            }
        })
    }

    function makeMenuItem(parentMenu, itemInfo) {
        var menuItem = menuItemComponent.createObject(parentMenu)

        setUpMenuItem(menuItem, itemInfo)

        return menuItem
    }

    function setUpMenuItem(menuItem, itemInfo) {
        menuItem.itemId = itemInfo.id
        menuItem.itemInfo = itemInfo
        menuItem.text = itemInfo.title + "\t" + itemInfo.portableShortcuts
        menuItem.checkable = itemInfo.checkable
        menuItem.separator = !Boolean(itemInfo.title)
        menuItem.role = itemInfo.role
    }

    Component {
        id: menuComponent

        PLATFORM.Menu {
            property string menuId: ""
            property var menuInfo: null
            property var subitems: []

            enabled: menuInfo ? menuInfo.enabled : true

            function load() {
                clear()

                for (var i in subitems) {
                    var item = subitems[i]
                    if (!Boolean(item)) {
                        continue
                    }

                    var isMenu = root.isSubmenu(item)

                    if (isMenu) {
                        let menu = root.makeMenu(item)
                        addMenu(menu)
                        menu.load()
                    } else {
                        let menuItem = root.makeMenuItem(this, item)
                        addItem(menuItem)
                    }
                }
            }

            function update() {
                for (var i in subitems) {
                    let item = subitems[i]
                    if (!Boolean(item)) {
                        continue
                    }

                    let isMenu = root.isSubmenu(item)

                    if (isMenu) {
                        root.setUpMenu(items[i].subMenu, item)
                    } else {
                        root.setUpMenuItem(items[i], item)
                    }
                }
            }

            onAboutToShow: {
                update()
            }
        }
    }

    Component {
        id: menuItemComponent

        PLATFORM.MenuItem {
            property string itemId: ""
            property var itemInfo: null

            enabled: itemInfo ? itemInfo.enabled : true
            checked: itemInfo ? itemInfo.checked : false

            onTriggered: {
                Qt.callLater(menuModel.handleMenuItem, itemId)
            }
        }
    }
}

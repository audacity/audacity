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

                //! NOTE The submenu became empty, so it has to be recreated as a disabled item
                if (menu.ownerMenu && (!Boolean(subitems) || subitems.length === 0)) {
                    menu.ownerMenu.load()
                }
            }
        })
    }

    function makeMenuItem(parentMenu, itemInfo) {
        var menuItem = menuItemComponent.createObject(parentMenu)

        setUpMenuItem(menuItem, itemInfo)

        //! NOTE An empty submenu (e.g. "Open recent" without recent files) is created as a disabled item,
        //! so when it gets populated, the parent menu has to be rebuilt to turn it into a real submenu
        const isEmptySubmenu = String(itemInfo.id).startsWith("menu-") && itemInfo.subitems.length === 0
        if (isEmptySubmenu) {
            const onSubitemsChanged = function (subitems, menuId) {
                if (Boolean(subitems) && subitems.length > 0) {
                    itemInfo.subitemsChanged.disconnect(onSubitemsChanged)
                    parentMenu.load()
                }
            }
            itemInfo.subitemsChanged.connect(onSubitemsChanged)
        }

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
            property var ownerMenu: null

            enabled: menuInfo ? menuInfo.enabled : true

            function load() {
                clear()

                for (var i in subitems) {
                    var item = subitems[i]
                    if (!Boolean(item)) {
                        continue
                    }

                    var isMenu = Boolean(item.subitems) && item.subitems.length > 0

                    if (isMenu) {
                        let menu = root.makeMenu(item)
                        menu.ownerMenu = this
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

                    let isMenu = Boolean(item.subitems) && item.subitems.length > 0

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

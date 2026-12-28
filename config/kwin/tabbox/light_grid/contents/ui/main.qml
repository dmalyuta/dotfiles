// The Alt+Tab switcher: KWin's thumbnail grid, rebuilt to open within one refresh of the screen.
//
// KWin draws its popups in the thread that draws the screen. Its own grid (thumbnail_grid) makes
// its whole window anew each time, out of Plasma's frames, layouts and buttons: that holds the
// thread for some 70 ms with 13 windows, so four refreshes are skipped at each Alt+Tab. This one
// keeps its window, and an entry is a thumbnail, an icon and a text: under 10 ms, mostly. It has no
// close buttons.
//
// Set as the switcher by scripts/lib/kde/desktop.sh.
//
// Author: Danylo Malyuta, 2026.

import QtQuick
import QtQuick.Window
import org.kde.kirigami as Kirigami
import org.kde.kwin as KWin

KWin.TabBoxSwitcher {
    id: tabBox

    Window {
        id: window

        readonly property int unit: Kirigami.Units.gridUnit
        readonly property int count: grid.count
        readonly property int maxWidth: tabBox.screenGeometry.width * 0.9
        readonly property int maxHeight: tabBox.screenGeometry.height * 0.7
        // The number of columns that leaves the fewest empty places, among those not much taller
        // than wide.
        readonly property int columns: {
            const most = Math.max(1, Math.min(count, Math.floor(maxWidth / grid.cellWidth)));
            let best = most;
            let bestEmpty = (most - count % most) % most;
            for (let c = most - 1; c > 0 && c * c >= count; c--) {
                if (Math.ceil(count / c) * grid.cellHeight > maxHeight)
                    break;
                const empty = (c - count % c) % c;
                if (empty < bestEmpty) {
                    best = c;
                    bestEmpty = empty;
                }
            }
            return best;
        }

        readonly property int rows: Math.max(1, Math.ceil(count / columns))

        visible: tabBox.visible
        flags: Qt.ToolTip | Qt.FramelessWindowHint | Qt.X11BypassWindowManagerHint
        color: "transparent"
        width: Math.min(Math.max(1, columns) * grid.cellWidth, maxWidth) + 2 * frame.pad
        height: Math.min(rows * grid.cellHeight, maxHeight) + 2 * frame.pad
        x: tabBox.screenGeometry.x + Math.round((tabBox.screenGeometry.width - width) / 2)
        y: tabBox.screenGeometry.y + Math.round((tabBox.screenGeometry.height - height) / 2)

        onSceneGraphError: () => {} // Else Qt ends KWin when the GPU is reset.

        Rectangle {
            id: frame
            readonly property int pad: Kirigami.Units.smallSpacing
            anchors.fill: parent
            radius: 5
            color: Kirigami.Theme.backgroundColor
            border.width: 1
            border.color: Qt.alpha(Kirigami.Theme.textColor, 0.2)
        }

        Text {
            anchors.centerIn: parent
            visible: grid.count === 0
            text: "No open windows"
            color: Kirigami.Theme.textColor
            font: Kirigami.Theme.defaultFont
        }

        GridView {
            id: grid
            anchors.fill: parent
            anchors.margins: frame.pad
            clip: contentHeight > height
            focus: true
            model: tabBox.model
            currentIndex: tabBox.currentIndex
            cellWidth: window.unit * 17
            // The thumbnail in the screen's proportions, and the caption.
            cellHeight: window.unit * 3 + Math.round(window.unit * 16 * tabBox.screenGeometry.height
                                                     / Math.max(1, tabBox.screenGeometry.width))
            keyNavigationWraps: true
            highlightMoveDuration: 0
            onCurrentIndexChanged: tabBox.currentIndex = currentIndex

            highlight: Rectangle {
                radius: 5
                color: Qt.alpha(Kirigami.Theme.highlightColor, 0.3)
                border.width: 1
                border.color: Kirigami.Theme.highlightColor
            }

            delegate: MouseArea {
                id: cell
                required property int index
                required property var model
                width: grid.cellWidth
                height: grid.cellHeight
                hoverEnabled: true
                Accessible.name: model.caption
                Accessible.role: Accessible.ListItem
                onClicked: tabBox.model.activate(index)

                KWin.WindowThumbnail {
                    anchors.fill: parent
                    anchors.margins: window.unit / 2
                    anchors.bottomMargin: window.unit * 2.5
                    wId: cell.model.windowId
                }
                Kirigami.Icon {
                    anchors.horizontalCenter: parent.horizontalCenter
                    anchors.bottom: caption.top
                    width: Kirigami.Units.iconSizes.huge
                    height: width
                    source: cell.model.icon
                }
                Text {
                    id: caption
                    anchors.left: parent.left
                    anchors.right: parent.right
                    anchors.bottom: parent.bottom
                    anchors.margins: window.unit / 2
                    text: cell.model.caption
                    textFormat: Text.PlainText
                    color: Kirigami.Theme.textColor
                    font: Kirigami.Theme.defaultFont
                    horizontalAlignment: Text.AlignHCenter
                    elide: Text.ElideRight
                }
            }
        }
    }
}

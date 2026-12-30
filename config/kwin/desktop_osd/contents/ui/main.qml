// Lightweight virtual desktop switch OSD, shown centered just above the taskbar (like Windows 11).
//
// KWin's built-in desktopchangeosd uses PlasmaCore.Window (SVG theme frames, blur, shadow) and
// resizes its window on every switch, reallocating its backing surface synchronously on KWin's
// compositing thread. This one uses a fixed-size plain Window with a snug pill inside, so the
// surface is allocated once and never resized.
//
// Installed by scripts/lib/kde/desktop.sh.
//
// Author: Danylo Malyuta, 2026.

import QtQuick
import QtQuick.Window as QQW
import org.kde.kirigami as Kirigami
import org.kde.kwin

QQW.Window {
    id: osd
    visible: false
    // Fixed surface size so KWin never reallocates the backing buffer when desktop names differ.
    width: 260
    height: 40
    color: "transparent"
    flags: Qt.ToolTip | Qt.FramelessWindowHint | Qt.X11BypassWindowManagerHint

    property int hideDelay: 200

    function loadConfig() {
        hideDelay = KWin.readConfig("PopupHideDelay", 200);
    }

    Component.onCompleted: loadConfig()
    onSceneGraphError: () => {} // Else Qt ends KWin when the GPU is reset.

    Connections {
        target: Options
        function onConfigChanged() {
            osd.loadConfig();
        }
    }

    Connections {
        target: Workspace
        function onCurrentDesktopChanged(previous, current, screen) {
            if (Workspace.isEffectActive("overview") || (osd.visible && screen !== Workspace.activeScreen))
                return;
            // PlacementArea excludes the taskbar/panels, so the pill sits just above it.
            const area = Workspace.clientArea(KWin.PlacementArea, screen, current);
            label.text = current.name;
            osd.x = area.x + Math.round((area.width - osd.width) / 2);
            osd.y = area.y + area.height - osd.height - 16;
            osd.visible = true;
            hideTimer.restart();
        }
    }

    Timer {
        id: hideTimer
        repeat: false
        interval: osd.hideDelay
        onTriggered: osd.visible = false
    }

    Rectangle {
        anchors.centerIn: parent
        width: Math.min(osd.width, Math.ceil(label.implicitWidth) + 32)
        height: 36
        radius: 8
        color: Kirigami.Theme.backgroundColor
        border.width: 1
        border.color: Qt.alpha(Kirigami.Theme.textColor, 0.2)

        Text {
            id: label
            anchors.centerIn: parent
            width: Math.min(implicitWidth, osd.width - 32)
            color: Kirigami.Theme.textColor
            font.family: Kirigami.Theme.defaultFont.family
            font.pixelSize: 14
            font.weight: Font.Medium
            textFormat: Text.PlainText
            horizontalAlignment: Text.AlignHCenter
            elide: Text.ElideRight
        }
    }
}

// Settings of scripts/patches/plasma-battery-absent-devices.patch,
// kidletime-wayland-simulate-activity.patch and kwin-screens-on-after-wakeup.patch.

import QtQuick
import QtQuick.Controls as QQC2
import QtQuick.Layouts
import org.kde.kirigami as Kirigami
import org.kde.kcmutils as KCM

KCM.SimpleKCM {
    component Help: QQC2.Label {
        Layout.fillWidth: true
        Layout.maximumWidth: Kirigami.Units.gridUnit * 24
        wrapMode: Text.Wrap
        font: Kirigami.Theme.smallFont
        opacity: 0.7
    }

    Kirigami.FormLayout {
        QQC2.CheckBox {
            Kirigami.FormData.label: "Battery menu:"
            text: "List a device's battery only once it's there"
            checked: kcm.settings.hideAbsentDeviceBatteries
            onToggled: kcm.settings.hideAbsentDeviceBatteries = checked
            KCM.SettingStateBinding {
                configObject: kcm.settings
                settingName: "hideAbsentDeviceBatteries"
            }
        }
        Help {
            text: "Like the touchscreen pen's, which shows at 0% until a pen is used. Applying a change restarts the panel."
        }
        QQC2.CheckBox {
            Kirigami.FormData.label: "Sleep:"
            text: "Sleep again after waking up by itself"
            checked: kcm.settings.restartIdleTimers
            onToggled: kcm.settings.restartIdleTimers = checked
            KCM.SettingStateBinding {
                configObject: kcm.settings
                settingName: "restartIdleTimers"
            }
        }
        Help {
            text: "After a wakeup nobody touches, sleep again once the idle time has passed. Off: it stays awake until used."
        }
        QQC2.CheckBox {
            text: "Show the lock screen as soon as it wakes up"
            checked: kcm.settings.screensOnAfterSleep
            onToggled: kcm.settings.screensOnAfterSleep = checked
            KCM.SettingStateBinding {
                configObject: kcm.settings
                settingName: "screensOnAfterSleep"
            }
        }
        Help {
            text: "Turn the screen on after a sleep. Off: it stays black until the mouse, the touchpad or a key is touched, so a wakeup nobody asked for doesn't light it. On by default without a battery."
        }
        QQC2.CheckBox {
            Kirigami.FormData.label: "Hibernation:"
            text: "Show the lock screen as soon as it resumes"
            checked: kcm.settings.screensOnAfterHibernation
            onToggled: kcm.settings.screensOnAfterHibernation = checked
            KCM.SettingStateBinding {
                configObject: kcm.settings
                settingName: "screensOnAfterHibernation"
            }
        }
        Help {
            text: "Turn the screen on after the boot splash. Off: it stays black until the touchpad or a key is touched."
        }
    }
}

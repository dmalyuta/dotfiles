# shellcheck shell=bash
# shellcheck disable=SC2034,SC2154 # shares variables with scripts/configure_kde and its other libraries
#
# configure_kde's input devices and screens: keyboard, cursor, pointer devices, screen brightness and
# the on-screen keyboard.

# Since Plasma 6.7, KWin's Vulkan path keeps a context on the NVIDIA dGPU, which then never
# suspends. On the laptop KWin renders with OpenGL on the iGPU anyway. Not on the desktop, whose
# screens are on the NVIDIA card: there KWin uses Vulkan to copy buffers between the GPUs, and its
# OpenGL fallback is slow on NVIDIA (KDE bug 517987), which makes the cursor choppy. Plasma reads
# this file at login.
keep_kwin_off_vulkan() {
	if is_laptop && has_nvidia; then
		mkdir -p "${kwin_env%/*}"
		echo 'export KWIN_DISABLE_VULKAN=1' >"$kwin_env"
	else
		rm -f "$kwin_env"
	fi
}

# KWin drives one GPU only: the CPU's iGPU if a screen is connected to it (always true on a laptop,
# whose built-in display and USB-C outputs are on the iGPU), the NVIDIA card otherwise. With both,
# KWin's multi-GPU copy path fails to allocate swapchain buffers ("Failed to allocate a graphics
# buffer for a swapchain"), stalling the render thread for 17-33 ms (up to 267 ms after a wake) and
# making the cursor choppy. A screen on the other GPU stays dark, except on a laptop where an
# external HDMI display on the NVIDIA card is already connected at login (then the iGPU stays first
# and the NVIDIA card is added for it). The file looks at each login: the cards' numbers can change
# between boots.
#
# On the desktop, the iGPU was also for a smooth cursor while NVIDIA's driver gave KWin no vblank
# timestamps, see nvidia_vblank_timestamps in scripts/lib/hardware/system.sh. It stays the way out
# if that option stops working.
# Apps then draw on the iGPU too, unless started with bin/nvidia-run.
keep_kwin_on_one_gpu() {
	rm -f ~/.config/plasma-workspace/env/kwin-nvidia-only.sh # its name until 2026-11
	if has_nvidia; then
		mkdir -p "${kwin_gpu_env%/*}"
		cat >"$kwin_gpu_env" <<'EOF'
# KWin drives one GPU only, see keep_kwin_on_one_gpu in the dotfiles' scripts/lib/kde/input.sh: the
# iGPU if a screen is connected to it, the NVIDIA card otherwise.
kwin_igpu='' kwin_nvidia='' kwin_nvidia_screen=''
for card in /sys/class/drm/card*; do
	case ${card##*/} in *-*) continue ;; esac
	case $(readlink "$card/device/driver") in
	*/nvidia)
		kwin_nvidia=/dev/dri/${card##*/}
		for status in "$card"-*/status; do
			[ "$(cat "$status" 2>/dev/null)" = connected ] && kwin_nvidia_screen=1
		done
		;;
	*/amdgpu | */i915 | */xe)
		for status in "$card"-*/status; do
			[ "$(cat "$status" 2>/dev/null)" = connected ] && kwin_igpu=/dev/dri/${card##*/}
		done
		;;
	esac
done
kwin_laptop=''
for bat in /sys/class/power_supply/BAT*; do [ -d "$bat" ] && kwin_laptop=1; done
if [ -n "$kwin_igpu" ] && [ -n "$kwin_nvidia_screen" ] && [ -n "$kwin_laptop" ]; then
	export KWIN_DRM_DEVICES="$kwin_igpu:$kwin_nvidia"
elif [ -n "$kwin_igpu$kwin_nvidia" ]; then
	export KWIN_DRM_DEVICES=${kwin_igpu:-$kwin_nvidia}
fi
unset card status bat kwin_igpu kwin_nvidia kwin_nvidia_screen kwin_laptop
EOF
	else
		rm -f "$kwin_gpu_env"
	fi
}

# KWin's memory stays in RAM, never in swap. Other programs' memory use swaps out what KWin hasn't
# touched for a while, and its next popup (the Alt+Tab switcher, the desktop's name) then likely
# waits for the disk, and the whole screen with it: the first popup after an hour or more without
# one lost 200 ms of frames as a median and 1.3 s at worst, the others 17 ms (gui refresh_stats).
# What is in swap already comes back as KWin uses it.
keep_kwin_in_ram() {
	local dir=~/.config/systemd/user/plasma-kwin_wayland.service.d
	local conf='# KWin is never swapped out, see keep_kwin_in_ram in the dotfiles.
[Service]
MemorySwapMax=0'
	[ "$(cat "$dir/50-no-swap.conf" 2>/dev/null)" = "$conf" ] && return 0
	mkdir -p "$dir"
	printf '%s\n' "$conf" >"$dir/50-no-swap.conf"
	systemctl --user daemon-reload
}

configure_keyboard_and_cursor() {
	kconf --file kcminputrc --group Keyboard --key RepeatDelay 150
	kconf --file kcminputrc --group Keyboard --key RepeatRate 50
	kconf --file kcminputrc --group Mouse --key cursorSize 24
	# Tell running apps the cursor changed (5 is KGlobalSettings::CursorChanged).
	gdbus emit --session --object-path /KGlobalSettings \
		--signal org.kde.KGlobalSettings.notifyChange 5 0
}

# The pointer devices, one "vendor|product|name" per line, with the ids in decimal as KDE's
# settings name them.
pointer_devices() {
	gawk -v RS= '/Handlers=[^\n]*mouse/ &&
		match($0, /Vendor=(\w+) Product=(\w+).*N: Name="([^"]*)"/, m) {
			print strtonum("0x" m[1]) "|" strtonum("0x" m[2]) "|" m[3]
		}' /proc/bus/input/devices
}

# Libinput settings are per device: touchpads scroll the traditional way, mice are slowed down.
configure_pointer_devices() {
	local vendor product name device
	while IFS='|' read -r vendor product name; do
		device=(--file kcminputrc --group Libinput --group "$vendor" --group "$product" --group "$name")
		if [[ ${name,,} == *touchpad* ]]; then
			kconf "${device[@]}" --key NaturalScroll false
		else
			kconf "${device[@]}" --key PointerAcceleration -- -0.325
		fi
	done < <(pointer_devices)
}

# No automatic screen brightness (System Settings > Display): on each screen that has it on. KWin
# keeps the setting per screen.
turn_off_auto_brightness() {
	local output
	while read -r output; do
		kscreen-doctor "output.$output.autoBrightness.disable" >/dev/null
	done < <(kscreen-doctor -o 2>/dev/null | sed 's/\x1b\[[0-9;]*m//g' | awk '
		$1 == "Output:" { name = $3 }
		/Automatic brightness: supported, enabled/ { print name }')
}

# The on-screen keyboard, on a machine that folds into a tablet. KWin would pop it up over the app
# whenever a text field is tapped, so it never shows by itself (VirtualKeyboardMode 0): a tray
# button, shown in tablet mode, brings it up, see config/plasma/oskbutton.
plasma_keyboard=/usr/share/applications/org.kde.plasma.keyboard.desktop
set_up_onscreen_keyboard() {
	if [ -f "$plasma_keyboard" ]; then
		kconf --file kwinrc --group Wayland --key InputMethod "$plasma_keyboard"
		kconf --file kwinrc --group Wayland --key VirtualKeyboardMode 0
		# KWin reads the mode at login, so also set it live.
		kwin /VirtualKeyboard org.freedesktop.DBus.Properties.Set org.kde.kwin.VirtualKeyboard mode '<0>'
		mkdir -p ~/.local/share/plasma/plasmoids
		ln -sfn "$dotfiles"/config/plasma/oskbutton ~/.local/share/plasma/plasmoids/dotfiles.oskbutton
	fi
	# It also pops up accented characters when a physical key is held. Holding a key should repeat
	# it.
	kconf --file plasmakeyboardrc --group General --key diacriticsPopupEnabled false
}

# shellcheck shell=bash
# shellcheck disable=SC2034,SC2154 # shares variables with scripts/configure_hardware and its other libraries
#
# configure_hardware's settings for any machine: GPUs, kernel, clock, screen rotation, and the
# patched libraries.

# On a laptop with an AMD iGPU, show Vulkan apps only that one: Electron apps (Obsidian, VS Code)
# list every GPU through Vulkan at startup, which wakes the NVIDIA dGPU. bin/nvidia-run runs one
# on the dGPU. Not on the desktop, whose screens are on the NVIDIA card: an app drawing on the
# iGPU can't show its window there.
hide_dgpu_from_vulkan() {
	local conf=~/.config/environment.d/60-vulkan-igpu.conf
	local radeon_icd=/usr/share/vulkan/icd.d/radeon_icd.x86_64.json
	if is_laptop && [ -n "$nvidia_version" ] && lspci -d 1002: | grep -qE 'VGA|3D|Display'; then
		mkdir -p ~/.config/environment.d
		cat >"$conf" <<EOF
# Vulkan apps only see the AMD iGPU, so they don't wake the NVIDIA dGPU. nvidia-run uses the dGPU.
VK_DRIVER_FILES=$radeon_icd
VK_ICD_FILENAMES=$radeon_icd
EOF
	else
		rm -f "$conf"
	fi
}

# Have NVIDIA's driver give vblank timestamps, which it doesn't by default. KWin plans each frame
# and cursor move from the time of the last vblank: without them it gets the times the driver
# reported each frame instead, many of them not at a vblank, its timing drifts, and the cursor
# stutters at random moments on a screen on the NVIDIA GPU (KDE bugs 489952, 525229). Smooth with
# it on kernel 7.3.6 and driver 620.73; on kernel 7.2.15 it slowed the desktop to about 2 fps.
# The driver gives these timestamps on the wrong clock, which
# scripts/patches/nvidia-drm-vblank-timestamps-monotonic.patch fixes.
# To boot without it once, press e in GRUB's menu and delete it. New kernels copy the option from
# the running one.
nvidia_vblank_timestamps() {
	[ -n "$nvidia_version" ] || return 0
	if ! sudo grubby --info=DEFAULT | grep -q '^args=.*\bnvidia-drm\.vblank=1\b'; then
		sudo grubby --update-kernel=ALL --args=nvidia-drm.vblank=1
		reboot_for "Kernel option nvidia-drm.vblank=1, for a smooth cursor on screens on the NVIDIA GPU"
	fi
}

# On the desktop, keep the NVIDIA GPU's memory clock up while a window that needs it has the
# focus. Idle, the GPU drops the clock to 405 MHz, and switching back up to 14001 MHz when work
# arrives stalls it for a moment: panning a page in PDF-XChange Editor stuttered at the start of
# each pan (not on the iGPU, which has no such switch), and the selection of a Flameshot capture
# stood still at the start of a drag. From 7001 MHz up the switch isn't felt, but
# idling there takes 36 W, not 18 W, so only while it matters: the App Hotkeys KWin script
# (config/kwin/apphotkeys) starts the user unit nvidia-memory-awake.service when such a window
# gets the focus and stops it when it loses it. The unit sets and resets the clock's lower limit
# with nvidia-smi, which needs root, so sudo lets the user run just those two commands.
# Not on the laptop, where the limit would keep the dGPU from powering off.
nvidia_memory_clock_on_focus() {
	local unit=nvidia-memory-awake.service rule=/etc/sudoers.d/nvidia-memory-clock tmp
	if ! is_laptop && [ -n "$nvidia_version" ]; then
		tmp=$(mktemp)
		# A comma separates commands in sudoers, so the one in the argument is escaped.
		cat >"$tmp" <<EOF
# The two commands of the user unit $unit, see nvidia_memory_clock_on_focus in the dotfiles'
# scripts/lib/hardware/system.sh.
$USER ALL=(root) NOPASSWD: /usr/bin/nvidia-smi --lock-memory-clocks=7001\\,14001, /usr/bin/nvidia-smi --reset-memory-clocks
EOF
		# A broken sudoers file locks sudo out, so check it first.
		if ! sudo cmp -s "$tmp" "$rule" && sudo visudo -cqf "$tmp"; then
			sudo install -Z -m440 "$tmp" "$rule"
		fi
		rm -f "$tmp"
		mkdir -p ~/.config/systemd/user
		ln -sf "$dotfiles/config/systemd-user/$unit" ~/.config/systemd/user/
		systemctl --user daemon-reload
	else
		sudo rm -f "$rule"
		if [ -L ~/.config/systemd/user/$unit ]; then
			rm -f ~/.config/systemd/user/$unit
			systemctl --user daemon-reload
		fi
	fi
}

# Zen 5's 32-bit RDSEED is broken until a microcode fix that needs a BIOS update, so the kernel
# prints "RDSEED32 is broken" on screen at every boot (and harmlessly turns it off), at emergency
# level, which only loglevel=0 keeps off the console. Panics still show. New kernels copy the
# option from the running one.
hide_rdseed_boot_message() {
	if journalctl -k -b 0 -q -g 'RDSEED32 is broken' >/dev/null 2>&1 &&
		! sudo grubby --info=DEFAULT | grep -q '^args=.*\bloglevel=0\b'; then
		sudo grubby --update-kernel=ALL --args=loglevel=0
		reboot_for "Kernel option loglevel=0, which hides the RDSEED32 boot message"
	fi
}

# On a laptop, keep the processor out of its deepest idle state while it is awake, for fewer
# skipped screen refreshes: see scripts/bin/idle-depth, which is the unit's command and a sleep
# hook too, as a sleep is left its deep states. Only where there is such a state (C3, where ACPI
# lists them, as on AMD).
limit_idle_depth() {
	is_laptop || return 0
	[ "$(cat /sys/devices/system/cpu/cpu0/cpuidle/state3/name 2>/dev/null)" = C3 ] || return 0
	install_sleep_hook bin/idle-depth
	install_unit idle-depth.service
	install_command idle-depth && sudo systemctl try-restart idle-depth
	sudo systemctl enable --now idle-depth
}

# On an AMD laptop using tuned, keep all three PPD profiles smooth and unstick scaling_max_freq
# after powersave:
# - tuned's powersave profile sets boost=0, which on amd-pstate-epp clamps scaling_max_freq to
#   nominal_freq (2.0 GHz). Switching back to balanced, balanced-battery or throughput-performance
#   sets boost=1, but scaling_max_freq stays stuck at 2.0 GHz, so scripts/tuned/amd-boost-restore.sh
#   resets it to cpuinfo_max_freq whenever a boost=1 profile starts.
# - balanced-battery uses balance_power EPP by default, which doubled non-swapchain skipped
#   refreshes on battery (0.086 % vs 0.042 % on AC, gui refresh_stats). balance_performance keeps
#   KWin's pre-vblank bursts on time without raising idle draw.
# - powersave uses power EPP by default; balance_power keeps it smoother while preserving boost=0
#   and the lower power limits.
tune_laptop_cpu_profile() {
	is_laptop && installed tuned && [ -d /sys/devices/system/cpu/amd_pstate ] || return 0
	local changed=
	install_script_file tuned/amd-boost-restore.sh /etc/tuned/profiles/balanced/script.sh 755 &&
		changed=1
	install_script_file tuned/amd-boost-restore.sh \
		/etc/tuned/profiles/throughput-performance/script.sh 755 &&
		changed=1
	write_root_file /etc/tuned/profiles/balanced/tuned.conf <<'EOF' && changed=1
# Restore scaling_max_freq when boost=1 is applied after powersave, see tune_laptop_cpu_profile
# in the dotfiles' scripts/lib/hardware/system.sh.
[main]
summary=General non-specialized tuned profile

[modules]
cpufreq_conservative=+r

[cpu]
priority=10
governor=schedutil|ondemand|powersave
energy_perf_bias=normal
energy_performance_preference=balance_performance
boost=1

[acpi]
platform_profile=balanced

[audio]
timeout=10

[video]
radeon_powersave=dpm-balanced, auto
panel_power_savings=0

[disk]

[scsi_host]
alpm=med_power_with_dipm

[script]
script=${i:PROFILE_DIR}/script.sh
EOF
	write_root_file /etc/tuned/profiles/balanced-battery/tuned.conf <<'EOF' && changed=1
# Keep EPP at balance_performance on battery for smooth screen refreshes, see
# tune_laptop_cpu_profile in the dotfiles' scripts/lib/hardware/system.sh.
[main]
summary=Balanced profile biased towards power savings changes for battery
include=balanced

[cpu]
energy_performance_preference=balance_performance
boost=1

[video]
panel_power_savings=1
EOF
	write_root_file /etc/tuned/profiles/throughput-performance/tuned.conf <<'EOF' && changed=1
# Restore scaling_max_freq when boost=1 is applied after powersave, see tune_laptop_cpu_profile
# in the dotfiles' scripts/lib/hardware/system.sh.
[main]
summary=Broadly applicable tuning that provides excellent performance across a variety of common server workloads

[cpu]
governor=performance
energy_perf_bias=performance
min_perf_pct=100
energy_performance_preference=performance
boost=1

[acpi]
platform_profile=performance

[vm]
dirty_bytes=40%
dirty_background_bytes=10%

[disk]
readahead=>4096

[sysctl]
vm.swappiness=10
net.core.somaxconn=>2048

[video]
panel_power_savings=0

[script]
script=${i:PROFILE_DIR}/script.sh
EOF
	write_root_file /etc/tuned/profiles/powersave/tuned.conf <<'EOF' && changed=1
# Use balance_power EPP instead of power for smoother screen refreshes while keeping boost=0, see
# tune_laptop_cpu_profile in the dotfiles' scripts/lib/hardware/system.sh.
[main]
summary=Optimize for low power consumption

[cpu]
governor=schedutil|conservative|powersave
energy_perf_bias=powersave|power
energy_performance_preference=balance_power
boost=0

[acpi]
platform_profile=low-power|quiet

[eeepc_she]

[vm]

[audio]
timeout=10

[video]
radeon_powersave=dpm-battery, auto
panel_power_savings=3

[disk]

[net]

[scsi_host]
alpm=med_power_with_dipm

[sysctl]
vm.dirty_writeback_centisecs=1500
kernel.nmi_watchdog=0

[script]
script=/usr/lib/tuned/profiles/powersave/script.sh
EOF
	[ -z "$changed" ] || sudo systemctl try-restart tuned
}

# Go from the boot splash straight to the login screen. Plasma's login manager, unlike GDM, doesn't
# take the screen over from Plymouth: plymouth-quit.service ends the splash first, and the text
# console shows, black with a blinking cursor, until the login screen draws. So the splash's last
# frame stays on screen until then, and the console's cursor is hidden so it doesn't blink on top.
# New kernels copy the option from the running one.
seamless_boot_splash() {
	installed plymouth || return 0
	local changed=
	if write_root_file /etc/systemd/system/plymouth-quit.service.d/50-retain-splash.conf <<'EOF'; then
# The splash stays on screen until the login screen draws, see seamless_boot_splash in the dotfiles.
[Service]
ExecStart=
ExecStart=-/usr/bin/plymouth quit --retain-splash
EOF
		sudo systemctl daemon-reload
		changed=1
	fi
	if ! sudo grubby --info=DEFAULT | grep -q '^args=.*\bvt\.global_cursor_default=0\b'; then
		sudo grubby --update-kernel=ALL --args=vt.global_cursor_default=0
		changed=1
	fi
	[ -z "$changed" ] || reboot_for "The boot splash going straight to the login screen"
}

# The hardware clock in UTC, Linux's default, unless Windows is installed, which keeps it in local
# time: systemd never updates a local-time clock, so it's an hour off after each daylight saving
# change. Look for Windows itself, as its boot entry can outlive it.
keep_hardware_clock_in_utc() {
	if sudo test -e /boot/efi/EFI/Microsoft/Boot/bootmgfw.efi &&
		lsblk -nro FSTYPE | grep -qixE 'ntfs|bitlocker'; then
		[ "$(timedatectl show -p LocalRTC --value)" = yes ] ||
			note "Windows is installed: run 'sudo timedatectl set-local-rtc 1' if its clock is off."
	elif [ "$(timedatectl show -p LocalRTC --value)" = yes ]; then
		sudo timedatectl set-local-rtc 0
	fi
}

# After each sleep and hibernation, bring KWin's memory back into RAM, for no long freezes of the
# screen at its first popups: see scripts/bin/kwin-in-ram, which is the unit's command.
bring_kwin_back_after_sleep() {
	install_command kwin-in-ram
	install_unit kwin-in-ram.service
	sudo systemctl enable -q kwin-in-ram
}

# Correct the clock gently. After a sleep or hibernation it is up to a second off, and once online
# chronyd by default speeds it up or slows it down by 8.3 % until it is right. KWin plans each
# frame by that clock (CLOCK_MONOTONIC): while it runs slow, the next refresh comes 1.4 ms before
# KWin expects it, so KWin misses every other one, and the screen runs at 30 fps for up to some
# seconds after the network connects (gui refresh_stats: 48 % of refreshes skipped then, against
# 0.4 % else). At 0.1 % a refresh is off by 0.02 ms, and nothing is skipped; 0.4 s take 7 min to
# correct. Errors of over a second at chronyd's start are still stepped (makestep), which leaves
# CLOCK_MONOTONIC alone.
limit_clock_slew() {
	local conf=/etc/chrony.conf line='maxslewrate 1000'
	installed chrony || return 0
	sudo grep -qxF "$line" "$conf" && return 0
	sudo sed -i '/^[[:space:]]*maxslewrate[[:space:]]/d' "$conf"
	printf '\n%s\n%s\n' \
		"# Correct the clock gently, see limit_clock_slew in the dotfiles." "$line" |
		sudo tee -a "$conf" >/dev/null
	sudo systemctl try-restart chronyd
}

# Shut down or reboot within about half a minute whatever hangs (it takes 4 s when nothing does).
# When the NVIDIA driver breaks, what uses the GPU (cardwired, nvidia-powerd, KWin) gets stuck in
# the kernel where no signal reaches it, and systemd waited out every stage of stopping each: 4 min
# for cardwired alone, then 90 s more before the power-off. So:
# - 15 s after it starts, systemd stops waiting for units and goes on to power off (its own
#   fallback, which it ships set to 30 min): it still ends every process, syncs and unmounts.
# - A unit without a timeout of its own has 10 s to stop, not 45 s: the power-off waits that long
#   twice for processes that outlive their signals.
limit_shutdown_time() {
	local target changed=
	write_root_file /etc/systemd/system.conf.d/50-fast-shutdown.conf <<EOF && changed=1
# A hung service can't hold up a shutdown, see limit_shutdown_time in the dotfiles.
[Manager]
DefaultTimeoutStopSec=10s
EOF
	for target in poweroff reboot halt kexec; do
		write_root_file /etc/systemd/system/$target.target.d/50-fast-shutdown.conf <<EOF && changed=1
# A hung service can't hold up a shutdown, see limit_shutdown_time in the dotfiles.
[Unit]
JobTimeoutSec=15s
EOF
	done
	[ -z "$changed" ] || sudo systemctl daemon-reload
}

# More inotify instances per user than the kernel's 128. Every program that watches files for
# changes takes one or more (VS Code alone about 40), so VS Code, a browser, Obsidian and KDE's
# services together run out: file watching then stops working, and KDE warns that the capacity is
# low. Watches, the other inotify limit, are plentiful.
raise_inotify_limit() {
	write_root_file /etc/sysctl.d/90-inotify-instances.conf <<'EOF' || return 0
# More inotify instances per user, see raise_inotify_limit in the dotfiles.
fs.inotify.max_user_instances = 1024
EOF
	sudo sysctl -q -p /etc/sysctl.d/90-inotify-instances.conf
}

# GRUB boots the kernel picked last in its menu, not the newest: kernel-install doesn't make new
# kernels the default, and remember-kernel.service saves the booted one as the default. The menu
# shows at every boot, so a new kernel can be picked there. A resume from hibernation still boots
# the kernel that made the image, see scripts/sleep-hooks/hibernate-image.
remember_kernel_choice() {
	installed grub2-tools || return 0
	grep -qx 'UPDATEDEFAULT=yes' /etc/sysconfig/kernel 2>/dev/null &&
		sudo sed -i 's/^UPDATEDEFAULT=yes$/UPDATEDEFAULT=no/' /etc/sysconfig/kernel
	# Fedora hides the menu after a good boot when this is set.
	sudo grub2-editenv - list 2>/dev/null | grep -q '^menu_auto_hide=' &&
		sudo grub2-editenv - unset menu_auto_hide
	install_command remember-kernel
	install_unit remember-kernel.service
	sudo systemctl enable --now remember-kernel
}

# Rebuild GRUB's menu from /etc/default/grub and /etc/grub.d.
rebuild_grub_menu() {
	sudo grub2-mkconfig -o /boot/grub2/grub.cfg >/dev/null 2>&1 ||
		failed "Could not rebuild GRUB's menu (grub2-mkconfig), see the full output."
}

# Set a key in /etc/default/grub. Returns 0 only if it changed.
set_grub_default() {
	local file=/etc/default/grub
	grep -qxF "$1=$2" "$file" && return 1
	if grep -q "^$1=" "$file"; then
		sudo sed -i "s|^$1=.*|$1=$2|" "$file"
	else
		echo "$1=$2" | sudo tee -a "$file" >/dev/null
	fi
}

# The display scale of the sharpest connected display, guessed from its dpi (its native mode and
# its width in its EDID): 1 per 144 dpi, near what KDE picks. For when KDE can't be asked.
dpi_scale() {
	local d cm px
	for d in /sys/class/drm/card*-*; do
		[ "$(cat "$d/status" 2>/dev/null)" = connected ] || continue
		# sysfs gives the EDID's file size as 0, so just read it.
		cm=$(od -An -tu1 -j21 -N1 "$d/edid" 2>/dev/null | tr -d ' ')
		px=$(head -n 1 "$d/modes" 2>/dev/null)
		[ -n "$cm" ] && [ "$cm" -gt 0 ] && [ -n "$px" ] && echo "${px%%x*} $cm"
	done | awk '{ s = $1 / ($2 / 2.54) / 144; if (s > max) max = s } END { print max + 0 }'
}

# The pixel size at which the terminal (kitty) draws its $1-point font: 4/3 px a point, times the
# display scale KDE uses (the largest, if displays differ), or one guessed from the dpi without a
# KDE session to ask. The scale is 1 at least: a low-dpi screen doesn't shrink the terminal's font.
boot_menu_font_size() {
	local scale
	scale=$(kscreen-doctor -j 2>/dev/null | python3 -I -c '
import json, sys
print(max(o["scale"] for o in json.load(sys.stdin)["outputs"] if o["enabled"]))' 2>/dev/null) ||
		scale=$(dpi_scale)
	awk -v pt="$1" -v s="$scale" 'BEGIN { if (s < 1) s = 1; print int(pt * 4 / 3 * s + 0.5) }'
}

# Draw GRUB's menu in the terminal's font (kitty's, from its config here) at the size the terminal
# shows it on screen (see boot_menu_font_size), in GRUB's own graphical terminal, which fills the
# screen at its native resolution. The firmware's text is tiny on a high-dpi screen, and on others
# it can be a small grid (80x25) in the middle of the screen, in the firmware's own font.
size_boot_menu_font() {
	installed grub2-tools || return 0
	local conf=$dotfiles/config/kitty/kitty.conf family pt size font ttf
	local dir=/boot/grub2/fonts changed=
	family=$(sed -n 's/^font_family[[:space:]]*family="\([^"]*\)".*/\1/p' "$conf")
	family=${family:-monospace}
	pt=$(awk '$1 == "font_size" { print $2 }' "$conf")
	size=$(boot_menu_font_size "${pt:-12}")
	font=$dir/dotfiles-${family//[^A-Za-z0-9]/}-$size.pf2
	if ! sudo test -s "$font"; then
		ttf=$(fc-match -f '%{file}' "$family:style=Regular")
		sudo rm -f "$dir"/dotfiles-*.pf2
		sudo mkdir -p "$dir"
		# Latin, arrows, and the box drawing of the menu's frame: the whole font is slow to load.
		if ! sudo grub2-mkfont -s "$size" -r 0x20-0x7E,0xA0-0xFF,0x2190-0x21FF,0x2500-0x259F \
			-o "$font" "$ttf"; then
			failed "Could not make GRUB's menu font from $ttf (grub2-mkfont)."
			return
		fi
	fi
	set_grub_default GRUB_FONT "$font" && changed=1
	set_grub_default GRUB_TERMINAL_OUTPUT '"gfxterm"' && changed=1
	[ -z "$changed" ] || rebuild_grub_menu
}

# Remove what earlier versions installed and newer ones replaced: udev rules for the USB wake
# sources, and the webcam guard under its first name.
remove_replaced_files() {
	if [ -e /etc/udev/rules.d/90-usb-wakeup.rules ]; then
		sudo rm -f /etc/udev/rules.d/90-usb-wakeup.rules
		sudo udevadm control --reload
	fi
	if [ -e /etc/systemd/system/c920-guard.service ]; then
		sudo systemctl disable --now c920-guard
		sudo rm -f /etc/systemd/system/c920-guard.service /usr/local/bin/c920-guard \
			/usr/lib/systemd/system-sleep/c920-guard
		sudo systemctl daemon-reload
	fi
}

# Whether a HID device's report descriptor still ends with the field that the accelerometer fix
# removes (see the program's motion_state_tail).
has_motion_state_field() {
	[[ $(od -An -tx1 -v "$1/report_descriptor" | tr -d ' \n') == *0a510415002501750895018102c0 ]]
}

# Since kernel 7.1 the accelerometer's readings are dropped, so the screen doesn't rotate: a
# HID-BPF program fixes its report descriptor, see scripts/hid-bpf/amd-sfh-accel.bpf.c. Built
# against the running kernel's types (CO-RE, so later kernels load it too), and loaded by udev at
# boot.
install_accelerometer_fix() {
	local src=$dotfiles/scripts/hid-bpf/amd-sfh-accel.bpf.c
	local obj=/etc/udev-hid-bpf/amd-sfh-accel.bpf.o
	local build dev attached=
	# Its source is kept next to it, to rebuild only when it changes.
	if [ ! -f "$obj" ] || ! sudo cmp -s "$src" "${obj%.o}.c"; then
		build=$(mktemp -d)
		if bpftool btf dump file /sys/kernel/btf/vmlinux format c >"$build/vmlinux.h" &&
			clang -O2 -g -target bpf -Wno-missing-declarations -I"$build" \
				-c "$src" -o "$build/fix.bpf.o"; then
			sudo install -Z -Dm644 "$build/fix.bpf.o" "$obj"
			sudo install -Z -Dm644 "$src" "${obj%.o}.c"
		else
			failed "Could not build the accelerometer fix, so the screen won't rotate."
		fi
		rm -rf "$build"
	fi
	install_udev_rule 99-hid-bpf-amd-sfh-accel.rules
	[ -f "$obj" ] || return 0
	# Fix the accelerometer now too. It comes back as a new IIO device, so restart
	# iio-sensor-proxy.
	for dev in /sys/bus/hid/devices/0020:1022:0001.*; do
		[ -e "$dev/report_descriptor" ] && has_motion_state_field "$dev" &&
			sudo udev-hid-bpf add "$dev" "$obj" && attached=1
	done
	[ -z "$attached" ] || sudo systemctl restart iio-sensor-proxy
}

# Replace a library with one built with a patch from scripts/patches, again whenever an update
# puts Fedora's back, see patch-library. It takes effect at the next login. The patches' settings
# are in System Settings > Danylo's Linux Tweaks, see config/tweaks. Args: what goes wrong without
# the patch, the patch, its package, the library.
patch_library() {
	"$dotfiles"/scripts/patching/patch-library --title "${current_step:-}" --impact "$@"
}

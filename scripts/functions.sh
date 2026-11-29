# shellcheck shell=bash
# shellcheck disable=SC2154 # $dotfiles is set by the sourcing script
#
# Helpers shared by provision and the scripts it runs. Source it, don't run it. Some read
# $dotfiles, which the sourcing script sets to the repo root.
#
# Author: Danylo Malyuta, 2026.

# --------------------------------------------------------------------------------------------------
# Messages and progress.
# --------------------------------------------------------------------------------------------------

# The messages of `note`, `failed` and `reboot_for` are listed to the user as sentences, each on its
# own: they start with a capital letter, which these functions make sure of.

# The title of a section of the output, in bold bright blue: what is being done, in plain words.
# Only for that. What happens in the section is printed as plain text under it, and what the user
# should know or do afterwards goes to `note`.
say() { printf '\e[1;94m== %s ==\e[0m\n' "$*"; }

# The title $* of a section, unless the running step printed that title already.
section() { [ "$*" = "${STEP_SHOWN:-}" ] || say "$*"; }

# A message for the user to know or act on once the script is done. provision lists these at the
# end, each once, from the file $NOTES, and so does its progress display. A script run on its own
# prints it at once.
note() {
	local message="$*"
	message=${message^}
	if [ -n "${NOTES:-}" ]; then
		grep -qxF -- "$message" "$NOTES" && return
		echo "$message" >>"$NOTES"
		[ -z "${PROVISION_STATUS:-}" ] || echo "note $message" >>"$PROVISION_STATUS"
	else
		echo "Note: $message"
	fi
}

# Report a failure, in bold red. provision also lists it at the end, from the file $FAILURES, and
# so does its progress display (scripts/tui.py) once it has cleared the output.
failed() {
	local message="$*"
	message=${message^}
	printf '\e[1;91m%s\e[0m\n' "$message" >&2
	[ -z "${FAILURES:-}" ] || echo "$message" >>"$FAILURES"
	[ -z "${PROVISION_STATUS:-}" ] || echo "failed $message" >>"$PROVISION_STATUS"
}

# Note that a reboot is needed to apply $*. provision lists these at the end, from the file
# $REBOOT_REASONS, and its progress display leaves them on screen. Scripts that call this exit with
# status 2.
reboot_for() {
	# shellcheck disable=SC2034 # read by the scripts that source this
	need_reboot=1
	local reason="$*"
	reason=${reason^}
	if [ -n "${REBOOT_REASONS:-}" ]; then
		echo "$reason" >>"$REBOOT_REASONS"
		[ -z "${PROVISION_STATUS:-}" ] || echo "reboot $reason" >>"$PROVISION_STATUS"
	else
		echo "Reboot needed: $reason"
	fi
}

# Start a step: `step [WEIGHT] "What it does"`, which moves provision's progress bar along.
# scripts/tui.py reads these lines from the scripts beforehand, in file order, so the description
# must be a literal string. WEIGHT is its rough share of the time, 1 by default.
step() {
	[[ $1 =~ ^[0-9]+$ ]] && shift
	# For a script of this step that titles its output the same, see patch_library.
	current_step=$*
	if [ -n "${PROVISION_STATUS:-}" ]; then
		echo "step $*" >>"$PROVISION_STATUS"
	else
		say "$*"
		export STEP_SHOWN=$*
	fi
}

# All steps are done: the progress bar fills.
steps_done() { [ -z "${PROVISION_STATUS:-}" ] || echo "done" >>"$PROVISION_STATUS"; }

# --------------------------------------------------------------------------------------------------
# What this machine is and has.
# --------------------------------------------------------------------------------------------------

installed() { rpm -q "$1" >/dev/null 2>&1; }

# Any machine with a battery.
is_laptop() { compgen -G '/sys/class/power_supply/BAT*' >/dev/null; }

# The one ASUS laptop model that the ASUS setup was made for: its fan curves, power limits and
# tablet-mode switch are specific to this board.
is_asus_laptop() { [ "$(cat /sys/class/dmi/id/board_name 2>/dev/null)" = HN7306WU ]; }

# A laptop that folds or detaches into a tablet (DMI chassis types 31 and 32).
is_convertible() { [[ $(cat /sys/class/dmi/id/chassis_type 2>/dev/null) == 3[12] ]]; }

# AMD's Sensor Fusion Hub, whose sensors are HID devices on its own bus (0x20).
has_amd_sfh() { compgen -G '/sys/bus/hid/devices/0020:1022:0001.*' >/dev/null; }

# An NVIDIA GPU. cardwire hides a blocked one from the PCI bus, but the driver still lists it.
has_nvidia() {
	lspci -d 10de: | grep -qE 'VGA|3D' || compgen -G '/proc/driver/nvidia/gpus/*' >/dev/null
}

# The repo's CoolerControl settings for this kind of machine, see scripts/configure_coolercontrol.
coolercontrol_settings() {
	echo "$dotfiles/config/coolercontrol/$(is_laptop && echo laptop || echo desktop)"
}

# The version of the installed NVIDIA driver, empty if none.
nvidia_version() { installed xorg-x11-drv-nvidia && rpm -q --qf '%{VERSION}' xorg-x11-drv-nvidia; }

secure_boot() { mokutil --sb-state 2>/dev/null | grep -q 'SecureBoot enabled'; }

# Whether the kernel allows hibernation. With Secure Boot on, Fedora's kernel locks itself down,
# and /sys/power/disk then reads "[disabled]".
can_hibernate() { [ -e /sys/power/disk ] && ! grep -q '\[disabled\]' /sys/power/disk; }

# An answer that provision remembered under key $1, empty if none. They are kept out of git, as
# some are private (project paths).
answer() {
	local -A answers=()
	# shellcheck source=/dev/null
	[ -f "$dotfiles/.provision_answers" ] && . "$dotfiles/.provision_answers"
	echo "${answers[$1]:-}"
}

# --------------------------------------------------------------------------------------------------
# Installing files.
# --------------------------------------------------------------------------------------------------

# Write stdin to a root-owned file. Returns 0 only if the content changed. -Z gives it the SELinux
# label for its path.
write_root_file() {
	local dest=$1 tmp
	tmp=$(mktemp)
	cat >"$tmp"
	if sudo cmp -s "$tmp" "$dest" 2>/dev/null; then
		rm -f "$tmp"
		return 1
	fi
	sudo install -Z -Dm644 "$tmp" "$dest"
	rm -f "$tmp"
}

# Install a file from scripts/. Returns 0 only if the content changed.
install_script_file() {
	local src=$dotfiles/scripts/$1 dest=$2 mode=${3:-644}
	sudo cmp -s "$src" "$dest" 2>/dev/null && return 1
	sudo install -Z -Dm "$mode" "$src" "$dest"
}

# Install scripts/bin/$1 as a command. Returns 0 only if it changed.
install_command() { install_script_file "bin/$1" "/usr/local/bin/$1" 755; }

# Install a script from scripts/ as a systemd sleep hook, run before and after each sleep. systemd
# only runs them from this folder.
install_sleep_hook() { install_script_file "$1" "/usr/lib/systemd/system-sleep/${1##*/}" 755; }

# Install the unit scripts/systemd/$1, and have systemd read it if it changed.
install_unit() {
	install_script_file "systemd/$1" "/etc/systemd/system/$1" && sudo systemctl daemon-reload
}

# Install the rules file scripts/udev/$1. If it changed, reload the rules, and with `udevadm
# trigger` options after the name, apply them to the devices already there.
install_udev_rule() {
	install_script_file "udev/$1" "/etc/udev/rules.d/$1" || return 0
	sudo udevadm control --reload
	[ $# -eq 1 ] || sudo udevadm trigger "${@:2}"
}

# Whether every initramfs but the rescue one has the file $1 (its path inside, without the
# leading /) with the content of the file $2. One may lack it after an interrupted rebuild.
initramfs_has() {
	local img
	for img in /boot/initramfs-*.img; do
		[[ $img == *rescue* ]] && continue
		sudo lsinitrd -f "$1" "$img" 2>/dev/null | sudo cmp -s - "$2" || return 1
	done
}

# Set a key in a .desktop file's [Desktop Entry] group, leaving its other groups alone.
set_desktop_key() {
	local file=$1 tmp sudo_cmd=()
	[ -f "$file" ] || return 0
	[ -w "$file" ] || sudo_cmd=(sudo)
	tmp=$(mktemp)
	# The first pass over the file finds whether the group has the key, the second sets it.
	key=$2 value=$3 awk '
		BEGIN { entry = ENVIRON["key"] "=" ENVIRON["value"] }
		/^\[/ { in_group = ($0 == "[Desktop Entry]") }
		{ is_key = in_group && index($0, ENVIRON["key"] "=") == 1 }
		NR == FNR { has_key = has_key || is_key; next }
		is_key { print entry; next }
		{ print }
		$0 == "[Desktop Entry]" && !has_key { print entry }
	' "$file" "$file" >"$tmp" && "${sudo_cmd[@]}" cp "$tmp" "$file"
	rm -f "$tmp"
}

# Write a KDE setting. --notify makes running programs reload it.
kconf() { kwriteconfig6 --notify "$@"; }

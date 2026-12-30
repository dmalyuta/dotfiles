# shellcheck shell=bash
# shellcheck disable=SC2034,SC2154 # shares variables with provision and its other libraries
#
# provision's configuration of apps and services: OpenRGB, OBS and its webcam microphone, the
# output of all Bluetooth headsets, Grafana, Syncthing, the pages at http://NAME.localhost,
# Flameshot and the system journal.

configure_openrgb() {
	sudo modprobe -a i2c-dev i2c-piix4
	printf 'i2c-dev\ni2c-piix4\n' | write_root_file /etc/modules-load.d/i2c.conf
	mkdir -p ~/.config/OpenRGB/profiles ~/.config/OpenRGB/plugins
	ln -sf "$dotfiles"/config/OpenRGB/{Configuration.json,OpenRGB.json} ~/.config/OpenRGB/
	ln -sf "$dotfiles"/config/OpenRGB/profiles/{blue.json,off.json} ~/.config/OpenRGB/profiles/
}

# The OBS profile and scene collection in config/obs.
obs_basic=~/.config/obs-studio/basic
configure_obs() {
	local d user_ini=~/.config/obs-studio/user.ini
	# Linked by directory, since OBS saves a file by renaming a new one over it. Existing ones are
	# kept as *.orig.
	mkdir -p "$obs_basic"
	for d in profiles scenes; do
		[ -d "$obs_basic/$d" ] && [ ! -L "$obs_basic/$d" ] && mv -T "$obs_basic/$d" "$obs_basic/$d.orig"
		ln -sfn "$dotfiles/config/obs/$d" "$obs_basic/$d"
	done
	# The repo has the recording paths under /home/user (the obs-profile git filter): make them
	# this user's.
	sed -i -E "s#=/home/user(/|\$)#=$HOME\\1#" "$dotfiles"/config/obs/profiles/desktop/basic.ini
	# Use that profile and scene collection, else OBS makes empty "Untitled" ones in the repo.
	# FirstRun skips the first-run auto-configuration wizard, which would overwrite the profile.
	kwriteconfig6 --file "$user_ini" --group General --key FirstRun true
	kwriteconfig6 --file "$user_ini" --group Basic --key Profile desktop
	kwriteconfig6 --file "$user_ini" --group Basic --key ProfileDir desktop
	kwriteconfig6 --file "$user_ini" --group Basic --key SceneCollection desktop_monitor
	kwriteconfig6 --file "$user_ini" --group Basic --key SceneCollectionFile desktop_monitor.json
}

# Print the USB webcam's microphone as "<USB vendor id> <product id> <PipeWire source>". udev
# marks a sound card as a webcam's when its USB device also has a video interface, and gives it the
# id that PipeWire names its sources by (with other characters turned into "_").
find_webcam_mic() {
	local card props id source
	for card in /sys/class/sound/card*; do
		props=$(udevadm info -q property "$card")
		grep -qx 'SOUND_FORM_FACTOR=webcam' <<<"$props" || continue
		id=$(sed -n 's/^ID_ID=//p' <<<"$props" | tr -c 'A-Za-z0-9_.\n-' _)
		source=$(pactl list short sources |
			awk -v prefix="alsa_input.$id." 'index($2, prefix) == 1 { print $2; exit }')
		[ -n "$source" ] || continue
		echo "$(sed -n 's/^ID_VENDOR_ID=//p' <<<"$props") $(sed -n 's/^ID_MODEL_ID=//p' <<<"$props")" \
			"$source"
		return
	done
	return 1
}

# An echo-cancelled webcam microphone for OBS, so calls played on the speakers don't leak into
# it, see config/obs/pipewire. And since that ties the speakers to the webcam's clock, a guard that
# replugs the webcam when its USB link fails, see scripts/bin/webcam-guard.
set_up_webcam_mic() {
	local vendor product mic new guard_changed=
	local conf=~/.config/pipewire/pipewire.conf.d/60-echo-cancel.conf
	read -r vendor product mic < <(find_webcam_mic)
	if [ -z "$mic" ]; then
		[ -e "$conf" ] ||
			note "No USB webcam found: plug it in and run this again for its echo-cancelled mic."
		return
	fi
	new=$(mktemp)
	sed "s|@WEBCAM_MIC@|$mic|" "$dotfiles"/config/obs/pipewire/60-echo-cancel.conf >"$new"
	if cmp -s "$new" "$conf"; then
		rm -f "$new"
	else
		mkdir -p "${conf%/*}"
		# Renamed over it rather than written into it: earlier versions linked it into the repo.
		mv -f "$new" "$conf"
		systemctl --user restart pipewire pipewire-pulse wireplumber
	fi
	# The level that the scene's filters are tuned for. PipeWire takes a moment to bring the
	# device back after a restart.
	for _ in {1..20}; do
		pactl set-source-volume "$mic" 80% 2>/dev/null && break
		sleep 0.5
	done

	printf 'vendor=%s\nproduct=%s\n' "$vendor" "$product" |
		write_root_file /etc/webcam-guard.conf && guard_changed=1
	install_unit webcam-guard.service
	install_sleep_hook bin/webcam-guard
	install_command webcam-guard && guard_changed=1
	[ -z "$guard_changed" ] || sudo systemctl try-restart webcam-guard
	sudo systemctl enable --now webcam-guard
}

# One output that plays on every Bluetooth headset that is connected, for two people to listen to
# the same thing, see config/pipewire/50-bluetooth-headsets.conf; and a headset that connects
# second starts at the volume of the first, see config/wireplumber. Linked to the repo's, and
# PipeWire started again when a link is new.
set_up_bluetooth_headsets() {
	local file dir changed=
	local -A into=(
		[pipewire/50-bluetooth-headsets.conf]=~/.config/pipewire/pipewire.conf.d
		[wireplumber/50-equal-bluetooth-volume.conf]=~/.config/wireplumber/wireplumber.conf.d
		[wireplumber/equal-bluetooth-volume.lua]=~/.local/share/wireplumber/scripts
	)
	for file in "${!into[@]}"; do
		dir=${into[$file]}
		[ "$(readlink "$dir/${file##*/}")" = "$dotfiles/config/$file" ] && continue
		mkdir -p "$dir"
		ln -sf "$dotfiles/config/$file" "$dir/"
		changed=1
	done
	[ -z "$changed" ] || systemctl --user restart pipewire pipewire-pulse wireplumber
}

# Grafana needs to read /home. Its plugins' sockets go in its private /tmp: its service puts them in
# /run/grafana, where Fedora's SELinux policy for it (grafana-selinux) lets it make files but not
# sockets, so every plugin failed to start with a denial.
#
# It listens on this machine only. By itself it listens on the whole network, where Fedora's
# firewall lets in every port from 1025, and its first login is admin/admin.
configure_grafana() {
	# Only Grafana may look into the home folder, not every account. Do NOT do this with -R.
	if setfacl -m u:grafana:rx "$HOME"; then
		chmod o-rwx "$HOME"
	else
		failed "Could not let Grafana, and only Grafana, read $HOME."
	fi
	if write_root_file /etc/systemd/system/grafana-server.service.d/override.conf <<'EOF'; then
[Service]
ProtectHome=false
Environment=PLUGIN_UNIX_SOCKET_DIR=/tmp
Environment=GF_SERVER_HTTP_ADDR=127.0.0.1
EOF
		sudo systemctl daemon-reload
		sudo systemctl try-restart grafana-server
	fi
}

# Syncthing, as a user service. Its web UI is on 127.0.0.1:8384, and also at
# http://syncthing.localhost, see set_up_gui_pages (Syncthing takes *.localhost as local, so its
# check against DNS rebinding stays on). Sets $syncthing_changed if this run set it up.
set_up_syncthing() {
	systemctl --user -q is-enabled syncthing.service 2>/dev/null || syncthing_changed=1
	systemctl --user enable --now syncthing.service
}

# The pages at http://NAME.localhost: those of the gui tools (bin/ui), the list of them at
# http://gui.localhost, and Syncthing's. A browser asks this machine's port 80 for them. There a
# loopback-only proxy listens, scripts/systemd/gui-proxy.*, and passes everything on to the user
# unit gui-router.socket (config/systemd-user), bin/ui/router.py: that tells the pages apart by
# name, and starts a tool when its page is asked for (gui@NAME.socket). Nothing of it runs while
# no page is used. Sets $gui_pages_changed if this run set any of it up.
set_up_gui_pages() {
	local b unit proxy_changed=
	mkdir -p ~/.config/systemd/user
	for unit in gui-router.socket gui-router.service gui@.socket gui@.service; do
		[ "$(readlink ~/.config/systemd/user/$unit)" = "$dotfiles/config/systemd-user/$unit" ] && continue
		ln -sf "$dotfiles/config/systemd-user/$unit" ~/.config/systemd/user/
		gui_pages_changed=1
	done
	systemctl --user daemon-reload
	systemctl --user enable -q --now gui-router.socket
	# The proxy was Syncthing's alone before, under another name: that one gives up the port.
	for unit in syncthing-gui-proxy.service syncthing-gui-proxy.socket; do
		[ -e /etc/systemd/system/$unit ] || continue
		sudo systemctl disable -q --now $unit 2>/dev/null
		sudo rm -f /etc/systemd/system/$unit
		proxy_changed=1
	done
	for unit in gui-proxy.socket gui-proxy.service; do
		install_script_file "systemd/$unit" "/etc/systemd/system/$unit" && proxy_changed=1
	done
	# SELinux lets the proxy use only a few ports: these booleans let it listen on 80 and connect
	# to the router's.
	for b in systemd_socket_proxyd_bind_any systemd_socket_proxyd_connect_any; do
		[ "$(getsebool "$b" 2>/dev/null)" = "$b --> on" ] ||
			{ sudo setsebool -P "$b" 1 && proxy_changed=1; }
	done
	if [ -n "$proxy_changed" ]; then
		sudo systemctl daemon-reload
		sudo systemctl stop gui-proxy.service 2>/dev/null
		sudo systemctl restart gui-proxy.socket
		gui_pages_changed=1
	fi
	sudo systemctl enable --now gui-proxy.socket
}

# Record how regularly the screen is refreshed, in the background, for gui refresh_stats to show:
# the user unit refresh-monitor.service (config/systemd-user) runs bin/ui/refresh_stats/collector.py
# with the probe of scripts/refresh-probe, built here. Restarted when either changed.
set_up_refresh_monitor() {
	local unit=refresh-monitor.service built
	if ! built=$("$dotfiles"/scripts/refresh-probe/build 2>&1); then
		failed "Could not build the screen refresh probe, so gui refresh_stats has nothing to show."
		echo "$built"
		return
	fi
	mkdir -p ~/.config/systemd/user
	if [ "$(readlink ~/.config/systemd/user/$unit)" != "$dotfiles/config/systemd-user/$unit" ]; then
		ln -sf "$dotfiles/config/systemd-user/$unit" ~/.config/systemd/user/
		systemctl --user daemon-reload
	fi
	systemctl --user enable -q $unit
	# With the collector it is running, if that is not the repo's any more.
	if [ -n "$built" ] || ! systemctl --user -q is-active $unit ||
		[ "$dotfiles"/bin/ui/refresh_stats/collector.py -nt ~/.cache/refresh_stats/started ]; then
		systemctl --user restart $unit
		mkdir -p ~/.cache/refresh_stats && touch ~/.cache/refresh_stats/started
	fi
}

# Flameshot's Wayland clipboard copy is lost outside Gnome, as the capture window closes too early,
# and under fractional scaling its capture overlay is resampled and blurry (the saved image is fine).
# Run it under XWayland instead, from autostart, D-Bus activation and KDE's launches of its desktop
# file (the Print shortcut), which run as app-org.flameshot.Flameshot@<id>.service. The desktop file
# itself keeps Exec=/usr/bin/flameshot, as KWin grants its screenshot interface by matching that.
# It must also not see a Wayland session: then it makes its capture window bypass the window manager,
# and KWin never gives such an X11 window the keyboard, so tool keys (A for arrow, T for text) die.
# Seen as X11, the window is managed, and scripts/patching/patch-flameshot lets KWin make it
# fullscreen. Screenshots still go through the portal (useX11LegacyScreenshot is off).
# Qt's own scaling is off too: at a fractional scale the window, in whole scaled pixels, ends a
# fraction of a pixel short of the screen, leaving a white line along the right and bottom edges.
# Flameshot sizes its buttons and text by the font, which follows the screen's DPI regardless.
configure_flameshot() {
	local autostart=~/.config/autostart/Flameshot.desktop
	if [ ! -f "$autostart" ]; then
		mkdir -p ~/.config/autostart
		cat >"$autostart" <<'EOF'
[Desktop Entry]
Name=flameshot
Icon=flameshot
Exec=flameshot
Terminal=false
Type=Application
X-GNOME-Autostart-enabled=true
EOF
	fi
	set_desktop_key "$autostart" Exec "env -u WAYLAND_DISPLAY XDG_SESSION_TYPE=x11 QT_QPA_PLATFORM=xcb QT_ENABLE_HIGHDPI_SCALING=0 flameshot"
	mkdir -p ~/.local/share/dbus-1/services
	cat >~/.local/share/dbus-1/services/org.flameshot.Flameshot.service <<'EOF'
[D-BUS Service]
Name=org.flameshot.Flameshot
Exec=/usr/bin/env -u WAYLAND_DISPLAY XDG_SESSION_TYPE=x11 QT_QPA_PLATFORM=xcb QT_ENABLE_HIGHDPI_SCALING=0 /usr/bin/flameshot
EOF
	mkdir -p ~/.config/systemd/user/app-org.flameshot.Flameshot@.service.d
	cat >~/.config/systemd/user/app-org.flameshot.Flameshot@.service.d/xcb.conf <<'EOF'
[Service]
Environment=QT_QPA_PLATFORM=xcb XDG_SESSION_TYPE=x11 QT_ENABLE_HIGHDPI_SCALING=0
UnsetEnvironment=WAYLAND_DISPLAY
EOF
	systemctl --user daemon-reload
}

# A bigger system journal than the default 50 MB.
set_journal_size() {
	if write_root_file /etc/systemd/journald.conf.d/99-size.conf <<'EOF'; then
[Journal]
SystemMaxUse=256M
EOF
		sudo systemctl restart systemd-journald
	fi
}

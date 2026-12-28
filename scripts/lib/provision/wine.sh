# shellcheck shell=bash
# shellcheck disable=SC2034,SC2154 # shares variables with provision and its other libraries
#
# provision's Wine setup, and PDF-XChange Editor and SumatraPDF in it.

# Fedora's wine-mono is broken (its libmono needs MinGW DLLs from a folder Wine never searches), so
# .NET programs fail with "Could not load Mono". Install WineHQ's build into the prefix instead: the
# version this Wine asks for, checked against the hashes Wine carries.
install_wine_mono() {
	local appwiz msi ver
	appwiz=$(rpm -ql wine-core | grep -m1 'x86_64-windows/appwiz\.cpl$')
	msi=$(strings -el "$appwiz" | grep -m1 -xE 'wine-mono-[0-9.]+-x86\.msi')
	ver=${msi#wine-mono-} && ver=${ver%-x86.msi}
	[ -n "$ver" ] || return
	grep -A3 '"DisplayName"="Wine Mono Runtime"' ~/.wine/system.reg |
		grep -q "\"DisplayVersion\"=\"$ver\"" && return
	if curl -fsSL -o "$msi" "https://dl.winehq.org/wine/wine-mono/$ver/$msi" &&
		strings -n 64 "$appwiz" | grep -qx "$(sha256sum "$msi" | cut -d' ' -f1)"; then
		wine msiexec /i "$msi" /qn
	else
		failed "Couldn't download or verify $msi: .NET programs in Wine won't run."
	fi
	rm -f "$msi"
}

# Set a value in Wine's registry, under HKEY_CURRENT_USER, unless it is already set: each run of
# wine is slow. Args: key (like 'Control Panel\Desktop'), name, type (REG_SZ or REG_DWORD), value.
wine_reg() {
	local key=$1 name=$2 type=$3 value=$4 line
	case $type in
	REG_SZ) line="\"$name\"=\"$value\"" ;;
	REG_DWORD) line=$(printf '"%s"=dword:%08x' "$name" "$value") ;;
	esac
	# user.reg has the key as "[Control Panel\\Desktop] <time>", followed by its values.
	header="[${key//\\/\\\\}] " awk '/^\[/ { in_key = index($0, ENVIRON["header"]) == 1 } in_key' \
		~/.wine/user.reg 2>/dev/null | grep -qxF "$line" ||
		wine reg add "HKCU\\$key" /v "$name" /t "$type" /d "$value" /f >/dev/null
}

configure_wine() {
	# Font smoothing: ClearType on a desktop's RGB LCD, grayscale on the laptop's OLED, whose
	# subpixels would give ClearType color fringes.
	local smoothing_type=2
	is_laptop && smoothing_type=1
	wine_reg 'Control Panel\Desktop' FontSmoothing REG_SZ 2
	wine_reg 'Control Panel\Desktop' FontSmoothingType REG_DWORD "$smoothing_type"
	wine_reg 'Control Panel\Desktop' FontSmoothingOrientation REG_DWORD 1
	wine_reg 'Control Panel\Desktop' FontSmoothingGamma REG_DWORD 1400

	# Turn off Wine's USB and HID passthrough, which PDF-XChange doesn't need: after a sleep or
	# undocking, they spin a core at 100% (wineusb's hotplug thread, winebus re-reading gone hidraw
	# nodes). Their Start value is ignored, so disable them as DLLs.
	wine_reg 'Software\Wine\DllOverrides' wineusb.sys REG_SZ ''
	wine_reg 'Software\Wine\DllOverrides' winebus.sys REG_SZ ''
}

# Keep Wine's "fixme:" chatter out of the journal. err: and warn: still log.
quiet_wine_logs() {
	local f
	mkdir -p ~/.config/environment.d
	cat >~/.config/environment.d/50-winedebug.conf <<'EOF'
# Wine's "fixme:" chatter floods the journal. err: and warn: still log.
WINEDEBUG=fixme-all
EOF
	# environment.d only applies to sessions started after it, so cover Wine's launchers too.
	while IFS= read -r -d '' f; do
		grep -q '^Exec=env .*wine' "$f" && ! grep -q WINEDEBUG "$f" &&
			sed -i 's|^Exec=env |Exec=env "WINEDEBUG=fixme-all" |' "$f"
	done < <(find ~/.local/share/applications -name '*.desktop' -print0 2>/dev/null)
}

# The scanners that Wine programs see, through bin/pdf-xchange-editor's SANE_CONFIG_DIR: only the
# network backend, see config/sane-wine/dll.conf. The Brother is listed by name, since the
# system's blacklist (name_brother_devices) hides it from that backend's discovery. While the
# printer is off, its entry stays as it is.
set_up_wine_scanners() {
	mkdir -p ~/.config/sane-wine
	ln -sf "$dotfiles"/config/sane-wine/dll.conf ~/.config/sane-wine/
	if [ -z "${want_brother:-}" ]; then
		rm -f ~/.config/sane-wine/airscan.conf
	elif [ -n "${brother_model:-}" ]; then
		cat >~/.config/sane-wine/airscan.conf <<EOF
[devices]
"Brother $brother_model" = http://$brother_host:80/eSCL/, eSCL
EOF
	fi
}

# PDF-XChange Editor, from its installer, which has no direct download link.
pdfx_dir=~/.wine/drive_c/"Program Files/PDF-XChange"
install_pdf_xchange() {
	while [ ! -f EditorV11.x64.msi ]; do
		echo "Download PDF-XChange Editor Plus 64-bit MSI installer from"
		echo "https://www.pdf-xchange.com/product/downloads into $downloads"
		read -p "Press ENTER to try again... " -r
	done
	wine msiexec /i EditorV11.x64.msi
}

# Our own launcher for PDF-XChange Editor, which runs the exe directly so its icon can be pinned,
# with Wine's hidden. It goes through bin/pdf-xchange-editor, which turns the files' paths into
# Windows ones.
add_pdf_xchange_launcher() {
	local f icon=application-pdf
	for f in ~/.local/share/icons/hicolor/48x48/apps/*_PXCEditor.0.png; do
		[ -e "$f" ] && icon=$(basename "$f" .png) && break
	done
	cat >~/.local/share/applications/pdf-xchange-editor.desktop <<EOF
[Desktop Entry]
Type=Application
Name=PDF-XChange Editor
GenericName=PDF Editor
Comment=View and edit PDF documents
Exec=$HOME/.bin/pdf-xchange-editor %F
Icon=$icon
Terminal=false
StartupNotify=true
StartupWMClass=pxceditor.exe
Categories=Office;Viewer;
MimeType=application/pdf;
EOF
	set_desktop_key ~/.local/share/applications/wine/Programs/PDF-XChange/"PDF-XChange Editor.desktop" \
		NoDisplay true
	update-desktop-database ~/.local/share/applications
	kbuildsycoca6 >/dev/null 2>&1
}

# SumatraPDF, a light PDF viewer that shows a file again as soon as it changes on disk. This is
# the release to have: change it here to upgrade, with the SHA-256 of its 64-bit portable zip
# (the site lists none, so this is the one of the download that was tried out).
#
# It has a Wine prefix of its own, for its looks: with tabs, Sumatra draws its title bar itself,
# in Windows' colours and with Windows' window buttons, and Wine draws the arrows of its menus in
# those colours too. So they are set to those of its dark theme, which a prefix can only have for
# all its programs, and PDF-XChange Editor is to stay as it is.
sumatra_version=3.6.1
sumatra_sha256=98b33a518d42986856d225064b0cd2d3643ecf78cbf84ab873d26cc51877a544
sumatra_prefix=~/.wine-sumatra
sumatra_dir=$sumatra_prefix/drive_c/"Program Files/SumatraPDF"

# What the prefix's registry is to have, as a file for regedit.
sumatra_registry() {
	local name dpi smoothing_type=2
	# The colours of Sumatra's theme "Dark from 3.5": its background, its text, and for edges.
	local bg='38 50 56' fg='186 201 208' edge='55 71 79'
	is_laptop && smoothing_type=1
	printf '%s\n\n' 'Windows Registry Editor Version 5.00' '[HKEY_CURRENT_USER\Control Panel\Colors]'
	for name in ActiveTitle GradientActiveTitle InactiveTitle GradientInactiveTitle ActiveBorder \
		InactiveBorder Menu MenuBar ButtonFace ButtonAlternateFace Scrollbar AppWorkSpace \
		Background InfoWindow HilightText; do
		echo "\"$name\"=\"$bg\""
	done
	# A menu's entry that is pointed at is in the text's colour, with the background's for text.
	for name in TitleText InactiveTitleText MenuText ButtonText WindowText InfoText Hilight \
		MenuHilight; do
		echo "\"$name\"=\"$fg\""
	done
	for name in ButtonHilight ButtonLight ButtonShadow ButtonDkShadow WindowFrame; do
		echo "\"$name\"=\"$edge\""
	done
	printf '%s\n' '"Window"="30 40 45"' '"GrayText"="110 125 132"' ''
	# Without Wine's light theme, whose window buttons are white boxes: the plain ones are flat
	# in these colours.
	printf '%s\n' '[HKEY_CURRENT_USER\Software\Microsoft\Windows\CurrentVersion\ThemeManager]' \
		'"ThemeActive"="0"' ''
	# As Windows 7, Sumatra draws its title bar itself, with its tabs, menu and window buttons in
	# it. As anything later it leaves that to the desktop window manager, which Wine has none of:
	# the title bar is a black band without buttons.
	printf '%s\n' '[HKEY_CURRENT_USER\Software\Wine\AppDefaults\SumatraPDF.exe]' \
		'"Version"="win7"' ''
	# Font smoothing as in configure_wine, and the main prefix's scale, if winecfg set one there.
	printf '%s\n' '[HKEY_CURRENT_USER\Control Panel\Desktop]' '"FontSmoothing"="2"' \
		"\"FontSmoothingType\"=dword:0000000$smoothing_type" \
		'"FontSmoothingOrientation"=dword:00000001' '"FontSmoothingGamma"=dword:00000578'
	dpi=$(awk '/^\[/ { in_key = index($0, "[Control Panel\\\\Desktop] ") == 1 }
		in_key && /^"LogPixels"=dword:/' ~/.wine/user.reg 2>/dev/null)
	[ -z "$dpi" ] || echo "$dpi"
}

install_sumatra() {
	local zip=SumatraPDF-$sumatra_version-64.zip settings registry
	# The prefix, without the questions about Mono and Gecko, and without launchers for Wine's
	# own programs. Sumatra needs none of what the main prefix gets.
	[ -f "$sumatra_prefix/system.reg" ] ||
		WINEPREFIX=$sumatra_prefix WINEDEBUG=-all \
			WINEDLLOVERRIDES="mscoree,mshtml=;winemenubuilder.exe=d" wineboot -u
	# Its registry, set again when what it is to have is another: each run of wine is slow.
	registry=$(sumatra_registry)
	if [ "$registry" != "$(cat "$sumatra_prefix/dotfiles.reg" 2>/dev/null)" ]; then
		echo "$registry" >"$sumatra_prefix/dotfiles.reg"
		WINEPREFIX=$sumatra_prefix WINEDEBUG=-all wine regedit "$sumatra_prefix/dotfiles.reg"
		WINEPREFIX=$sumatra_prefix wineserver -w
	fi
	[ "$(cat "$sumatra_dir/version" 2>/dev/null)" = "$sumatra_version" ] && return
	if curl -fsSL -o "$zip" "https://www.sumatrapdfreader.org/dl/rel/$sumatra_version/$zip" &&
		[ "$(sha256sum "$zip" | cut -d' ' -f1)" = "$sumatra_sha256" ]; then
		mkdir -p "$sumatra_dir"
		# The zip has only the program, which needs no installing. In Program Files it keeps its
		# settings in the user's AppData, as an installed one does.
		unzip -p "$zip" "SumatraPDF-$sumatra_version-64.exe" >"$sumatra_dir/SumatraPDF.exe" &&
			echo "$sumatra_version" >"$sumatra_dir/version"
	else
		failed "Couldn't download or verify $zip: SumatraPDF $sumatra_version isn't installed."
	fi
	rm -f "$zip"
	# No looking for updates: Sumatra would run its Windows installer. And the dark theme that
	# the prefix's colours are of. What the file doesn't say is as Sumatra has it by default,
	# like its tabs and showing a changed file again.
	settings=$sumatra_prefix/drive_c/users/$USER/AppData/Local/SumatraPDF/SumatraPDF-settings.txt
	[ -f "$settings" ] || {
		mkdir -p "${settings%/*}"
		printf '%s\n' "CheckForUpdates = false" "Theme = Dark from 3.5" >"$settings"
	}
}

# Our own launcher for SumatraPDF, so a PDF can be opened in it from the file manager's "Open
# With". It goes through bin/sumatra-pdf, which turns the files' paths into Windows ones.
add_sumatra_launcher() {
	local icons=~/.local/share/icons/hicolor/256x256/apps tmp
	# Its icon, from the program: the largest that it has.
	if [ "$sumatra_dir/SumatraPDF.exe" -nt "$icons/sumatrapdf.png" ]; then
		tmp=$(mktemp -d)
		wrestool -x -t 14 -o "$tmp" "$sumatra_dir/SumatraPDF.exe" 2>/dev/null
		icotool -x -o "$tmp" "$tmp"/*.ico 2>/dev/null
		mkdir -p "$icons"
		# shellcheck disable=SC2012 # icotool's own file names, no odd characters
		cp "$(ls -S "$tmp"/*.png | head -1)" "$icons/sumatrapdf.png"
		rm -rf "$tmp"
	fi
	cat >~/.local/share/applications/sumatra-pdf.desktop <<EOF
[Desktop Entry]
Type=Application
Name=SumatraPDF
GenericName=PDF Viewer
Comment=View PDF documents, shown again as they change
Exec=$HOME/.bin/sumatra-pdf %F
Icon=sumatrapdf
Terminal=false
StartupNotify=true
StartupWMClass=sumatrapdf.exe
Categories=Office;Viewer;
MimeType=application/pdf;
EOF
	update-desktop-database ~/.local/share/applications
	kbuildsycoca6 >/dev/null 2>&1
}

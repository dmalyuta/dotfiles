# shellcheck shell=bash
# shellcheck disable=SC2034,SC2154 # shares variables with provision and its other libraries
#
# provision's LLM tools: Claude, Grok Build, and Google Antigravity. Each has a desktop app (the
# GUI) and a tool for the terminal (the CLI), of which either or both are installed, as answered
# (see ask_llm_tools). All of it user-owned, under ~/.local, ~/.grok and ~/AppImages.

# A new directory for a big download, on disk: /tmp is in memory.
big_tmp() {
	mkdir -p ~/.cache/provision && mktemp -d -p ~/.cache/provision
}

# Gear Lever, the Flatpak app that keeps AppImages (in ~/AppImages, each with a launcher), by its
# command line.
gearlever() {
	flatpak run --command=gearlever it.mijorus.gearlever "$@"
}

# The path of the AppImage matching regex $1 that Gear Lever keeps. Empty if there is none, or no
# Gear Lever yet.
gearlever_appimage() {
	flatpak info it.mijorus.gearlever >/dev/null 2>&1 || return 0
	gearlever --list-installed 2>/dev/null | grep -iE "$1" | grep -oE '/.*[^ ]' | head -n 1
}

# --------------------------------------------------------------------------------------------------
# The question.
# --------------------------------------------------------------------------------------------------

# Question $2 about a tool with a GUI and a CLI: yes for both, no, "gui" or "cli" for that one only.
# Remembered under key $1 as y, n, gui or cli, like ask's answers: one of those is used without
# asking, unless with -u, when it is the default. Never answered, the default is no.
ask_gui_cli() {
	local key=$1 a last=${answers[$1]:-}
	[[ $last =~ ^(y|n|gui|cli)$ ]] || last=''
	[ -z "$ask_again" ] && [ -n "$last" ] && return
	local hint="[y/N/gui/cli]"
	case $last in
	y) hint="[Y/n/gui/cli]" ;;
	gui) hint="[y/n/GUI/cli]" ;;
	cli) hint="[y/n/gui/CLI]" ;;
	esac
	while true; do
		read -p "$2 $hint " -r a || exit
		a=${a,,}
		case ${a:-${last:-n}} in
		y | yes) a=y ;;
		n | no) a=n ;;
		gui | cli) a=${a:-$last} ;;
		*)
			echo "Answer y (both), n (neither), gui or cli."
			continue
			;;
		esac
		break
	done
	answers[$key]=$a
}

# Whether the answer to ask_gui_cli's question $1 has its part $2, gui or cli, installed.
wants_part() {
	[[ ${answers[$1]:-n} == y || ${answers[$1]:-n} == "$2" ]]
}

# Ask which LLM tools to install: for each, its GUI and CLI unless both are already installed. Sets
# the want_* of what to install.
ask_llm_tools() {
	if [ ! -x ~/.local/bin/claude-desktop ] || [ ! -x ~/.local/bin/claude ]; then
		ask_gui_cli claude \
			"Install Claude: Desktop app (gui) and Claude Code (cli)? Or only one of them."
		wants_part claude gui && want_claude_gui=1
		wants_part claude cli && want_claude_cli=1
	fi
	if [ -z "$(grok_appimage)" ] || [ ! -x ~/.local/bin/grok ]; then
		ask_gui_cli grok \
			"Install Grok Build: its app (gui) and grok (cli)? Or only one of them."
		wants_part grok gui && want_grok_gui=1
		wants_part grok cli && want_grok_cli=1
	fi
	if [ -z "$(antigravity_appimage)" ] || [ ! -x ~/.local/bin/agy ]; then
		ask_gui_cli antigravity \
			"Install Google Antigravity: its app (gui) and agy (cli)? Or only one of them."
		wants_part antigravity gui && want_antigravity_gui=1
		wants_part antigravity cli && want_antigravity_cli=1
	fi
	return 0
}

# --------------------------------------------------------------------------------------------------
# Claude.
# --------------------------------------------------------------------------------------------------

# Claude Desktop, via ajithakdev/claude-desktop-rpm: checks the helper against its release
# SHA256SUMS, which then verifies Anthropic's signed Debian repository and unpacks the official
# .deb into ~/.local (with a systemd user timer that keeps it updated).
install_claude_app() {
	local base=https://github.com/ajithakdev/claude-desktop-rpm/releases/latest/download tmp sum
	[ -x ~/.local/bin/claude-desktop ] && return
	tmp=$(big_tmp) || return
	if curl -fsSL -o "$tmp"/claude-desktop-rpm.sh "$base"/claude-desktop-rpm.sh &&
		curl -fsSL -o "$tmp"/SHA256SUMS "$base"/SHA256SUMS &&
		sum=$(awk '$2 == "claude-desktop-rpm.sh" {print $1; exit}' "$tmp"/SHA256SUMS) &&
		[[ $sum =~ ^[0-9a-f]{64}$ ]] &&
		sha256sum -c --quiet <<<"$sum  $tmp/claude-desktop-rpm.sh" &&
		chmod 755 "$tmp"/claude-desktop-rpm.sh &&
		"$tmp"/claude-desktop-rpm.sh install </dev/null &&
		[ -x ~/.local/bin/claude-desktop ]; then
		echo "Installed Claude Desktop."
	else
		failed "Could not install Claude Desktop."
	fi
	rm -rf "$tmp"
}

# Claude Code, by Anthropic's installer: to ~/.local/bin/claude, its versions in
# ~/.local/share/claude. It updates itself.
install_claude_cli() {
	[ -x ~/.local/bin/claude ] && return
	curl -fsSL https://claude.ai/install.sh | bash
	[ -x ~/.local/bin/claude ] || failed "Could not install Claude Code."
}

# --------------------------------------------------------------------------------------------------
# Grok Build.
# --------------------------------------------------------------------------------------------------

# The path of the Grok Build AppImage that Gear Lever keeps.
grok_appimage() {
	gearlever_appimage '^Grok Build'
}

# Grok Build's app: the AppImage from Cursor's download API (xAI ships Grok Build's desktop app as
# a Cursor AppImage), handed to Gear Lever, which moves it to ~/AppImages and makes its launcher.
# Gear Lever is one of packages.toml's Flatpak apps, installed before this. The app updates itself,
# so only where there is none.
install_grok_app() {
	local url tmp field='[[:space:]]*:[[:space:]]*"([^"]*)".*'
	[ -n "$(grok_appimage)" ] && return
	if ! flatpak info it.mijorus.gearlever >/dev/null 2>&1; then
		failed "Could not install the Grok Build app: Gear Lever, which keeps it, is not installed."
		return
	fi
	url=$(curl -fsSL "https://www.cursor.com/api/download?platform=linux-x64&releaseTrack=stable" |
		sed -nE "s/.*\"downloadUrl\"$field/\1/p" | head -n 1)
	if [[ $url != https://* ]]; then
		failed "Could not find the Grok Build AppImage on its download API, skipping it."
		return
	fi
	tmp=$(big_tmp) || return
	# --replace is what keeps the version out of the launcher's name, not only what it says. And
	# no questions (--yes), with nothing to read an answer from either.
	if curl -fL -o "$tmp"/GrokBuild.AppImage "$url" && chmod 755 "$tmp"/GrokBuild.AppImage &&
		gearlever --integrate "$tmp"/GrokBuild.AppImage --yes --replace </dev/null &&
		[ -n "$(grok_appimage)" ]; then
		echo "Installed the Grok Build app."
	else
		failed "Could not install the Grok Build app."
	fi
	rm -rf "$tmp"
}

# Grok Build CLI, by xAI's unified installer: binary in ~/.grok, symlinked to ~/.local/bin/grok.
# With ~/.local/bin on PATH so the installer skips editing ~/.bashrc. It updates itself.
install_grok_cli() {
	[ -x ~/.local/bin/grok ] && return
	mkdir -p ~/.local/bin
	curl -fsSL https://x.ai/cli/unified/install.sh | PATH="$HOME/.local/bin:$PATH" bash
	[ -x ~/.local/bin/grok ] || failed "Could not install Grok Build CLI."
}

# --------------------------------------------------------------------------------------------------
# Google Antigravity.
# --------------------------------------------------------------------------------------------------

# The path of the Antigravity AppImage that Gear Lever keeps.
antigravity_appimage() {
	gearlever_appimage '^Antigravity'
}

# Antigravity's app: the AppImage of its download page, handed to Gear Lever, which moves it to
# ~/AppImages and makes its launcher (with the arguments that the AppImage's own has, --no-sandbox
# among them). Gear Lever is one of packages.toml's Flatpak apps, installed before this. The app
# updates itself, so only where there is none. Google publishes no checksum of it: it is as good
# as the HTTPS download from Google's storage.
install_antigravity_app() {
	local url tmp
	[ -n "$(antigravity_appimage)" ] && return
	if ! flatpak info it.mijorus.gearlever >/dev/null 2>&1; then
		failed "Could not install the Antigravity app: Gear Lever, which keeps it, is not installed."
		return
	fi
	url=$(curl -fsSL https://antigravity.google/download |
		grep -oE 'https://[^"<> ]+/linux-x64/Antigravity\.AppImage' | head -n 1)
	if [ -z "$url" ]; then
		failed "Could not find the Antigravity AppImage on its download page, skipping it."
		return
	fi
	tmp=$(big_tmp) || return
	# --replace is what keeps the version out of the launcher's name, not only what it says. And
	# no questions (--yes), with nothing to read an answer from either.
	if curl -fL -o "$tmp"/Antigravity.AppImage "$url" && chmod 755 "$tmp"/Antigravity.AppImage &&
		gearlever --integrate "$tmp"/Antigravity.AppImage --yes --replace </dev/null &&
		[ -n "$(antigravity_appimage)" ]; then
		echo "Installed the Antigravity app."
	else
		failed "Could not install the Antigravity app."
	fi
	rm -rf "$tmp"
}

# Antigravity's CLI, agy, as Google's installer (https://antigravity.google/cli/install.sh) does
# it: the build that its release server's manifest names, checked against the manifest's SHA-512,
# to ~/.local/bin/agy. Without that installer's last step, `agy install`, which edits the shell's
# startup files: ~/.local/bin is on PATH already. Where the release server is, is read from the
# installer, so that it is found again if it moves. agy updates itself.
install_antigravity_cli() {
	local base manifest url sum version tmp field='[[:space:]]*:[[:space:]]*"([^"]*)".*'
	[ -x ~/.local/bin/agy ] && return
	base=$(curl -fsSL https://antigravity.google/cli/install.sh |
		sed -nE 's/^DOWNLOAD_BASE_URL="(https:[^"]+)"$/\1/p' | head -n 1)
	manifest=$(curl -fsSL "$base"/manifests/linux_amd64.json)
	url=$(sed -nE "s/.*\"url\"$field/\1/p" <<<"$manifest")
	sum=$(sed -nE "s/.*\"sha512\"$field/\1/p" <<<"$manifest")
	version=$(sed -nE "s/.*\"version\"$field/\1/p" <<<"$manifest")
	if [ -z "$base" ] || [[ $url != https://* ]] || [[ ! $sum =~ ^[0-9a-f]{128}$ ]]; then
		failed "Could not find the newest Antigravity CLI, skipping it."
		return
	fi
	tmp=$(big_tmp) || return
	# The build is an archive with the binary in it, as `antigravity`, or the binary itself.
	if curl -fL -o "$tmp"/agy "$url" && sha512sum -c --quiet <<<"$sum  $tmp/agy" &&
		{ [[ $url != *.tar.gz* ]] ||
			{ mv "$tmp"/agy "$tmp"/agy.tar.gz && tar -xzf "$tmp"/agy.tar.gz -C "$tmp" antigravity &&
				mv "$tmp"/antigravity "$tmp"/agy; }; } &&
		install -Dm 755 "$tmp"/agy ~/.local/bin/agy; then
		echo "Installed the Antigravity CLI $version."
	else
		failed "Could not install the Antigravity CLI."
	fi
	rm -rf "$tmp"
}

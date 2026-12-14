# shellcheck shell=bash
# shellcheck disable=SC2154 # shares variables with provision and its other libraries
#
# provision's apps from upstream rather than from a package repository, most installed to
# ~/.local.

# Download $1 to $2 with mode $3 (default 644), replacing $2 only once the download is complete.
fetch() {
	local tmp rc
	tmp=$(mktemp)
	curl -fsSL "$1" -o "$tmp" && install -Dm "${3:-644}" "$tmp" "$2"
	rc=$?
	rm -f "$tmp"
	return $rc
}

# The tag of the latest release of GitHub project $1 (owner/name), from where its "latest" page
# redirects to.
latest_release_tag() {
	local url
	url=$(curl -fsSLI -o /dev/null -w '%{url_effective}' "https://github.com/$1/releases/latest")
	echo "${url##*/}"
}

# Download URLs of the assets matching regex $2 in the latest release of OpenRGB's repo $1.
openrgb_release_assets() {
	curl -fsSL "https://codeberg.org/api/v1/repos/OpenRGB/$1/releases/latest" |
		grep -oE '"browser_download_url":"[^"]+"' | cut -d'"' -f4 | grep -E "$2"
}

# OpenRGB from its latest upstream release, with its own hidapi-hotplug library, in place of
# Fedora's older packages, which can't read the profiles in config/OpenRGB and are only the
# fallback. A Fedora upgrade puts Fedora's back, which the next run swaps out again.
install_openrgb() {
	local dir url hidapi_url ver have hidapi_rpm actions
	dir=$(mktemp -d)
	# An .rpm per Fedora version, like openrgb_1.1_x86_64_f44_8e16de2.rpm: take this version's, or
	# the latest one before it.
	url=$(openrgb_release_assets OpenRGB '_x86_64_f[0-9]+_[0-9a-f]+\.rpm$' |
		awk -v fedora="$fedora" 'match($0, /_f[0-9]+_[0-9a-f]+\.rpm$/) {
			f = substr($0, RSTART + 2) + 0
			if (f <= fedora && f > best) { best = f; url = $0 }
		} END { print url }')
	hidapi_url=$(openrgb_release_assets hidapi-hotplug '/hidapi-hotplug-[0-9][^/]*\.x86_64\.rpm$' |
		head -n 1)
	# The file is named for version 1.1, say, and the package inside is 1.1.0. hidapi-hotplug's
	# file is named for its exact package.
	ver=$(sed -nE 's|.*/openrgb_([0-9.]+)_.*|\1|p' <<<"$url")
	have=$(rpm -q --qf '%{VERSION}' openrgb 2>/dev/null)
	hidapi_rpm=${hidapi_url##*/}
	actions=(--action=install "$dir"/{openrgb,hidapi-hotplug}.rpm)
	installed openrgb-udev-rules && actions+=(--action=remove openrgb-udev-rules)
	if [ -n "$ver" ] && { [ "$have" = "$ver" ] || [ "$have" = "$ver.0" ]; } &&
		installed "${hidapi_rpm%.x86_64.rpm}" && ! installed openrgb-udev-rules; then
		: # Up to date.
	elif [ -n "$url" ] && [ -n "$hidapi_url" ] &&
		curl -fsSL -o "$dir"/openrgb.rpm "$url" &&
		curl -fsSL -o "$dir"/hidapi-hotplug.rpm "$hidapi_url" &&
		sudo dnf "do" -y --skip-unavailable "${actions[@]}"; then
		echo "Installed OpenRGB $(rpm -q --qf '%{VERSION}' openrgb) from upstream."
	else
		failed "Could not install upstream OpenRGB, falling back to Fedora's older one."
		installed openrgb || sudo dnf install -y openrgb
	fi
	rm -rf "$dir"
}

# Flameshot from the .rpm in its latest GitHub release, when that is newer than the installed one
# (Fedora's lags behind). The release has an .rpm per Fedora version, zipped with its checksum, like
# flameshot-v15.0.0+git0.f4f2e4e-artifact-fedora-44-x86_64.zip: take this version's, or the latest
# one before it, as a new Fedora comes out before Flameshot builds for it. Re-running this upgrades
# it; a Fedora upgrade may put Fedora's back, which the next run swaps out again.
install_flameshot() {
	local dir url ver have rpm
	url=$(curl -fsSL https://api.github.com/repos/flameshot-org/flameshot/releases/latest |
		grep -oE '"browser_download_url": *"[^"]+-artifact-fedora-[0-9]+-x86_64\.zip"' |
		cut -d'"' -f4 | awk -v fedora="$fedora" 'match($0, /-fedora-[0-9]+-/) {
			f = substr($0, RSTART + 8) + 0
			if (f <= fedora && f > best) { best = f; url = $0 }
		} END { print url }')
	ver=$(sed -nE 's|.*/download/v([0-9][0-9.]*)/.*|\1|p' <<<"$url")
	have=$(rpm -q --qf '%{VERSION}' flameshot 2>/dev/null)
	if [ -z "$ver" ]; then
		failed "Could not find the latest Flameshot release, keeping Fedora's."
		return
	fi
	# Up to date, or Fedora's is as new.
	[ "$(printf '%s\n' "$ver" "$have" | sort -V | tail -n 1)" = "$have" ] && return
	dir=$(mktemp -d)
	if curl -fsSL -o "$dir"/flameshot.zip "$url" &&
		curl -fsSL -o "$dir"/flameshot.zip.sha256sum "$url.sha256sum" &&
		(cd "$dir" && sha256sum -c --quiet <<<"$(cut -d' ' -f1 flameshot.zip.sha256sum)  flameshot.zip") &&
		unzip -q -j -o "$dir"/flameshot.zip '*.rpm' -d "$dir" &&
		rpm=$(echo "$dir"/flameshot-*.rpm) && [ -f "$rpm" ] &&
		sudo dnf install -y "$rpm"; then
		echo "Installed Flameshot $(rpm -q --qf '%{VERSION}' flameshot) from upstream."
	else
		failed "Could not install upstream Flameshot $ver, keeping Fedora's${have:+ $have}."
	fi
	rm -rf "$dir"
}

# Superluminal: a plain tarball, unpacked user-owned so its updater can write.
superluminal_dir=~/.local/superluminal
install_superluminal() {
	local url
	url=$(curl -fsSL https://superluminal.eu/download/ |
		grep -oE 'https://[^"]*/SuperluminalLinux-[^"]*\.tar\.gz' | head -n 1)
	if [ -z "$url" ]; then
		failed "Could not find the Superluminal download link, skipping it."
		return
	fi
	mkdir -p "$superluminal_dir" ~/.local/share/icons/hicolor/scalable/apps
	# Entries are ./Superluminal/..., so strip both components.
	curl -fsSL "$url" | tar xz -C "$superluminal_dir" --strip-components=2
	cp "$superluminal_dir"/Documentation/Superluminal/assets/img/logo.svg \
		~/.local/share/icons/hicolor/scalable/apps/superluminal.svg
	ln -sf "$superluminal_dir"/Superluminal ~/.local/bin/superluminal
	cat >~/.local/share/applications/superluminal.desktop <<EOF
[Desktop Entry]
Type=Application
Name=Superluminal
Comment=CPU profiler
Exec=$superluminal_dir/Superluminal
Icon=superluminal
Terminal=false
Categories=Development;Profiling;
EOF
}

# MATLAB, installed by MathWorks' package manager, mpm, user-owned so that toolboxes can be added
# without sudo. Which release and which toolboxes is in packages.toml's [matlab] table. Each release is in a folder of its own, ~/.local/matlab/R2026b, as mpm can't change
# the release of an installed one: an upgrade installs the new release next to the old one, which
# is removed once the new one is in. mpm needs no MathWorks account: MATLAB asks to sign in to one
# with a license when it first starts, and again after an upgrade.
matlab_root=~/.local/matlab
matlab_input_files=mathworks-ref-arch/matlab-dockerfile/contents/mpm-input-files

# Set the release to have, $matlab_install, and its toolboxes, $matlab_toolboxes, from
# packages.toml's [matlab] table.
read_matlab_table() {
	local list
	list=$(/usr/bin/python3 -I "$dotfiles"/scripts/lib/provision/packages.py \
		"$packages_toml" matlab) || exit
	read -r matlab_install list <<<"$list"
	read -ra matlab_toolboxes <<<"$list"
}

# The release of the installed MATLAB, like R2026b: the newest, should there be two. Empty if
# there is none.
matlab_release() {
	local dir
	for dir in "$matlab_root"/R20[0-9][0-9][ab]; do
		[ -x "$dir"/bin/matlab ] && echo "${dir##*/}"
	done | sort | tail -n 1
}

# The newest MATLAB release, from the releases that MathWorks publishes mpm's input files for.
# Empty if offline.
newest_matlab_release() {
	curl -fsSL -m 15 "https://api.github.com/repos/$matlab_input_files" 2>/dev/null |
		grep -oE '"name": *"R20[0-9]{2}[ab]"' | grep -oE 'R20[0-9]{2}[ab]' | sort | tail -n 1
}

# Install MATLAB release $matlab_install with $matlab_toolboxes (see read_matlab_table), or add the
# toolboxes that the installed one lacks: mpm skips what is there, and is only run when the
# toolboxes listed aren't the ones it last installed. With it in, the other releases are removed:
# that is how a change of the release in packages.toml upgrades. An update of a release, like
# R2026bU1, is only gone by for a new install: mpm can't update an installed one.
install_matlab() {
	local release=${matlab_install%U*} dir stamp products tmp fresh='' old
	dir=$matlab_root/$release
	stamp=$dir/.provision_products
	products=(MATLAB "${matlab_toolboxes[@]}")
	if [ ! -x "$dir"/bin/matlab ] || [ "$(cat "$stamp" 2>/dev/null)" != "${products[*]}" ]; then
		[ -e "$dir" ] || fresh=1
		tmp=$(mktemp -d)
		# Always the latest mpm, as MathWorks says to.
		if fetch https://www.mathworks.com/mpm/glnxa64/mpm "$tmp"/mpm 755 &&
			"$tmp"/mpm install --release="$matlab_install" --destination="$dir" \
				--products "${products[@]}"; then
			echo "${products[*]}" >"$stamp"
		else
			failed "Could not install MATLAB $release (${products[*]}), see /tmp/mathworks_$USER.log."
			# Not half of a new release, which would count as installed.
			[ -z "$fresh" ] || rm -rf "$dir"
		fi
		rm -rf "$tmp"
	fi
	[ -x "$dir"/bin/matlab ] || return
	# The libcrypt.so.1 that many of MATLAB's libraries load, Simulink's among them, and that
	# Fedora has left out since it moved on to libcrypt.so.2.
	installed libxcrypt-compat || sudo dnf install -y libxcrypt-compat
	for old in "$matlab_root"/R20[0-9][0-9][ab]; do
		[ "$old" = "$dir" ] || [ ! -d "$old" ] || rm -rf "$old"
	done
	# Started through a launcher of ours, which keeps the desktop's colors out of it. Simulink's
	# windows are made with MATLAB's own Qt, which in a Plasma session takes its colors from
	# kdeglobals: with a dark color scheme, dark panels and white text among Simulink's light
	# ones. With the generic theme it has Qt's own light colors. Not written through the link to
	# MATLAB's script that an earlier version put there.
	rm -f ~/.local/bin/matlab
	cat >~/.local/bin/matlab <<EOF
#!/bin/sh
QT_QPA_PLATFORMTHEME=generic exec "$dir/bin/matlab" "\$@"
EOF
	chmod 755 ~/.local/bin/matlab
	cat >~/.local/share/applications/matlab.desktop <<EOF
[Desktop Entry]
Type=Application
Name=MATLAB
Comment=Numerical computing
Exec=$HOME/.local/bin/matlab -desktop
Icon=$dir/bin/glnxa64/cef_resources/matlab_icon.png
Terminal=false
Categories=Development;Science;Math;
EOF
	[ -e "$dir"/licenses/license_info.xml ] || compgen -G "$dir/licenses/*.lic" >/dev/null ||
		compgen -G "$HOME/.matlab/${release}_licenses/*" >/dev/null ||
		note "MATLAB $release is installed without a license: start it and sign in to your MathWorks account."
}

# Oh My Posh, which updates itself with `oh-my-posh upgrade`.
install_oh_my_posh() {
	[ -x ~/.local/bin/oh-my-posh ] ||
		fetch https://github.com/JanDeDobbeleer/oh-my-posh/releases/latest/download/posh-linux-amd64 \
			~/.local/bin/oh-my-posh 755
}

# Bazelisk, which runs the Bazel version that a project asks for. Also as `bazel`.
install_bazelisk() {
	[ -x ~/.local/bin/bazelisk ] && return
	fetch https://github.com/bazelbuild/bazelisk/releases/latest/download/bazelisk-linux-amd64 \
		~/.local/bin/bazelisk 755 && ln -sf bazelisk ~/.local/bin/bazel
}

install_sn_pro_font() {
	local dir=~/.local/share/fonts/SN-Pro
	compgen -G "$dir/*.otf" >/dev/null && return
	mkdir -p "$dir"
	curl -fsSL -o sn-pro.zip https://github.com/supernotes/sn-pro/releases/latest/download/SN-Pro.zip &&
		unzip -q -j -o sn-pro.zip '*.otf' -d "$dir" && fc-cache -f "$dir"
	rm -f sn-pro.zip
}

# PureRef, from the .rpm on its pay-what-you-want download page, which has no direct link.
install_pureref() {
	local rpm
	# shellcheck disable=SC2012 # ls -t picks the newest download
	until rpm=$(ls -t ./*[Pp]ure[Rr]ef*.rpm 2>/dev/null | head -n 1) && [ -n "$rpm" ]; do
		echo "Download PureRef's Linux .rpm from https://www.pureref.com/download.php into $downloads"
		read -p "Press ENTER to try again... " -r
	done
	sudo dnf install -y "$rpm" || failed "Could not install $rpm."
}

# PdfCraft, from the .rpm in its latest GitHub release. Re-running this upgrades it.
install_pdfcraft() {
	local tag ver
	tag=$(latest_release_tag storytold/pdfcraft)
	ver=${tag#v}
	if [[ ! $ver =~ ^[0-9][0-9.]*$ ]]; then
		failed "Could not find the latest PdfCraft release, skipping it."
	elif [ "$(rpm -q --qf '%{VERSION}' pdfcraft 2>/dev/null)" != "$ver" ]; then
		sudo dnf install -y "https://github.com/storytold/pdfcraft/releases/download/$tag/pdfcraft-$ver-linux-x86_64.rpm" ||
			failed "Could not install PdfCraft."
	fi
}

# RAD Debugger, built from its latest release, like the AUR package does.
build_rad_debugger() {
	local src
	src=$(mktemp -d)
	if git -c advice.detachedHead=false clone -q --depth 1 \
		-b "$(latest_release_tag EpicGames/raddebugger)" \
		https://github.com/EpicGames/raddebugger.git "$src" &&
		(cd "$src" && ./build.sh clang release meta raddbg radbin radlink); then
		install -Dm755 "$src"/build/{raddbg,radbin,radlink} -t ~/.local/bin
		install -Dm644 "$src"/data/logo.png ~/.local/share/raddbg/logo.png
		cat >~/.local/share/applications/raddbg.desktop <<EOF
[Desktop Entry]
Type=Application
Name=RAD Debugger
Comment=Native graphical debugger
Exec=$HOME/.local/bin/raddbg
Icon=$HOME/.local/share/raddbg/logo.png
Terminal=false
Categories=Development;Debugger;
EOF
	else
		failed "Could not build RAD Debugger, see the full output."
	fi
	rm -rf "$src"
}

# Anaconda, in batch mode, which accepts the license and doesn't touch ~/.bashrc: .local.bashrc
# sets conda up instead, since `conda init`'s block delays every prompt by ~1 s.
install_anaconda() {
	if [ ! -d ~/anaconda3 ]; then
		curl -fL -o anaconda.sh \
			"https://repo.anaconda.com/archive/Anaconda3-2026.07-1-Linux-x86_64.sh" &&
			bash anaconda.sh -b -p ~/anaconda3
		rm -f anaconda.sh
	fi
	# Remove that block if an earlier install added it.
	sed -i '/^# >>> conda initialize >>>$/,/^# <<< conda initialize <<<$/d' ~/.bashrc
}

# Julia, by juliaup, which the Julia project installs it with: juliaup in ~/.juliaup, the Julia
# versions it fetches and their packages in ~/.julia. It doesn't touch the shell's startup files:
# julia and juliaup are linked into ~/.local/bin instead. Julia is updated at each run (as by
# `juliaup update`), and the packages of packages.toml's [julia] table that its default environment
# lacks are added: all of them after an update to a new minor version, whose environment is new.
# So are the dotfiles' own packages (config/julia/, whose `install` does it and says how):
# ControlPlots, whose control_plots(G) sends a transfer function to the page of
# `gui control_plots`.
install_julia() {
	local list
	if [ ! -x ~/.juliaup/bin/juliaup ]; then
		curl -fsSL https://install.julialang.org | sh -s -- --yes --add-to-path no
	fi
	if [ ! -x ~/.juliaup/bin/juliaup ]; then
		failed "Could not install Julia."
		return
	fi
	ln -sf ~/.juliaup/bin/{julia,juliaup} ~/.local/bin/
	# What juliaup says, as it says it (with its progress bars), but not that it checked for new
	# versions and had nothing to tidy up, which it says every time.
	/usr/bin/python3 -I "$dotfiles"/scripts/lib/provision/drop-lines.py \
		'Checking for new Julia versions' 'Tidyup No unused Julia installations to clean up.' \
		-- juliaup update </dev/null || failed "Could not update Julia."
	list=$(/usr/bin/python3 -I "$dotfiles"/scripts/lib/provision/packages.py \
		"$packages_toml" julia) || exit
	# shellcheck disable=SC2086 # the names, one argument each
	julia --startup-file=no -e 'using Pkg
		want = setdiff(ARGS, keys(Pkg.project().dependencies))
		isempty(want) || Pkg.add(want)' $list </dev/null ||
		failed "Could not add the Julia packages ($list)."
	"$dotfiles"/config/julia/install </dev/null ||
		failed "Could not add the Julia package ControlPlots, so control_plots(G) is not there for gui control_plots."
}

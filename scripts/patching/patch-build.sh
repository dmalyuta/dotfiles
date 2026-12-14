# shellcheck shell=bash
# shellcheck disable=SC2154 # $patch_file, $cache and $log are set by the sourcing script
#
# Shared by the scripts of this folder: getting Fedora's source of an installed
# package, applying a patch to it, and reporting a patch that needs fixing. Source it after
# functions.sh. It reads the sourcing script's $patch_file, $cache (the build's folder) and $log,
# and $patch_files, if the build has several patches (applied one at a time, as $patch_file).
#
# Author: Danylo Malyuta, 2026.

# The patches themselves, one .patch file each.
patches_dir=$(cd "$(dirname "${BASH_SOURCE[0]}")/../patches" && pwd)

# Build with the system's tools and libraries only, as Fedora's own builds do: nothing under $HOME
# on PATH, and none of the variables that point compilers, CMake, pkg-config or Python elsewhere.
# CMake looks for packages and libraries next to each folder on PATH, so ~/anaconda3/bin (see
# home/.local.bashrc) had it find Anaconda's Qt, wayland-scanner and gettext, and the link failed.
system_build_env() {
	local dirs dir path=''
	IFS=: read -ra dirs <<<"$PATH"
	for dir in "${dirs[@]}"; do
		[[ $dir == /* && $dir != "$HOME" && $dir != "$HOME"/* ]] && path+=${path:+:}$dir
	done
	# Compiled through ccache, which hands back what it compiled before from the same source and
	# flags: a release of the same version, a patch changed, a build tried again.
	[ -d /usr/lib64/ccache ] && [[ :$path: != *:/usr/lib64/ccache:* ]] && path=/usr/lib64/ccache:$path
	export PATH=$path
	unset CMAKE_PREFIX_PATH CMAKE_LIBRARY_PATH CMAKE_INCLUDE_PATH CMAKE_PROGRAM_PATH PKG_CONFIG_PATH \
		LD_LIBRARY_PATH LIBRARY_PATH CPATH C_INCLUDE_PATH CPLUS_INCLUDE_PATH PYTHONPATH PYTHONHOME \
		CONDA_PREFIX CONDA_DEFAULT_ENV
}
system_build_env

# ccache's own cache for these builds, so that other work doesn't push them out of the shared one
# (a build of KWin fills a few GB). A build's folder is not part of what ccache compares, nor the
# paths under $CCACHE_BASEDIR, which are made relative: the same source compiled in another folder
# (another release, another temporary folder) is found again. The folder it was first compiled in
# shows only in the debug info, if kept. patch-library sets $CCACHE_BASEDIR to where it keeps its
# sources.
export CCACHE_DIR=~/.cache/patched-libraries/.ccache CCACHE_MAXSIZE=20G CCACHE_NOHASHDIR=1
export CCACHE_BASEDIR=${CCACHE_BASEDIR:-/var/tmp}

# Builds stay out of the way of whatever else the computer is doing. They run two jobs short of
# the CPU count ($build_jobs, which rpmbuild takes from RPM_BUILD_NCPUS), and at the lowest
# priority, see low_priority.
build_jobs=$(nproc)
build_jobs=$((build_jobs > 2 ? build_jobs - 2 : 1))
export RPM_BUILD_NCPUS=$build_jobs

# Run a command (not a function) at the lowest priority for the CPU and the disk. In a systemd
# scope of its own where there is one: a desktop's apps each have a control group with an equal
# share of the CPU, within which a nice value changes nothing between two apps, so it is the
# build's group that gets to run only when the CPU is otherwise idle.
low_priority() {
	local run=(nice -n 19 ionice -c 3)
	local scope=(systemd-run --user --scope --quiet --collect -p CPUWeight=idle -p IOWeight=1)
	if [ -z "${low_priority_scope:-}" ]; then
		low_priority_scope=no
		"${scope[@]}" true >/dev/null 2>&1 && low_priority_scope=yes
	fi
	[ "$low_priority_scope" = no ] || run=("${scope[@]}" "${run[@]}")
	"${run[@]}" "$@"
}

# What every patch script prints, so they read alike: under one title that says what is patched,
# what is built with which patches, how long compiling took (progress_done), and what got installed.
# Args: what is built, with its version.
say_building() {
	local names=("${patch_files[@]:-$patch_file}")
	names=("${names[@]##*/}")
	local list
	printf -v list '%s, ' "${names[@]}"
	echo "Building $1 with ${list%, } (log: ${log/#$HOME/\~})."
}

# Download source package $1 into folder $2 and print its path. Only from Fedora's source repos, and
# without input: dnf would otherwise ask to import other repos' keys, a question hidden in the log.
#
# $1 is an installed package, with or without its version. It is asked for as the source package
# that rpm says it was built from, like wine-11.21-1.fc45.src for wine-core: with just the source
# repos on, dnf can't tell which source a package like wine-core, named unlike it, comes from.
download_source_rpm() {
	local src
	src=$(rpm -q --qf '%{SOURCERPM}\n' "$1" 2>/dev/null | head -n 1)
	[[ $src == *.src.rpm ]] && src=${src%.rpm} || src=$1
	dnf download -q --repo=fedora-source --repo=updates-source --source --destdir "$2" "$src" \
		</dev/null >>"$log" 2>&1 || return
	compgen -G "$2/*.src.rpm" | head -n 1
}

# A progress bar for a build that writes to $log, drawn over one line of the terminal from
# progress_start until progress_stop or progress_done, with the time taken so far. How far along
# the build is comes from the log: the "[ 42%]" that CMake's builds print, the "[12/284]" of
# Meson's, or, for a build that prints neither, the lines logged since the start out of $1 of them
# (pass the count of `make -n`). Without a terminal there is no bar, just a line saying to wait.
progress_pid='' progress_t0=''
progress_start() {
	local total=${1:-} from from_byte pct best=0
	if [ ! -t 1 ]; then
		[ -n "$progress_t0" ] || echo "Compiling, this takes a while."
		progress_t0=${progress_t0:-$SECONDS}
		return
	fi
	# A second bar, for the next part of the same build, carries on the first one's clock.
	progress_t0=${progress_t0:-$SECONDS}
	from=$(wc -l <"$log") from_byte=$(stat -c %s "$log")
	(
		# Until stopped, or until the script itself is gone.
		while kill -0 $$ 2>/dev/null; do
			pct=$(progress_percent "$total" "$from" "$from_byte")
			# Never backwards: parallel jobs log out of order, and warnings push the marks away.
			[ "$pct" -gt "$best" ] && best=$pct
			progress_draw "$best"
			sleep 0.5
		done
	) &
	progress_pid=$!
}

# How far the build is, in percent: of $1 log lines since line $2, or by the last mark logged since
# byte $3. Only since then, as what's logged before the build has marks too: dnf's "[4/4]" when
# installing the build dependencies would read as done, and the bar never goes back. At most 99,
# as the build still has to end.
progress_percent() {
	local total=$1 from=$2 from_byte=$3 start last pct=0
	if [ -n "$total" ]; then
		[ "$total" -gt 0 ] && pct=$((($(wc -l <"$log") - from) * 100 / total))
	else
		# The last 64KB of it.
		start=$(($(stat -c %s "$log") - 65536))
		[ "$start" -gt "$from_byte" ] || start=$from_byte
		last=$(tail -c +$((start + 1)) "$log" | grep -aoE '^\[ *[0-9]+%\]|^\[[0-9]+/[0-9]+\]' | tail -n 1)
		last=${last//[][ ]/}
		case $last in
		*%) pct=${last%\%} ;;
		*/*) [ "${last#*/}" -gt 0 ] && pct=$((${last%/*} * 100 / ${last#*/})) ;;
		esac
	fi
	echo $((pct > 99 ? 99 : pct))
}

progress_time() { printf '%d:%02d' $(((SECONDS - progress_t0) / 60)) $(((SECONDS - progress_t0) % 60)); }

progress_draw() {
	local pct=$1 width=30 fill full rest
	fill=$((pct * width / 100))
	printf -v full '%*s' "$fill" ''
	printf -v rest '%*s' $((width - fill)) ''
	# The filled part in blue on a dark grey track, as provision's own bar (scripts/tui.py).
	printf '\r  \e[94;48;5;236m%s%s\e[0m %3d%%  %s\e[K' "${full// /█}" "$rest" "$pct" "$(progress_time)"
}

# Take the bar away, as after a failed build.
progress_stop() {
	[ -n "$progress_pid" ] || return 0
	kill "$progress_pid" 2>/dev/null
	wait "$progress_pid" 2>/dev/null
	progress_pid=''
	printf '\r\e[K'
}

# The build worked: say how long it took, in place of the bar.
progress_done() {
	progress_stop
	echo "Compiled in $(progress_time)."
}

# Apply $patch_file to the source tree $1. If it no longer applies, fail, and keep the tree for
# fixing the patch: in $kept_source, in git, with the hunks that still apply applied. A tree that is
# kept for the next build ($kept_tree set to its build folder, see patch-library) stays as it is:
# what is kept for fixing is a copy of it, without its git and its build folder.
kept_source='' kept_tree=''
apply_patch() {
	local src=$1
	if patch -d "$src" -p1 --forward --dry-run <"$patch_file" >>"$log" 2>&1; then
		patch -d "$src" -p1 --forward -s <"$patch_file" >>"$log" 2>&1
		return
	fi
	if [ -n "$kept_tree" ]; then
		mkdir -p "$cache/source" &&
			tar -C "$src" --exclude=./.git --exclude="./$kept_tree" -cf - . | tar -C "$cache/source" -xf - &&
			src=$cache/source || return 1
	fi
	git -C "$src" init -q && git -C "$src" add -A &&
		git -C "$src" -c user.name=patch-build -c user.email=none commit -qm "Fedora's source"
	patch -d "$src" -p1 --forward <"$patch_file" >>"$log" 2>&1
	[ "$src" = "$cache/source" ] || mv "$src" "$cache/source"
	kept_source=$cache/source
	return 1
}

# Print a report for fixing the patch. Args: what failed, the command that tries again.
patch_report() {
	local what=$1 retry=$2
	echo "$what"
	echo
	local p
	for p in "${patch_files[@]:-$patch_file}"; do
		echo "Patch:     $p (its description at the top says what it changes and why)"
	done
	echo "Build log: $log"
	if [ -n "$kept_source" ]; then
		echo "Source:    $kept_source"
		echo "           Fedora's source, prepared as its build does (and with the patches before"
		echo "           $(basename "$patch_file"), if any), then committed to git before it: \`git diff\`"
		echo "           there shows the hunks that applied."
	fi
	echo
	echo "To fix it, update the patch for this source, along with its description (or drop it, if"
	echo "the package now fixes what the patch does). Then try again with:"
	echo "  $retry"
	echo
	if [ -n "$kept_source" ] && [ -n "$(find "$kept_source" -name '*.rej' -print -quit)" ]; then
		echo "== The hunks that didn't apply"
		find "$kept_source" -name '*.rej' -printf '%P\n' | sort | while read -r rej; do
			echo "--- $rej"
			cat "$kept_source/$rej"
		done
	else
		echo "== Errors in the build log"
		grep -E '(^|[^-[:alnum:]])error:|Error [0-9]|undefined reference' "$log" | head -n 40
		echo
		echo "== The end of the build log"
		tail -n 40 "$log"
	fi
}

# Save that report next to the build, and list the failure for provision. Args: what failed, the
# command that tries again, what goes wrong without the patch.
report_patch_failure() {
	local report=$cache/failure-report.txt
	mkdir -p "$cache"
	patch_report "$1" "$2" >"$report"
	failed "$3 To fix the patch, see ${report/#$HOME/\~}"
}

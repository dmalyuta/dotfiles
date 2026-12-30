#!/bin/sh
# Restore scaling_max_freq when tuned switches to a profile with boost on.
#
# On amd-pstate-epp, switching to powersave (boost=0) clamps scaling_max_freq down to nominal_freq
# (2.0 GHz on Strix Point), and switching back to a profile with boost=1 leaves scaling_max_freq
# stuck there instead of raising it back to cpuinfo_max_freq. Installed by
# tune_laptop_cpu_profile in scripts/lib/hardware/system.sh.
#
# Author: Danylo Malyuta, 2026.

# shellcheck source=/dev/null
. /usr/lib/tuned/functions

start() {
	for p in /sys/devices/system/cpu/cpufreq/policy*; do
		[ "$(cat "$p/boost" 2>/dev/null)" = 1 ] || continue
		max=$(cat "$p/cpuinfo_max_freq" 2>/dev/null)
		[ -n "$max" ] && echo "$max" >"$p/scaling_max_freq" 2>/dev/null
	done
	return 0
}

stop() {
	return 0
}

process "$@"

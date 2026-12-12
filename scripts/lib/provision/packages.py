#!/usr/bin/python3 -I
"""Print the names in one of packages.toml's lists, for this machine, on one line.

Usage: packages.py FILE KEY TABLE=FLAG...
       packages.py FILE held
       packages.py FILE matlab
       packages.py FILE julia

  FILE   packages.toml, which says what its tables and keys are.
  KEY    The list to print: dnf, flatpak, services or groups.
  TABLE  One of the file's tables, with FLAG empty if it doesn't apply to this machine.

Prints the KEY lists of the tables that apply, in the file's order. Fails, saying where, if the
file has a table that isn't among the arguments, a key that isn't a list's, or a list of anything
but names: all are mistakes in the file that would otherwise go unnoticed. With held, prints the
[held] table instead, as NAME=VERSION pairs, failing if a version isn't one like 3.8.0. With
matlab, prints the [matlab] table: its release, then its toolboxes, failing if the release isn't
one like R2026b or R2026bU1, or a toolbox isn't a name as mpm takes it. With julia, prints the
packages of the [julia] table, failing if one isn't a name like ControlSystems.

Run by choose_packages and read_held_packages in packages.sh, and by read_matlab_table and
install_julia in apps.sh.
"""

import re
import sys
import tomllib

KEYS = ("dnf", "flatpak", "services", "groups")


def main():
    path, key, *flags = sys.argv[1:]
    applies = dict(flag.split("=", 1) for flag in flags)
    try:
        with open(path, "rb") as f:
            tables = tomllib.load(f)
    except (OSError, tomllib.TOMLDecodeError) as error:
        sys.exit(f"{path}: {error}")

    # Not a machine's table: the versions packages are held at, on every machine.
    held = tables.pop("held", {})
    if key == "held":
        if not isinstance(held, dict) or not all(
            isinstance(version, str) and re.fullmatch(r"[0-9]+(\.[0-9]+)*", version)
            for version in held.values()
        ):
            sys.exit(f'{path}: [held] must map package names to versions like "3.8.0"')
        print(" ".join(f"{name}={version}" for name, version in held.items()))
        return

    # Nor this one: the MATLAB release to install and its toolboxes.
    matlab = tables.pop("matlab", {})
    if key == "matlab":
        release = matlab.get("release") if isinstance(matlab, dict) else None
        toolboxes = matlab.get("toolboxes", []) if isinstance(matlab, dict) else None
        if not (isinstance(release, str) and re.fullmatch(r"R20[0-9]{2}[ab](U[0-9]+)?", release)):
            sys.exit(f'{path}: [matlab] release must be one like "R2026b"')
        if not (
            isinstance(toolboxes, list)
            and all(isinstance(t, str) and re.fullmatch(r"[A-Za-z0-9_.+()-]+", t) for t in toolboxes)
            and set(matlab) <= {"release", "toolboxes"}
        ):
            sys.exit(f'{path}: [matlab] toolboxes must be a list of names like "Curve_Fitting_Toolbox"')
        print(" ".join([release, *toolboxes]))
        return

    # Nor this one: the packages to add to Julia.
    julia = tables.pop("julia", {})
    if key == "julia":
        packages = julia.get("packages", []) if isinstance(julia, dict) else None
        if not (
            isinstance(packages, list)
            and all(isinstance(p, str) and re.fullmatch(r"[A-Za-z][A-Za-z0-9_]*", p) for p in packages)
            and set(julia) <= {"packages"}
        ):
            sys.exit(f'{path}: [julia] packages must be a list of names like "ControlSystems"')
        print(" ".join(packages))
        return

    names, mistakes = [], []
    for table, lists in tables.items():
        if table not in applies or not isinstance(lists, dict):
            mistakes.append(f"[{table}] is not one of the tables: {', '.join(applies)}")
            continue
        for name, values in lists.items():
            if name not in KEYS:
                mistakes.append(f"[{table}] {name} is not one of the lists: {', '.join(KEYS)}")
            elif not (isinstance(values, list) and all(isinstance(v, str) for v in values)):
                mistakes.append(f"[{table}] {name} must be a list of names in quotes")
            elif name == key and applies[table]:
                names += values
    if mistakes:
        sys.exit("\n".join(f"{path}: {mistake}" for mistake in mistakes))
    print(" ".join(names))


if __name__ == "__main__":
    main()

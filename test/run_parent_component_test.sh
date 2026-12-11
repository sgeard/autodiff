#!/usr/bin/env bash
#
# Regression driver for the flang parent-component-assignment miscompile
# (see ../flang-bug/).  Builds the avd library sources together with
# parent_component_test.f90 for each available compiler, with hard-coded
# release options, into a per-compiler suffixed executable so all three can
# coexist, then runs each one.
#
# Usage:   bash test/run_parent_component_test.sh   [ifx|gfortran|flang ...]
#          (no args => all three)
#
# Exits non-zero if any built test fails.  Skips a compiler that is not on
# PATH (after trying to set up the ifx environment).

set -u

# --- locate project root (this script lives in <root>/test) ----------------
here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
root="$(dirname "$here")"
src="$root/src"
test_src="$here/parent_component_test.f90"

# Library sources in dependency order (module before submodule).
lib_srcs=("$src/avd.f90" "$src/avd_sm.f90" "$src/avd_functions.f90")

# Pull in the ifx environment if ifx is not already visible.
if ! command -v ifx >/dev/null 2>&1 && [ -f "$HOME/intel/oneapi/setvars.sh" ]; then
    # shellcheck disable=SC1091
    source "$HOME/intel/oneapi/setvars.sh" >/dev/null 2>&1
fi

gcc_dir=/usr/lib/gcc/x86_64-mageia-linux/12

# Hard-coded release options per compiler (mirrors generate_fopts.tcl).
opts_for() {
    case "$1" in
        ifx)      echo "-stand f23 -fpp -O3 -fp-model precise -fprotect-parens -xHost -warn all -fPIC" ;;
        gfortran) echo "-cpp -Wall -Wextra -fimplicit-none -ffree-line-length-200 -O3 -fPIC" ;;
        flang)    echo "-cpp -DNO_PDT -O3" ;;
    esac
}
link_for() {
    case "$1" in
        ifx)      echo "-static-intel -Wl,-z,noexecstack" ;;
        gfortran) echo "-Wl,-z,execstack" ;;
        flang)    echo "-L$gcc_dir -B$gcc_dir -Wl,-z,noexecstack" ;;
    esac
}
modflag_for() {   # how each compiler names its module-output directory flag
    case "$1" in
        ifx)      echo "-module" ;;
        *)        echo "-J" ;;
    esac
}

compilers=("$@")
[ ${#compilers[@]} -eq 0 ] && compilers=(ifx gfortran flang)

rc=0
for fc in "${compilers[@]}"; do
    echo "===== $fc ====="
    if ! command -v "$fc" >/dev/null 2>&1; then
        echo "  (skipped: $fc not found on PATH)"
        continue
    fi

    moddir="$here/obj_${fc}_pctest"
    exe="$here/parent_component_test.${fc}"
    mkdir -p "$moddir"

    # shellcheck disable=SC2046,SC2086
    if "$fc" $(opts_for "$fc") $(modflag_for "$fc") "$moddir" -I"$moddir" \
            "${lib_srcs[@]}" "$test_src" -o "$exe" $(link_for "$fc"); then
        if "$exe"; then
            : # test reported PASS and exited 0
        else
            echo "  ==> $fc: TEST FAILED"
            rc=1
        fi
    else
        echo "  ==> $fc: BUILD FAILED"
        rc=1
    fi
done

echo "====="
if [ "$rc" -eq 0 ]; then
    echo "all built compilers passed"
else
    echo "one or more compilers FAILED"
fi
exit "$rc"

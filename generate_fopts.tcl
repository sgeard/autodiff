# SPDX-License-Identifier: MIT
# Copyright (c) 2026 Simon Geard
#
# Generate the foptions.mk file

set c [dict create]

dict set c gfortran {
ODIR     := obj_$(F)_$(BUILD)
MOD_OPTS := -J$(ODIR) -I$(ODIR)
F_BASE   := -cpp -Wall $(F_EXTRA_GF)
ifdef debug
    F_BUILD := -ggdb -fbounds-check -ffpe-trap=invalid -fPIC
    # GCC 16.1 at -O0 only (15.2 and -O1+ are fine):
    #  - assigning a constant of exactly 64 characters to a deferred-length
    #    allocatable drops the copy (the inline memmove expansion for lengths
    #    in (32,64] emits no stores), leaving the new buffer uninitialised.
    #    Expanding string moves as library calls avoids it (x86 option).
    #  - -Wmaybe-uninitialized fires on the bounds reads guarding an
    #    intent(out) deallocation of an unallocated allocatable array whose
    #    type has allocatable components (the reads sit behind data /= null).
    #    Release builds keep the warning.
    ifeq ($(firstword $(subst ., ,$(shell $(F) -dumpversion))),16)
        F_BUILD += -Wno-maybe-uninitialized
        ifeq ($(shell uname -m),x86_64)
            F_BUILD += -mstringop-strategy=libcall
        endif
    endif
else
    F_BUILD := -O3 -fPIC
endif
F_LOPTS  := -Wl,-z,execstack $(F_LOPTS_GF)
F_SOOPTS := -shared -Wl,-z,noexecstack $(F_LOPTS_GF)
}
    
dict set c ifx {
ifdef valgrind
  ODIR := obj_intel_$(BUILD)_vg
else
  ODIR := obj_intel_$(BUILD)
endif
MOD_OPTS := -module $(ODIR) -I$(ODIR)
F_BASE   := -stand f23 -fpp -diag-disable=7712 $(F_EXTRA_IFX)
ifdef debug
    F_BUILD := -g -debug-parameters -O0 -check all -warn all -fPIC
else
    # -xHost targets this host's full ISA (AVX-512 on the 7950X), which
    # valgrind 3.20 cannot decode -- it SIGILLs on the first AVX-512 op.
    # valgrind=1 caps codegen at AVX2 and builds into a separate
    # obj_intel_release_vg dir so the production -xHost objects are untouched.
    # Use -mavx2, not -xCORE-AVX2: the -x form adds a "genuine Intel" runtime
    # CPU check that aborts on this AMD host; -m sets the ISA with no vendor lock.
    ifdef valgrind
        F_ISA := -mavx2
    else
        F_ISA := -xHost
    endif
    F_BUILD := -O3 -fp-model precise -fprotect-parens $(F_ISA) -warn all -fPIC
endif
F_LOPTS  := -static-intel -Wl,-z,noexecstack $(F_LOPTS_IFX)
F_SOOPTS := -shared -static-intel -Wl,-z,noexecstack $(F_LOPTS_IFX)
}

dict set c lfortran {
ODIR     := obj_lf_$(BUILD)
MOD_OPTS := -J$(ODIR) -I$(ODIR)
F_BASE   := --cpp --separate-compilation $(F_EXTRA_LF)
ifdef debug
    F_BUILD := -g
else
    F_BUILD := -O3
endif
F_LOPTS  := $(F_LOPTS_LF)
F_SOOPTS := -shared $(F_LOPTS_LF)
}

dict set c flang {
ODIR     := obj_flang_$(BUILD)
MOD_OPTS := -module-dir $(ODIR) -I$(ODIR)
# -Qunused-arguments: F_OPTS (incl. MOD_OPTS) is reused on the link step, where
# flang's driver warns that -module-dir is unused for a pure link.  ifx/gfortran
# don't warn on the equivalent; this driver flag silences it (a -Wno-... form is
# rejected by flang's frontend, which errors on unknown diagnostic options).
# -ffp-contract=off: no fused multiply-add contraction, so results round as
# written, as with gfortran and ifx.  flang contracts a*x + y wherever the
# target has FMA: always on aarch64 (Termux), never on baseline x86-64.  With
# it, hp's regression intercept 3 - (4/3)*2.25 is 1.7e-16 on the tablet, 0 here.
F_BASE   := -cpp -DNO_PDT -Qunused-arguments -ffp-contract=off $(F_EXTRA_FL)
# -fPIC always, as for gfortran and ifx: the objects then serve an executable
# and a shared object alike.  Whether a shared object can actually be linked
# depends on the flang runtime it pulls in: libflang_rt.runtime.a must have
# been built position independent (CMAKE_POSITION_INDEPENDENT_CODE=ON), or a
# libflang_rt.runtime.so be available.  Termux's is; a default x86_64 build
# of LLVM is not, and the link fails with "recompile with -fPIC" pointing at
# the runtime, not at the project's objects.
ifdef debug
    F_BUILD := -g -fPIC
else
    F_BUILD := -O3 -fPIC
endif
ifeq ($(shell uname -m),x86_64)
    # -no-pie: flang links a PIE by default, but the C shims projects link
    # (osshim.c in libsqr.a, cmdwin_spawn.c) are compiled without -fPIC, so their
    # absolute relocations are rejected in a PIE (R_X86_64_32). ifx and gfortran
    # do not force PIE; match them. Android (the aarch64 branch below) MUST stay
    # PIE, so this is x86_64-only.
    #
    # No -L/-B for the gcc runtime: the local LLVM finds the system gcc through
    # /usr/local/bin/flang.cfg (--gcc-triple=x86_64-mageia-linux).
    F_LOPTS  := -no-pie
    # A shared object is position independent by nature: no -no-pie
    F_SOOPTS := -shared
else
    F_LOPTS  := -L/data/data/com.termux/files/usr/lib/clang/21/lib
    F_SOOPTS := -shared -L/data/data/com.termux/files/usr/lib/clang/21/lib
endif
# Non-executable stack (W^X): Android forbids an exec stack, and it is the
# safer default everywhere. Requires that no internal procedure is passed by
# argument or assigned to a procedure pointer -- gfortran/flang implement that
# with a stack trampoline, which needs an exec stack. Keep such procedures at
# module level.
F_LOPTS  += -Wl,-z,noexecstack $(F_LOPTS_FL)
F_SOOPTS += -Wl,-z,noexecstack $(F_LOPTS_FL)
}

# AMD AOCC's aof: LLVM flang 21 underneath (it defines __flang__ as well as
# __AOCC__), so the flang entry's reasoning holds - module dir, NO_PDT,
# -Qunused-arguments, -fPIC, -no-pie for the non-PIC C shims, no exec stack.
# The driver finds the system gcc runtime through aof.cfg beside the real
# binary (--gcc-install-dir=...; aof rejects --gcc-triple).
dict set c aof {
ODIR     := obj_aof_$(BUILD)
MOD_OPTS := -module-dir $(ODIR) -I$(ODIR)
F_BASE   := -cpp -DNO_PDT -Qunused-arguments $(F_EXTRA_AOF)
ifdef debug
    F_BUILD := -g -fPIC
else
    # Release: tuned for the build host (-march=native: znver4 on the 7950X,
    # AVX-512 included).  -ffp-contract=off: no fused multiply-add contraction,
    # so results round as written (as gfortran/flang at their baseline ISA) -
    # with FMA, 2d_cad's exactly-tangent C+C+r case loses a root.  Measured on
    # 2d_cad perf_solve (2026-11-11): -funroll-loops, -fveclib=AMDLIBM and FMA
    # gained nothing within noise, so they are left out.
    F_BUILD := -O3 -march=native -ffp-contract=off -fPIC
endif
F_LOPTS  := -no-pie
F_SOOPTS := -shared
F_LOPTS  += -Wl,-z,noexecstack $(F_LOPTS_AOF)
F_SOOPTS += -Wl,-z,noexecstack $(F_LOPTS_AOF)
}

# =============================================================================

# Check argument
if {$argc != 2} {
    puts "Usage:  $argv0 <ifx|gfortran|lfortran|flang|aof> <output file>"
    exit 1
}
lassign $argv comp ofile
if {! [dict exists $c $comp]} {
    puts "***Error: $comp not supported"
    exit 1
}

set header_mk "

# This makefile built for Fortran compiler = $comp

# foptions.mk - shared Fortran compiler settings
# Include this from a project Makefile after setting any of:
#   F_EXTRA_GF   - extra gfortran flags (appended to F_BASE)
#   F_EXTRA_IFX  - extra ifx flags      (appended to F_BASE)
#   F_EXTRA_LF   - extra lfortran flags (appended to F_BASE)
#   F_EXTRA_FL   - extra flang flags (appended to F_BASE)
#   F_EXTRA_AOF  - extra aof (AMD AOCC) flags (appended to F_BASE)
#   F_LOPTS_GF   - gfortran link flags
#   F_LOPTS_IFX  - ifx link flags
#   F_LOPTS_LF   - lfortran link flags
#   F_LOPTS_FL   - flang link flags
#   F_LOPTS_AOF  - aof link flags
#
# Provides F_OPTS (compile), F_LOPTS (link an executable) and F_SOOPTS (link a
# shared object: -shared, never an executable stack, no -no-pie).
#
# Knobs (set on the make command line):
#   debug=1      - debug build (-O0 -check all ...)
#   valgrind=1   - ifx only: cap codegen at AVX2 (-mavx2 instead of -xHost)
#                  so the binary runs under valgrind 3.20, which cannot decode
#                  AVX-512; builds into obj_intel_release_vg.


ifdef debug
  BUILD := debug
  EXT   := _d
else
  BUILD := release
  EXT   :=
endif
"

set footer_mk {
F_OPTS := $(F_BASE) $(F_BUILD) $(MOD_OPTS)
}

set fh [open $ofile w]
puts $fh "\n# Generated by [file tail [info script]] on [clock format [clock seconds]]"
puts $fh $header_mk
puts $fh [dict get $c $comp]
puts $fh $footer_mk
close $fh
puts "$ofile created"

exit 0

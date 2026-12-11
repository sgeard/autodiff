.PHONY: all utest check depcheck clean veryclean distclean help run run-autodiff libs arch examples debug
.SUFFIXES:
.DEFAULT_GOAL := all

# --- Compiler selection: default ifx (release), validated ------------------
F ?= ifx
VALID_F := gfortran ifx lfortran flang aof
ifeq ($(filter $(F),$(VALID_F)),)
  $(error Unknown Fortran compiler 'F=$(F)' -- choose one of: $(VALID_F))
endif

# The intersector example passes internal procedures as arguments. flang and
# aof build those as trampolines on the stack, so executables here need an
# executable stack (the generated default for both is noexecstack; the last
# -z option wins). gfortran already has it and ifx does not need it.
F_LOPTS_FL  := -Wl,-z,execstack
F_LOPTS_AOF := -Wl,-z,execstack

# Canonical compiler options, generated into foptions_$(F).mk by generate_fopts.tcl
OPTIONS_FNAME := foptions_$(F).mk
$(OPTIONS_FNAME): generate_fopts.tcl
	tclsh generate_fopts.tcl $(F) $(OPTIONS_FNAME)

-include $(OPTIONS_FNAME)

LIBNAME := avd
LIB_SO_NAME := lib$(LIBNAME).so.1
LIB_SO := $(addprefix $(ODIR)/,$(LIB_SO_NAME))
LIB_AR := $(addprefix $(ODIR)/,lib$(LIBNAME).a)
LINK_AR := cr
ARCH_NAME := lib$(LIBNAME)_$(F).tar.gz

# The two example programs: built by 'all' so that they keep building
EXAMPLES := intersection$(EXE_SUFF) intersector$(EXE_SUFF)

# The library in src/, the avd test program in test/, the examples in
# example/ (the fpm layout); depends.mk's vpath finds each source.
SRC := src/avd.f90 src/avd_sm.f90 src/intersect.f90
OBJ := $(addprefix $(ODIR)/,$(notdir $(SRC:.f90=.o)))

# autodiff.f90 is a self-contained module (separate from the avd library); under
# -DUTEST it also exposes its internal utest suite and a 'program tauto' driver.
all: $(OPTIONS_FNAME) $(ODIR) avd$(EXE_SUFF) autodiff_utest$(EXE_SUFF) examples

examples: $(EXAMPLES)

arch: $(ARCH_NAME)

$(ARCH_NAME): libs
	tar czvf $(ARCH_NAME) $(LIB_AR) $(LIB_SO) $(ODIR)/*.mod
	
libs: $(LIB_AR) $(LIB_SO)
	
$(LIB_AR): $(OBJ)
	ar $(LINK_AR) $@ $(OBJ)

$(LIB_SO): $(OBJ)
	$(F) $(F_SOOPTS) -Wl,-soname,$(LIB_SO_NAME) -o $@ $(OBJ)

# --- Module dependencies: depends.mk, written by tf_bld.tcl ---
# tf_bld.tcl sits beside this Makefile.
# The Makefile names the sources: the library's, the avd test program and
# the two examples.
# No entry points: avd links the archive. autodiff.f90 (a single
# compile-and-link command, below) stays outside the scan.
TF_BLD  ?= tf_bld.tcl
TF_SRCS := $(SRC) test/av_utest.f90 test/av_utest_orders.f90 example/intersection.f90 example/intersector.f90

ifeq ($(filter clean veryclean distclean help depcheck,$(MAKECMDGOALS)),)
include depends.mk
endif

# Each TF_EXT_m hook (none here) would declare a sibling's module
TF_ARGS = $(TF_SRCS) \
    $(addprefix -ext ,$(patsubst TF_EXT_%,%,$(filter TF_EXT_%,$(.VARIABLES))))

# After the include: TF_SOURCES (every file the last scan read) comes from it
depends.mk: $(TF_BLD) Makefile $(TF_SRCS) $(TF_SOURCES)
	tclsh $(TF_BLD) -o $@ $(TF_ARGS)

# The same scan with warnings as errors: a forgotten source or an
# unimplemented separate procedure fails here, not at the link
depcheck:
	tclsh $(TF_BLD) -Werror -o depends.mk $(TF_ARGS)

# --- Compilation: one pattern rule; depends.mk supplies the prerequisites ---
# $(ODIR) is order-only -- as a normal prerequisite its mtime changes every
# time a sibling object is written, so everything rebuilds.
$(ODIR)/%.o: %.f90 | $(ODIR)
	$(F) $(F_OPTS) -c $< -o $@

autodiff_utest$(EXE_SUFF): autodiff.f90 Makefile | $(ODIR)
	$(F) $(F_OPTS) -DUTEST autodiff.f90 -o $@ $(F_LOPTS)

debug: avd$(EXE_SUFF)
	gdb ./avd$(EXE_SUFF)

run: avd$(EXE_SUFF)
	./avd$(EXE_SUFF)

run-autodiff: autodiff_utest$(EXE_SUFF)
	./autodiff_utest$(EXE_SUFF)

# avd links only the static lib; the .so (which flang cannot build -- its
# runtime is not -fPIC) is built solely by the libs/arch distribution targets.
avd$(EXE_SUFF): $(ODIR)/av_utest.o $(ODIR)/av_utest_orders.o $(LIB_AR)
	$(F) $(F_OPTS) $(ODIR)/av_utest.o $(ODIR)/av_utest_orders.o -o $@ $(LIB_AR) $(F_LOPTS)

intersection$(EXE_SUFF): $(ODIR)/intersection.o $(LIB_AR)
	$(F) $(F_OPTS) $(ODIR)/intersection.o -o $@ $(LIB_AR) $(F_LOPTS)

intersector$(EXE_SUFF): $(ODIR)/intersector.o $(LIB_AR)
	$(F) $(F_OPTS) $(ODIR)/intersector.o -o $@ $(LIB_AR) $(F_LOPTS)

# Both test programs
utest: avd$(EXE_SUFF) autodiff_utest$(EXE_SUFF)
	./avd$(EXE_SUFF)
	./autodiff_utest$(EXE_SUFF)

check: depcheck utest

$(ODIR):
	mkdir -p $(ODIR)

clean:
	@rm -vf $(ODIR)/*.o $(ODIR)/*.mod $(ODIR)/*.smod *~ *.mod *.smod *.o lib$(LIBNAME)_*.tar.gz avd$(EXE_SUFF) autodiff_utest$(EXE_SUFF) $(EXAMPLES) lib$(LIBNAME).a lib$(LIBNAME).so.1

veryclean: clean
	@rm -vrf obj_*

distclean: veryclean
	@rm -vf foptions_*.mk depends.mk *~

help:
	@echo "Targets : all, libs, arch, examples, utest, check (depcheck utest), depcheck, run, run-autodiff, clean, veryclean, distclean"
	@echo "Options : F=gfortran|ifx|lfortran|flang|aof (default ifx)  debug=1"
	@echo "SRC = $(SRC)"
	@echo "OBJ = $(OBJ)"

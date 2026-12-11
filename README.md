# autodiff
Forward-mode automatic differentiation in Fortran, up to 4th derivatives
(module `avd`), plus a small curve-intersection module (`intersect`).

Layout
======
- `src/` the library: `avd.f90` (interface), `avd_sm.f90` (submodule), `intersect.f90`
- `test/` the unit tests (`av_utest.f90`, every operator and function at every order)
- `example/` two example programs, `intersection` and `intersector`
- `autodiff.f90` an older self-contained module with its own test driver

Build with make
===============
    make                 # library, test programs and examples (default F=ifx)
    make F=gfortran check
    make help

Compilers: `F=ifx|gfortran|flang|lfortran|aof`, add `debug=1` for a debug
build. `check` checks the dependency scan and runs both test programs. The
library is `libavd.a` in the compiler's `obj_*` directory
(`obj_intel_release` for ifx), with `avd.mod` beside it.
`tf_bld.tcl` (dependency scan) and `generate_fopts.tcl` (compiler options)
need `tclsh`.

Build with fpm
==============
    fpm build
    fpm test
    fpm run --example intersection

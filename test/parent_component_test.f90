! Regression test for the flang parent-component-assignment miscompile
! documented in ../flang-bug/.
!
! The 4th-derivative chain-rule helper (Q4_f) and the avd_d4 product both
! assign to a parent-component designator internally:
!     r%avd_d3 = Q3_f(...)            ! in Q4_f
!     r%avd_d3 = a%avd_d3 * b%avd_d3  ! in d4_times_d4
! Under flang those intrinsic assignments drop avd_d3's own d3 component
! unless avd_d3/avd_d4 carry an explicit defined assignment(=). When d3 is
! dropped the 3rd derivative reads 0 and the 4th comes out exactly halved.
!
! This test pins the contract: if the set_from_avd3 / set_from_avd4 bindings
! in src/avd.f90 are ever removed, d3 and d4 below go wrong and the test
! exits non-zero. It passes on ifx, gfortran and (with the bindings) flang.
program parent_component_test

    use AVD, T4 => avd_d4
    implicit none

    real(8), parameter :: tol = 1.0d-9
    real(8), parameter :: x   = 0.5d0
    type(T4) :: a, u, v, w
    integer  :: nfail = 0

    call init
    a = x

    ! sin alone exercises the chain-rule helper Q4_f (r%avd_d3 = Q3_f(...)).
    ! d/dx sin = cos, -sin, -cos, sin  ->  d3 = -cos(x), d4 = sin(x).
    u = sin(a)
    call check('sin d3', u%d3, -cos(x))
    call check('sin d4', u%d4,  sin(x))

    ! sin(x)*cos(x) = 0.5 sin(2x) additionally exercises the avd_d4 product
    ! (d4_times_d4: r%avd_d3 = a%avd_d3 * b%avd_d3).
    ! d3 = -4 cos(2x), d4 = 8 sin(2x).
    v = cos(a)
    w = u*v
    call check('sin*cos d3', w%d3, -4*cos(2*x))
    call check('sin*cos d4', w%d4,  8*sin(2*x))

    if (nfail == 0) then
        print '(a)', 'parent_component_test: PASS'
    else
        print '(a,i0,a)', 'parent_component_test: FAIL (', nfail, ' check(s))'
        stop 1
    end if

contains

    subroutine check(name, got, want)
        character(*), intent(in) :: name
        real(8),      intent(in) :: got, want
        if (abs(got - want) > tol) then
            print '(3a,f0.6,a,f0.6)', 'FAIL ', name, ': got ', got, ', want ', want
            nfail = nfail + 1
        end if
    end subroutine check

end program parent_component_test

! Created by on 28/02/2020 by Simon Geard

! Compile with default real set to 8 bytes (-r8 on ifort)

module AVD

    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan

    integer, parameter, private :: sin_f   = 1
    integer, parameter, private :: cos_f   = 2
    integer, parameter, private :: tan_f   = 3
    integer, parameter, private :: sinh_f  = 4
    integer, parameter, private :: cosh_f  = 5
    integer, parameter, private :: tanh_f  = 6
    integer, parameter, private :: asin_f  = 7
    integer, parameter, private :: acos_f  = 8
    integer, parameter, private :: atan_f  = 9
    integer, parameter, private :: exp_f   = 10
    integer, parameter, private :: log_f   = 11
    integer, parameter, private :: log10_f = 12
    integer, parameter, private :: sqrt_f  = 13
    integer, parameter, private :: abs_f   = 14

    abstract interface
        pure function gen_f(x) result(r)
            real(8) :: r
            real(8), intent(in) :: x
        end function gen_f
    end interface

    type f_map_t
        procedure(gen_f), nopass, pointer :: f_ptr => null()
    end type f_map_t
    type(f_map_t), private, target :: f_map(0:4,14)
    logical, private :: f_map_ready = .false.

    type :: avd_b
        real(8) :: v
    end type avd_b

    type, extends(avd_b)  :: avd_d1
        real(8) :: d1 = 1
        contains
        procedure            :: set_from_avd1
        generic, public      :: assignment(=) => set_from_avd1
        procedure            :: avd1_equals_avd1
        generic, public      :: operator(==) => avd1_equals_avd1
        procedure, public    :: as_string => as_string_d1
    end type avd_d1

    type, extends(avd_d1) :: avd_d2
        real(8) :: d2 = 0
        contains
        procedure            :: set_from_avd2
        generic, public      :: assignment(=) => set_from_avd2
        procedure            :: avd2_equals_avd2
        generic, public      :: operator(==) => avd2_equals_avd2
        procedure, public    :: as_string => as_string_d2
        procedure, public    :: print => print_avd_d2
    end type avd_d2

    type, extends(avd_d2) :: avd_d3
        real(8) :: d3 = 0
        contains
        procedure            :: set_from_avd3
        generic, public      :: assignment(=) => set_from_avd3
        procedure            :: avd3_equals_avd3
        generic, public      :: operator(==) => avd3_equals_avd3
        procedure, public    :: as_string => as_string_d3
    end type avd_d3

    type, extends(avd_d3) :: avd_d4
        real(8) :: d4 = 0
        contains
        procedure            :: set_from_avd4
        generic, public      :: assignment(=) => set_from_avd4
        procedure            :: avd4_equals_avd4
        generic, public      :: operator(==) => avd4_equals_avd4
        procedure, public    :: as_string => as_string_d4
    end type avd_d4

    interface init
        module procedure init_avd
    end interface
    
    interface assignment(=)
        module procedure :: set_d1_from_d2, set_d2_from_d3, set_d3_from_d4
        module procedure :: set_v, set_v_d1, set_v_d2, set_v_d3, set_v_d4
    end interface
    
    interface operator(**)
        module procedure :: d0_pow_i, d0_pow_r, i_pow_d0, r_pow_d0
        module procedure :: d1_pow_i, d1_pow_r, i_pow_d1, r_pow_d1, d1_pow_d1
        module procedure :: d2_pow_i, d2_pow_r, i_pow_d2, r_pow_d2, d2_pow_d2
        module procedure :: d3_pow_i, d3_pow_r, i_pow_d3, r_pow_d3, d3_pow_d3
        module procedure :: d4_pow_i, d4_pow_r, i_pow_d4, r_pow_d4, d4_pow_d4
    end interface

    interface operator(+)
        module procedure :: d0_plus_i, d0_plus_r, i_plus_d0, r_plus_d0, d0_plus_d0
        module procedure :: d1_plus_i, d1_plus_r, i_plus_d1, r_plus_d1, d1_plus_d1
        module procedure :: d2_plus_i, d2_plus_r, i_plus_d2, r_plus_d2, d2_plus_d2
        module procedure :: d3_plus_i, d3_plus_r, i_plus_d3, r_plus_d3, d3_plus_d3
        module procedure :: d4_plus_i, d4_plus_r, i_plus_d4, r_plus_d4, d4_plus_d4
    end interface

    interface operator(-)
        module procedure :: minus_d0,   minus_d1,   minus_d2,   minus_d3,   minus_d4
        module procedure :: d0_minus_i, d0_minus_r, i_minus_d0, r_minus_d0, d0_minus_d0
        module procedure :: d1_minus_i, d1_minus_r, i_minus_d1, r_minus_d1, d1_minus_d1
        module procedure :: d2_minus_i, d2_minus_r, i_minus_d2, r_minus_d2, d2_minus_d2
        module procedure :: d3_minus_i, d3_minus_r, i_minus_d3, r_minus_d3, d3_minus_d3
        module procedure :: d4_minus_i, d4_minus_r, i_minus_d4, r_minus_d4, d4_minus_d4
    end interface

    interface operator(*)
        module procedure :: d0_times_i, d0_times_r, i_times_d0, r_times_d0, d0_times_d0
        module procedure :: d1_times_i, d1_times_r, i_times_d1, r_times_d1, d1_times_d1
        module procedure :: d2_times_i, d2_times_r, i_times_d2, r_times_d2, d2_times_d2
        module procedure :: d3_times_i, d3_times_r, i_times_d3, r_times_d3, d3_times_d3
        module procedure :: d4_times_i, d4_times_r, i_times_d4, r_times_d4, d4_times_d4
    end interface

    interface operator( / )
        pure module function d0_over_i(obj, a) result(r)
            type(avd_b) :: r
            type(avd_b), intent(in) :: obj
            integer, intent(in)     :: a
        end function d0_over_i

        pure module function d0_over_r(obj, a) result(r)
            type(avd_b) :: r
            type(avd_b), intent(in) :: obj
            real(8), intent(in)     :: a
        end function d0_over_r

        pure module function i_over_d0(a, obj) result(r)
            type(avd_b) :: r
            type(avd_b), intent(in) :: obj
            integer, intent(in)     :: a
        end function i_over_d0

        pure module function r_over_d0(a, obj) result(r)
            type(avd_b) :: r
            type(avd_b), intent(in) :: obj
            real(8), intent(in)     :: a
        end function r_over_d0

        pure module function d1_over_i(obj, a) result(r)
            type(avd_d1) :: r
            type(avd_d1), intent(in) :: obj
            integer, intent(in)     :: a
        end function d1_over_i

        pure module function d1_over_r(obj, a) result(r)
            type(avd_d1) :: r
            type(avd_d1), intent(in) :: obj
            real(8), intent(in)     :: a
        end function d1_over_r

        pure module function d1_over_d1(obj, a) result(r)
            type(avd_d1) :: r
            type(avd_d1), intent(in) :: obj
            type(avd_d1), intent(in) :: a
        end function d1_over_d1

        pure module function i_over_d1(a, obj) result(r)
            type(avd_d1) :: r
            type(avd_d1), intent(in) :: obj
            integer, intent(in)     :: a
        end function i_over_d1

        pure module function r_over_d1(a, obj) result(r)
            type(avd_d1) :: r
            type(avd_d1), intent(in) :: obj
            real(8), intent(in)     :: a
        end function r_over_d1

        pure module function d2_over_i(obj, a) result(r)
            type(avd_d2) :: r
            type(avd_d2), intent(in) :: obj
            integer, intent(in)     :: a
        end function d2_over_i

        pure module function d2_over_r(obj, a) result(r)
            type(avd_d2) :: r
            type(avd_d2), intent(in) :: obj
            real(8), intent(in)     :: a
        end function d2_over_r

        pure module function i_over_d2(a, obj) result(r)
            type(avd_d2) :: r
            type(avd_d2), intent(in) :: obj
            integer, intent(in)     :: a
        end function i_over_d2

        pure module function r_over_d2(a, obj) result(r)
            type(avd_d2) :: r
            type(avd_d2), intent(in) :: obj
            real(8), intent(in)     :: a
        end function r_over_d2

        module procedure d2_over_d2

        pure module function d3_over_i(obj, a) result(r)
            type(avd_d3) :: r
            type(avd_d3), intent(in) :: obj
            integer, intent(in)     :: a
        end function d3_over_i

        pure module function d3_over_r(obj, a) result(r)
            type(avd_d3) :: r
            type(avd_d3), intent(in) :: obj
            real(8), intent(in)     :: a
        end function d3_over_r

        pure module function i_over_d3(a, obj) result(r)
            type(avd_d3) :: r
            type(avd_d3), intent(in) :: obj
            integer, intent(in)     :: a
        end function i_over_d3

        pure module function r_over_d3(a, obj) result(r)
            type(avd_d3) :: r
            type(avd_d3), intent(in) :: obj
            real(8), intent(in)     :: a
        end function r_over_d3

        pure module function d3_over_d3(a, b) result(r)
            type(avd_d3) :: r
            type(avd_d3), intent(in) :: a, b
        end function d3_over_d3

        pure module function d4_over_i(obj, a) result(r)
            type(avd_d4) :: r
            type(avd_d4), intent(in) :: obj
            integer, intent(in)     :: a
        end function d4_over_i

        pure module function d4_over_r(obj, a) result(r)
            type(avd_d4) :: r
            type(avd_d4), intent(in) :: obj
            real(8), intent(in)     :: a
        end function d4_over_r

        pure module function i_over_d4(a, obj) result(r)
            type(avd_d4) :: r
            type(avd_d4), intent(in) :: obj
            integer, intent(in)     :: a
        end function i_over_d4

        pure module function r_over_d4(a, obj) result(r)
            type(avd_d4) :: r
            type(avd_d4), intent(in) :: obj
            real(8), intent(in)     :: a
        end function r_over_d4

        pure module function d4_over_d4(a, b) result(r)
            type(avd_d4) :: r
            type(avd_d4), intent(in) :: a, b
        end function d4_over_d4

    end interface

    interface sin
        module procedure :: sin_d0, sin_d1, sin_d2, sin_d3, sin_d4
    end interface

    interface cos
        module procedure :: cos_d0, cos_d1, cos_d2, cos_d3, cos_d4
    end interface

    interface sinh
        module procedure :: sinh_d0, sinh_d1, sinh_d2, sinh_d3, sinh_d4
    end interface

    interface cosh
        module procedure :: cosh_d0, cosh_d1, cosh_d2, cosh_d3, cosh_d4
    end interface

    interface tanh
        module procedure :: tanh_d0, tanh_d1, tanh_d2, tanh_d3, tanh_d4
    end interface

    interface tan
        module procedure :: tan_d0, tan_d1, tan_d2, tan_d3, tan_d4
    end interface

    interface sqrt
        module procedure :: sqrt_d0, sqrt_d1, sqrt_d2, sqrt_d3, sqrt_d4
    end interface

    interface exp
        module procedure :: exp_d0, exp_d1, exp_d2, exp_d3, exp_d4
    end interface

    interface log
        module procedure :: log_d0, log_d1, log_d2, log_d3, log_d4
    end interface

    interface log10
        module procedure :: log10_d0, log10_d1, log10_d2, log10_d3, log10_d4
    end interface

    interface asin
        module procedure :: asin_d0, asin_d1, asin_d2, asin_d3, asin_d4
    end interface

    interface acos
        module procedure :: acos_d0, acos_d1, acos_d2, acos_d3, acos_d4
    end interface

    interface atan
        module procedure :: atan_d0, atan_d1, atan_d2, atan_d3, atan_d4
    end interface

    interface abs
        module procedure :: abs_d0, abs_d1, abs_d2, abs_d3, abs_d4
    end interface

    interface atan2
        module procedure :: atan2_d0_d0, atan2_d0_r, atan2_r_d0
        module procedure :: atan2_d1_d1, atan2_d1_r, atan2_r_d1
        module procedure :: atan2_d2_d2, atan2_d2_r, atan2_r_d2
        module procedure :: atan2_d3_d3, atan2_d3_r, atan2_r_d3
        module procedure :: atan2_d4_d4, atan2_d4_r, atan2_r_d4
    end interface


contains

    subroutine init_avd

        f_map(0,sin_f)%f_ptr => d0_sin
        f_map(1,sin_f)%f_ptr => d1_sin
        f_map(2,sin_f)%f_ptr => d2_sin
        f_map(3,sin_f)%f_ptr => d3_sin
        f_map(4,sin_f)%f_ptr => d4_sin

        f_map(0,cos_f)%f_ptr => d0_cos
        f_map(1,cos_f)%f_ptr => d1_cos
        f_map(2,cos_f)%f_ptr => d2_cos
        f_map(3,cos_f)%f_ptr => d3_cos
        f_map(4,cos_f)%f_ptr => d4_cos

        f_map(0,tan_f)%f_ptr => d0_tan
        f_map(1,tan_f)%f_ptr => d1_tan
        f_map(2,tan_f)%f_ptr => d2_tan
        f_map(3,tan_f)%f_ptr => d3_tan
        f_map(4,tan_f)%f_ptr => d4_tan

        f_map(0,sinh_f)%f_ptr => d0_sinh
        f_map(1,sinh_f)%f_ptr => d1_sinh
        f_map(2,sinh_f)%f_ptr => d2_sinh
        f_map(3,sinh_f)%f_ptr => d3_sinh
        f_map(4,sinh_f)%f_ptr => d4_sinh

        f_map(0,cosh_f)%f_ptr => d0_cosh
        f_map(1,cosh_f)%f_ptr => d1_cosh
        f_map(2,cosh_f)%f_ptr => d2_cosh
        f_map(3,cosh_f)%f_ptr => d3_cosh
        f_map(4,cosh_f)%f_ptr => d4_cosh

        f_map(0,tanh_f)%f_ptr => d0_tanh
        f_map(1,tanh_f)%f_ptr => d1_tanh
        f_map(2,tanh_f)%f_ptr => d2_tanh
        f_map(3,tanh_f)%f_ptr => d3_tanh
        f_map(4,tanh_f)%f_ptr => d4_tanh

        f_map(0,sqrt_f)%f_ptr => d0_sqrt
        f_map(1,sqrt_f)%f_ptr => d1_sqrt
        f_map(2,sqrt_f)%f_ptr => d2_sqrt
        f_map(3,sqrt_f)%f_ptr => d3_sqrt
        f_map(4,sqrt_f)%f_ptr => d4_sqrt

        f_map(0,exp_f)%f_ptr => d0_exp
        f_map(1,exp_f)%f_ptr => d1_exp
        f_map(2,exp_f)%f_ptr => d2_exp
        f_map(3,exp_f)%f_ptr => d3_exp
        f_map(4,exp_f)%f_ptr => d4_exp

        f_map(0,log_f)%f_ptr => d0_log
        f_map(1,log_f)%f_ptr => d1_log
        f_map(2,log_f)%f_ptr => d2_log
        f_map(3,log_f)%f_ptr => d3_log
        f_map(4,log_f)%f_ptr => d4_log

        f_map(0,log10_f)%f_ptr => d0_log10
        f_map(1,log10_f)%f_ptr => d1_log10
        f_map(2,log10_f)%f_ptr => d2_log10
        f_map(3,log10_f)%f_ptr => d3_log10
        f_map(4,log10_f)%f_ptr => d4_log10

        f_map(0,asin_f)%f_ptr => d0_asin
        f_map(1,asin_f)%f_ptr => d1_asin
        f_map(2,asin_f)%f_ptr => d2_asin
        f_map(3,asin_f)%f_ptr => d3_asin
        f_map(4,asin_f)%f_ptr => d4_asin

        f_map(0,acos_f)%f_ptr => d0_acos
        f_map(1,acos_f)%f_ptr => d1_acos
        f_map(2,acos_f)%f_ptr => d2_acos
        f_map(3,acos_f)%f_ptr => d3_acos
        f_map(4,acos_f)%f_ptr => d4_acos

        f_map(0,atan_f)%f_ptr => d0_atan
        f_map(1,atan_f)%f_ptr => d1_atan
        f_map(2,atan_f)%f_ptr => d2_atan
        f_map(3,atan_f)%f_ptr => d3_atan
        f_map(4,atan_f)%f_ptr => d4_atan

        f_map(0,abs_f)%f_ptr => d0_abs
        f_map(1,abs_f)%f_ptr => d1_abs
        f_map(2,abs_f)%f_ptr => d2_abs
        f_map(3,abs_f)%f_ptr => d3_abs
        f_map(4,abs_f)%f_ptr => d4_abs

        f_map_ready = .true.
    end subroutine init_avd

    !> True once init has been called. The functions (sin, exp, ...) call
    !> through a table that init fills, and do not check it themselves.
    pure function avd_initialised() result(r)
        logical :: r
        r = f_map_ready
    end function avd_initialised

    pure function d0_times_d0(a, b) result(r)
        type(avd_b) :: r
        type(avd_b), intent(in) :: a, b
        r%v = a%v * b%v
    end function d0_times_d0

    ! D2(f/g) = (f''g - 2f'g' - g''f)/g**2 + 2fg'**2/g**3
    pure function d2_over_d2(a, obj) result(r)
        type(avd_d2) :: r
        type(avd_d2), intent(in) :: obj
        type(avd_d2), intent(in) :: a
        r%avd_d1 = a%avd_d1 / obj%avd_d1
        associate(f0=>a%v,   f1=>a%d1,   f2=>a%d2,  &
                  g0=>obj%v, g1=>obj%d1, g2=>obj%d2 )
            r%d2 = (f2*g0 - 2*f1*g1 - g2*f0)/g0**2 + 2*f0*g1**2/g0**3
        end associate
    end function d2_over_d2

    pure function d1_times_d1(a, b) result(r)
        type(avd_d1) :: r
        type(avd_d1), intent(in) :: a, b
        r%avd_b = a%avd_b * b%avd_b
        associate(u=>a%v, du=>a%d1, v=>b%v, dv=>b%d1)
            r%d1 = u*dv + v*du
        end associate
    end function d1_times_d1

    pure function d2_times_d2(a, b) result(r)
        type(avd_d2) :: r
        type(avd_d2), intent(in) :: a, b
        r%avd_d1 = a%avd_d1 * b%avd_d1
        associate(u=>a%v, du=>a%d1, d2u=>a%d2, v=>b%v, dv=>b%d1, d2v=>b%d2)
            r%d2 = u*d2v + 2*du*dv + d2u*v
        end associate
    end function d2_times_d2

    pure function d3_times_d3(a, b) result(r)
        type(avd_d3) :: r
        type(avd_d3), intent(in) :: a, b
        r%avd_d2 = a%avd_d2 * b%avd_d2
        associate(u=>a%v, du=>a%d1, d2u=>a%d2, d3u=>a%d3, v=>b%v, dv=>b%d1, d2v=>b%d2, d3v=>b%d3)
            r%d3 = u*d3v + 3*du*d2v + 3*d2u*dv + d3u*v
        end associate
    end function d3_times_d3

    pure function d4_times_d4(a, b) result(r)
        type(avd_d4) :: r
        type(avd_d4), intent(in) :: a, b
        r%avd_d3 = a%avd_d3 * b%avd_d3
        associate(u=>a%v, du=>a%d1, d2u=>a%d2, d3u=>a%d3, d4u=>a%d4, v=>b%v, dv=>b%d1, d2v=>b%d2, d3v=>b%d3, d4v=>b%d4)
            r%d4 = u*d4v + 4*du*d3v + 6*d2u*d2v + 4*d3u*dv + d4u*v
        end associate
    end function d4_times_d4
    
    pure function d0_sin(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = sin(x)
    end function d0_sin

    pure function d1_sin(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = cos(x)
    end function d1_sin

    pure function d2_sin(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = -sin(x)
    end function d2_sin

    pure function d3_sin(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = -cos(x)
    end function d3_sin

    pure function d4_sin(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = d0_sin(x)
    end function d4_sin
    
    pure function d0_cos(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = cos(x)
    end function d0_cos

    pure function d1_cos(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = -sin(x)
    end function d1_cos

    pure function d2_cos(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = -cos(x)
    end function d2_cos

    pure function d3_cos(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = sin(x)
    end function d3_cos

    pure function d4_cos(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = d0_cos(x)
    end function d4_cos

    pure function d0_sinh(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = sinh(x)
    end function d0_sinh

    pure function d1_sinh(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = cosh(x)
    end function d1_sinh

    pure function d2_sinh(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = sinh(x)
    end function d2_sinh

    pure function d3_sinh(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = cosh(x)
    end function d3_sinh

    pure function d4_sinh(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = sinh(x)
    end function d4_sinh

    pure function d0_cosh(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = cosh(x)
    end function d0_cosh

    pure function d1_cosh(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = sinh(x)
    end function d1_cosh

    pure function d2_cosh(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = cosh(x)
    end function d2_cosh

    pure function d3_cosh(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = sinh(x)
    end function d3_cosh

    pure function d4_cosh(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = cosh(x)
    end function d4_cosh

    pure function d0_tanh(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = tanh(x)
    end function d0_tanh

    pure function d1_tanh(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = 1 - tanh(x)**2
    end function d1_tanh

    pure function d2_tanh(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = -2*d0_tanh(x)*d1_tanh(x)
    end function d2_tanh

    pure function d3_tanh(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = -2*(d1_tanh(x)**2 + d0_tanh(x)*d2_tanh(x))
    end function d3_tanh

    pure function d4_tanh(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = -2*(3*d1_tanh(x)*d2_tanh(x) + d0_tanh(x)*d3_tanh(x))
    end function d4_tanh

    pure function d0_sqrt(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = sqrt(x)
    end function d0_sqrt

    pure function d1_sqrt(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = 0.5*x**(-0.5)
    end function d1_sqrt

    pure function d2_sqrt(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        real(8), parameter :: c = (0.5)*(-0.5)
        r = c*x**(-1.5)
    end function d2_sqrt

    pure function d3_sqrt(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        real(8), parameter :: c = (0.5)*(-0.5)*(-1.5)
        r = c*x**(-2.5)
    end function d3_sqrt

    pure function d4_sqrt(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        real(8), parameter :: c = (0.5)*(-0.5)*(-1.5)*(-2.5)
        r = c*x**(-3.5)
    end function d4_sqrt

    pure function d0_tan(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = tan(x)
    end function d0_tan

    pure function d1_tan(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        real(8) :: y
        y = tan(x)
        r = 1 + y**2
    end function d1_tan

    pure function d2_tan(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        real(8) :: y
        y = tan(x)
        r = 2*y*d1_tan(x)
    end function d2_tan

    pure function d3_tan(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        real(8) :: y
        y = tan(x)
        r = 2*d1_tan(x)**2 + 2*y*d2_tan(x)
    end function d3_tan

    pure function d4_tan(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        real(8) :: y
        y = tan(x)
        r = 4*d1_tan(x)*d2_tan(x) + 2*(d1_tan(x)*d2_tan(x)+y*d3_tan(x))
    end function d4_tan

    pure function d0_exp(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = exp(x)
    end function d0_exp

    pure function d1_exp(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = exp(x)
    end function d1_exp

    pure function d2_exp(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = exp(x)
    end function d2_exp

    pure function d3_exp(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = exp(x)
    end function d3_exp

    pure function d4_exp(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = exp(x)
    end function d4_exp

    pure function d0_log(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = log(x)
    end function d0_log

    pure function d1_log(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = 1/x
    end function d1_log

    pure function d2_log(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = -1/x**2
    end function d2_log

    pure function d3_log(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = 2/x**3
    end function d3_log

    pure function d4_log(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = -6/x**4
    end function d4_log

    ! asin: with s = 1 - x**2 the derivatives are s**(-1/2), x*s**(-3/2),
    ! (1 + 2x**2)*s**(-5/2) and (9x + 6x**3)*s**(-7/2)
    pure function d0_asin(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = asin(x)
    end function d0_asin

    pure function d1_asin(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = 1/sqrt(1 - x**2)
    end function d1_asin

    pure function d2_asin(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = x/sqrt(1 - x**2)**3
    end function d2_asin

    pure function d3_asin(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = (1 + 2*x**2)/sqrt(1 - x**2)**5
    end function d3_asin

    pure function d4_asin(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = (9*x + 6*x**3)/sqrt(1 - x**2)**7
    end function d4_asin

    ! acos = pi/2 - asin: the derivatives are those of asin, negated
    pure function d0_acos(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = acos(x)
    end function d0_acos

    pure function d1_acos(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = -d1_asin(x)
    end function d1_acos

    pure function d2_acos(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = -d2_asin(x)
    end function d2_acos

    pure function d3_acos(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = -d3_asin(x)
    end function d3_acos

    pure function d4_acos(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = -d4_asin(x)
    end function d4_acos

    ! atan
    pure function d0_atan(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = atan(x)
    end function d0_atan

    pure function d1_atan(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = 1/(1 + x**2)
    end function d1_atan

    pure function d2_atan(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = -2*x/(1 + x**2)**2
    end function d2_atan

    pure function d3_atan(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = (6*x**2 - 2)/(1 + x**2)**3
    end function d3_atan

    pure function d4_atan(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = 24*x*(1 - x**2)/(1 + x**2)**4
    end function d4_atan

    ! abs: the first derivative is the sign of x and the higher ones are zero.
    ! At exactly zero no derivative exists and every one is a quiet NaN.
    pure function d0_abs(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = abs(x)
    end function d0_abs

    pure function d1_abs(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        if (x == 0) then
            r = ieee_value(x, ieee_quiet_nan)
        else
            r = sign(1.0d0, x)
        end if
    end function d1_abs

    pure function d2_abs(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        if (x == 0) then
            r = ieee_value(x, ieee_quiet_nan)
        else
            r = 0
        end if
    end function d2_abs

    pure function d3_abs(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        if (x == 0) then
            r = ieee_value(x, ieee_quiet_nan)
        else
            r = 0
        end if
    end function d3_abs

    pure function d4_abs(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        if (x == 0) then
            r = ieee_value(x, ieee_quiet_nan)
        else
            r = 0
        end if
    end function d4_abs

    pure function d0_log10(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        r = log10(x)
    end function d0_log10

    pure function d1_log10(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        real(8), parameter :: b = 1/log(10.0d0)
        r = b/x
    end function d1_log10

    pure function d2_log10(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        real(8), parameter :: b = 1/log(10.0d0)
        r = -b/x**2
    end function d2_log10

    pure function d3_log10(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        real(8), parameter :: b = 1/log(10.0d0)
        r = 2*b/x**3
    end function d3_log10

    pure function d4_log10(x) result(r)
        real(8) :: r
        real(8), intent(in) :: x
        real(8), parameter :: b = 1/log(10.0d0)
        r = -6*b/x**4
    end function d4_log10

    pure function Q0_f(ft, av) result(r)
        type(avd_b) :: r
        integer, intent(in)     :: ft
        type(avd_b), intent(in) :: av
        r%v = f_map(0,ft)%f_ptr(av%v)
    end function Q0_f

    pure function Q1_f(ft, av) result(r)
        type(avd_d1) :: r
        integer, intent(in)      :: ft
        type(avd_d1), intent(in) :: av

        procedure(gen_f), pointer :: f1
        r%avd_b = Q0_f(ft, avd_b(av%v))
        f1 => f_map(1,ft)%f_ptr
        associate(g1=>av%d1, x=>av%v)
            r%d1 = f1(x)*av%d1
        end associate
    end function Q1_f

    pure function Q2_f(ft, av) result(r)
        type(avd_d2) :: r
        integer, intent(in)      :: ft
        type(avd_d2), intent(in) :: av

        procedure(gen_f), pointer :: f1, f2
        r%avd_d1 = Q1_f(ft, avd_d1(av%v, av%d1))
        f1 => f_map(1,ft)%f_ptr
        f2 => f_map(2,ft)%f_ptr
        associate(g1=>av%d1, g2=>av%d2, x=>av%v)
            r%d2 = f2(x)*g1**2 + f1(x)*g2
        end associate
    end function Q2_f

    pure function Q3_f(ft, av) result(r)
        type(avd_d3) :: r
        integer, intent(in)      :: ft
        type(avd_d3), intent(in) :: av

        procedure(gen_f), pointer :: f1, f2, f3
        r%avd_d2 = Q2_f(ft, avd_d2(av%v, av%d1, av%d2))
        f1 => f_map(1,ft)%f_ptr
        f2 => f_map(2,ft)%f_ptr
        f3 => f_map(3,ft)%f_ptr
        associate(g1=>av%d1, g2=>av%d2, g3=>av%d3, x=>av%v)
            r%d3 = f3(x)*g1**3 + 3*g1*g2*f2(x) + f1(x)*g3
        end associate
    end function Q3_f

    pure function Q4_f(ft, av) result(r)
        type(avd_d4) :: r
        integer, intent(in)      :: ft
        type(avd_d4), intent(in) :: av

        procedure(gen_f), pointer :: f1, f2, f3, f4
        r%avd_d3 = Q3_f(ft, avd_d3(av%v, av%d1, av%d2, av%d3))
        f1 => f_map(1,ft)%f_ptr
        f2 => f_map(2,ft)%f_ptr
        f3 => f_map(3,ft)%f_ptr
        f4 => f_map(4,ft)%f_ptr
        associate(g1=>av%d1, g2=>av%d2, g3=>av%d3, g4=>av%d4, x=>av%v)
            r%d4 = g4*f1(x) + 4*g3*g1*f2(x) + 3*g2**2*f2(x) + 6*g1**2*g2*f3(x) + g1**4*f4(x)
        end associate
    end function Q4_f

    pure function sin_d0(obj) result(r)
        type(avd_b), intent(in) :: obj
        type(avd_b)             ::r
        r%v = sin(obj%v)
    end function sin_d0

    pure function sin_d1(obj) result(r)
        type(avd_d1), intent(in) :: obj
        type(avd_d1) :: r
        r = Q1_f(sin_f, obj)
    end function sin_d1

    pure function sin_d2(obj) result(r)
        type(avd_d2), intent(in) :: obj
        type(avd_d2)             ::r
        r = Q2_f(sin_f,obj)
    end function sin_d2

    pure function sin_d3(obj) result(r)
        type(avd_d3), intent(in) :: obj
        type(avd_d3)             ::r
        r = Q3_f(sin_f,obj)
    end function sin_d3

    pure function sin_d4(obj) result(r)
        type(avd_d4), intent(in) :: obj
        type(avd_d4)             ::r
        r = Q4_f(sin_f,obj)
    end function sin_d4

    pure function cos_d0(obj) result(r)
        type(avd_b), intent(in) :: obj
        type(avd_b)             ::r
        r%v = cos(obj%v)
    end function cos_d0

    pure function cos_d1(obj) result(r)
        type(avd_d1), intent(in) :: obj
        type(avd_d1)             ::r
        r = Q1_f(cos_f,obj)
    end function cos_d1

    pure function cos_d2(obj) result(r)
        type(avd_d2), intent(in) :: obj
        type(avd_d2)             ::r
        r = Q2_f(cos_f,obj)
    end function cos_d2

    pure function cos_d3(obj) result(r)
        type(avd_d3), intent(in) :: obj
        type(avd_d3)             ::r
        r = Q3_f(cos_f,obj)
    end function cos_d3

    pure function cos_d4(obj) result(r)
        type(avd_d4), intent(in) :: obj
        type(avd_d4)             ::r
        r = Q4_f(cos_f,obj)
    end function cos_d4

    pure function tan_d0(obj) result(r)
        type(avd_b), intent(in) :: obj
        type(avd_b)             ::r
        r = tan(obj%v)
    end function tan_d0

    pure function tan_d1(obj) result(r)
        type(avd_d1), intent(in) :: obj
        type(avd_d1)             ::r
        r = Q1_f(tan_f,obj)
    end function tan_d1

    pure function tan_d2(obj) result(r)
        type(avd_d2), intent(in) :: obj
        type(avd_d2)             ::r
        r = Q2_f(tan_f,obj)
    end function tan_d2

    pure function tan_d3(obj) result(r)
        type(avd_d3), intent(in) :: obj
        type(avd_d3)             ::r
        r = Q3_f(tan_f,obj)
    end function tan_d3

    pure function tan_d4(obj) result(r)
        type(avd_d4), intent(in) :: obj
        type(avd_d4)             ::r
        r = Q4_f(tan_f,obj)
    end function tan_d4

    pure function sqrt_d0(obj) result(r)
        type(avd_b), intent(in) :: obj
        type(avd_b)             ::r
        r%v = sqrt(obj%v)
    end function sqrt_d0

    pure function sqrt_d1(obj) result(r)
        type(avd_d1), intent(in) :: obj
        type(avd_d1)             ::r
        r = Q1_f(sqrt_f,obj)
    end function sqrt_d1

    pure function sqrt_d2(obj) result(r)
        type(avd_d2), intent(in) :: obj
        type(avd_d2)             ::r
        r = Q2_f(sqrt_f,obj)
    end function sqrt_d2

    pure function sqrt_d3(obj) result(r)
        type(avd_d3), intent(in) :: obj
        type(avd_d3)             ::r
        r = Q3_f(sqrt_f,obj)
    end function sqrt_d3

    pure function sqrt_d4(obj) result(r)
        type(avd_d4), intent(in) :: obj
        type(avd_d4)             ::r
        r = Q4_f(sqrt_f,obj)
    end function sqrt_d4

    pure function sinh_d0(obj) result(r)
        type(avd_b), intent(in) :: obj
        type(avd_b)             ::r
        r%v = sinh(obj%v)
    end function sinh_d0

    pure function sinh_d1(obj) result(r)
        type(avd_d1), intent(in) :: obj
        type(avd_d1) :: r
        r = Q1_f(sinh_f, obj)
    end function sinh_d1

    pure function sinh_d2(obj) result(r)
        type(avd_d2), intent(in) :: obj
        type(avd_d2)             ::r
        r = Q2_f(sinh_f,obj)
    end function sinh_d2

    pure function sinh_d3(obj) result(r)
        type(avd_d3), intent(in) :: obj
        type(avd_d3)             ::r
        r = Q3_f(sinh_f,obj)
    end function sinh_d3

    pure function sinh_d4(obj) result(r)
        type(avd_d4), intent(in) :: obj
        type(avd_d4)             ::r
        r = Q4_f(sinh_f,obj)
    end function sinh_d4
    
    pure function cosh_d0(obj) result(r)
        type(avd_b), intent(in) :: obj
        type(avd_b)             ::r
        r%v = cosh(obj%v)
    end function cosh_d0

    pure function cosh_d1(obj) result(r)
        type(avd_d1), intent(in) :: obj
        type(avd_d1) :: r
        r = Q1_f(cosh_f, obj)
    end function cosh_d1

    pure function cosh_d2(obj) result(r)
        type(avd_d2), intent(in) :: obj
        type(avd_d2)             ::r
        r = Q2_f(cosh_f,obj)
    end function cosh_d2

    pure function cosh_d3(obj) result(r)
        type(avd_d3), intent(in) :: obj
        type(avd_d3)             ::r
        r = Q3_f(cosh_f,obj)
    end function cosh_d3

    pure function cosh_d4(obj) result(r)
        type(avd_d4), intent(in) :: obj
        type(avd_d4)             ::r
        r = Q4_f(cosh_f,obj)
    end function cosh_d4

    pure function tanh_d0(obj) result(r)
        type(avd_b), intent(in) :: obj
        type(avd_b)             ::r
        r%v = tanh(obj%v)
    end function tanh_d0

    pure function tanh_d1(obj) result(r)
        type(avd_d1), intent(in) :: obj
        type(avd_d1) :: r
        r = Q1_f(tanh_f, obj)
    end function tanh_d1

    pure function tanh_d2(obj) result(r)
        type(avd_d2), intent(in) :: obj
        type(avd_d2)             ::r
        r = Q2_f(tanh_f,obj)
    end function tanh_d2

    pure function tanh_d3(obj) result(r)
        type(avd_d3), intent(in) :: obj
        type(avd_d3)             ::r
        r = Q3_f(tanh_f,obj)
    end function tanh_d3

    pure function tanh_d4(obj) result(r)
        type(avd_d4), intent(in) :: obj
        type(avd_d4)             ::r
        r = Q4_f(tanh_f,obj)
    end function tanh_d4

    pure function exp_d0(obj) result(r)
        type(avd_b), intent(in) :: obj
        type(avd_b)             ::r
        r%v = exp(obj%v)
    end function exp_d0

    pure function exp_d1(obj) result(r)
        type(avd_d1), intent(in) :: obj
        type(avd_d1)             ::r
        r = Q1_f(exp_f,obj)
    end function exp_d1

    pure function exp_d2(obj) result(r)
        type(avd_d2), intent(in) :: obj
        type(avd_d2)             ::r
        r = Q2_f(exp_f,obj)
    end function exp_d2

    pure function exp_d3(obj) result(r)
        type(avd_d3), intent(in) :: obj
        type(avd_d3)             ::r
        r = Q3_f(exp_f,obj)
    end function exp_d3

    pure function exp_d4(obj) result(r)
        type(avd_d4), intent(in) :: obj
        type(avd_d4)             ::r
        r = Q4_f(exp_f,obj)
    end function exp_d4

    pure function log_d0(obj) result(r)
        type(avd_b), intent(in) :: obj
        type(avd_b)             ::r
        r%v = log(obj%v)
    end function log_d0

    pure function log_d1(obj) result(r)
        type(avd_d1), intent(in) :: obj
        type(avd_d1)             ::r
        r = Q1_f(log_f,obj)
    end function log_d1

    pure function log_d2(obj) result(r)
        type(avd_d2), intent(in) :: obj
        type(avd_d2)             ::r
        r = Q2_f(log_f,obj)
    end function log_d2

    pure function log_d3(obj) result(r)
        type(avd_d3), intent(in) :: obj
        type(avd_d3)             ::r
        r = Q3_f(log_f,obj)
    end function log_d3

    pure function log_d4(obj) result(r)
        type(avd_d4), intent(in) :: obj
        type(avd_d4)             ::r
        r = Q4_f(log_f,obj)
    end function log_d4

    pure function log10_d0(obj) result(r)
        type(avd_b), intent(in) :: obj
        type(avd_b)             ::r
        r%v = log10(obj%v)
    end function log10_d0

    pure function log10_d1(obj) result(r)
        type(avd_d1), intent(in) :: obj
        type(avd_d1)             ::r
        r = Q1_f(log10_f,obj)
    end function log10_d1

    pure function log10_d2(obj) result(r)
        type(avd_d2), intent(in) :: obj
        type(avd_d2)             ::r
        r = Q2_f(log10_f,obj)
    end function log10_d2

    pure function log10_d3(obj) result(r)
        type(avd_d3), intent(in) :: obj
        type(avd_d3)             ::r
        r = Q3_f(log10_f,obj)
    end function log10_d3

    pure function log10_d4(obj) result(r)
        type(avd_d4), intent(in) :: obj
        type(avd_d4)             ::r
        r = Q4_f(log10_f,obj)
    end function log10_d4

    pure function asin_d0(obj) result(r)
        type(avd_b), intent(in) :: obj
        type(avd_b) :: r
        r%v = asin(obj%v)
    end function asin_d0

    pure function asin_d1(obj) result(r)
        type(avd_d1), intent(in) :: obj
        type(avd_d1) :: r
        r = Q1_f(asin_f, obj)
    end function asin_d1

    pure function asin_d2(obj) result(r)
        type(avd_d2), intent(in) :: obj
        type(avd_d2) :: r
        r = Q2_f(asin_f, obj)
    end function asin_d2

    pure function asin_d3(obj) result(r)
        type(avd_d3), intent(in) :: obj
        type(avd_d3) :: r
        r = Q3_f(asin_f, obj)
    end function asin_d3

    pure function asin_d4(obj) result(r)
        type(avd_d4), intent(in) :: obj
        type(avd_d4) :: r
        r = Q4_f(asin_f, obj)
    end function asin_d4

    pure function acos_d0(obj) result(r)
        type(avd_b), intent(in) :: obj
        type(avd_b) :: r
        r%v = acos(obj%v)
    end function acos_d0

    pure function acos_d1(obj) result(r)
        type(avd_d1), intent(in) :: obj
        type(avd_d1) :: r
        r = Q1_f(acos_f, obj)
    end function acos_d1

    pure function acos_d2(obj) result(r)
        type(avd_d2), intent(in) :: obj
        type(avd_d2) :: r
        r = Q2_f(acos_f, obj)
    end function acos_d2

    pure function acos_d3(obj) result(r)
        type(avd_d3), intent(in) :: obj
        type(avd_d3) :: r
        r = Q3_f(acos_f, obj)
    end function acos_d3

    pure function acos_d4(obj) result(r)
        type(avd_d4), intent(in) :: obj
        type(avd_d4) :: r
        r = Q4_f(acos_f, obj)
    end function acos_d4

    pure function atan_d0(obj) result(r)
        type(avd_b), intent(in) :: obj
        type(avd_b) :: r
        r%v = atan(obj%v)
    end function atan_d0

    pure function atan_d1(obj) result(r)
        type(avd_d1), intent(in) :: obj
        type(avd_d1) :: r
        r = Q1_f(atan_f, obj)
    end function atan_d1

    pure function atan_d2(obj) result(r)
        type(avd_d2), intent(in) :: obj
        type(avd_d2) :: r
        r = Q2_f(atan_f, obj)
    end function atan_d2

    pure function atan_d3(obj) result(r)
        type(avd_d3), intent(in) :: obj
        type(avd_d3) :: r
        r = Q3_f(atan_f, obj)
    end function atan_d3

    pure function atan_d4(obj) result(r)
        type(avd_d4), intent(in) :: obj
        type(avd_d4) :: r
        r = Q4_f(atan_f, obj)
    end function atan_d4

    pure function abs_d0(obj) result(r)
        type(avd_b), intent(in) :: obj
        type(avd_b) :: r
        r%v = abs(obj%v)
    end function abs_d0

    pure function abs_d1(obj) result(r)
        type(avd_d1), intent(in) :: obj
        type(avd_d1) :: r
        r = Q1_f(abs_f, obj)
    end function abs_d1

    pure function abs_d2(obj) result(r)
        type(avd_d2), intent(in) :: obj
        type(avd_d2) :: r
        r = Q2_f(abs_f, obj)
    end function abs_d2

    pure function abs_d3(obj) result(r)
        type(avd_d3), intent(in) :: obj
        type(avd_d3) :: r
        r = Q3_f(abs_f, obj)
    end function abs_d3

    pure function abs_d4(obj) result(r)
        type(avd_d4), intent(in) :: obj
        type(avd_d4) :: r
        r = Q4_f(abs_f, obj)
    end function abs_d4

    ! atan2(y, x). Away from the origin its derivatives are those of
    ! atan(y/x), or equally of -atan(x/y); the better conditioned of the two
    ! supplies them and the value is the intrinsic's, so every quadrant and
    ! both axes are covered. At the origin the derivatives are NaN.
    pure function atan2_d0_d0(y, x) result(r)
        type(avd_b), intent(in) :: y, x
        type(avd_b) :: r
        r%v = atan2(y%v, x%v)
    end function atan2_d0_d0

    pure function atan2_d0_r(y, x) result(r)
        type(avd_b), intent(in) :: y
        real(8), intent(in)     :: x
        type(avd_b) :: r
        r%v = atan2(y%v, x)
    end function atan2_d0_r

    pure function atan2_r_d0(y, x) result(r)
        real(8), intent(in)     :: y
        type(avd_b), intent(in) :: x
        type(avd_b) :: r
        r%v = atan2(y, x%v)
    end function atan2_r_d0

    pure function atan2_d1_d1(y, x) result(r)
        type(avd_d1), intent(in) :: y, x
        type(avd_d1) :: r
        if (x%v == 0 .and. y%v == 0) then
            r = x*ieee_value(1.0d0, ieee_quiet_nan)
        else if (abs(x%v) >= abs(y%v)) then
            r = atan(y/x)
        else
            r = -atan(x/y)
        end if
        r%v = atan2(y%v, x%v)
    end function atan2_d1_d1

    pure function atan2_d1_r(y, x) result(r)
        type(avd_d1), intent(in) :: y
        real(8), intent(in)      :: x
        type(avd_d1) :: r
        r = atan2(y, avd_d1(x, 0.0d0))
    end function atan2_d1_r

    pure function atan2_r_d1(y, x) result(r)
        real(8), intent(in)      :: y
        type(avd_d1), intent(in) :: x
        type(avd_d1) :: r
        r = atan2(avd_d1(y, 0.0d0), x)
    end function atan2_r_d1

    pure function atan2_d2_d2(y, x) result(r)
        type(avd_d2), intent(in) :: y, x
        type(avd_d2) :: r
        if (x%v == 0 .and. y%v == 0) then
            r = x*ieee_value(1.0d0, ieee_quiet_nan)
        else if (abs(x%v) >= abs(y%v)) then
            r = atan(y/x)
        else
            r = -atan(x/y)
        end if
        r%v = atan2(y%v, x%v)
    end function atan2_d2_d2

    pure function atan2_d2_r(y, x) result(r)
        type(avd_d2), intent(in) :: y
        real(8), intent(in)      :: x
        type(avd_d2) :: r
        r = atan2(y, avd_d2(x, 0.0d0, 0.0d0))
    end function atan2_d2_r

    pure function atan2_r_d2(y, x) result(r)
        real(8), intent(in)      :: y
        type(avd_d2), intent(in) :: x
        type(avd_d2) :: r
        r = atan2(avd_d2(y, 0.0d0, 0.0d0), x)
    end function atan2_r_d2

    pure function atan2_d3_d3(y, x) result(r)
        type(avd_d3), intent(in) :: y, x
        type(avd_d3) :: r
        if (x%v == 0 .and. y%v == 0) then
            r = x*ieee_value(1.0d0, ieee_quiet_nan)
        else if (abs(x%v) >= abs(y%v)) then
            r = atan(y/x)
        else
            r = -atan(x/y)
        end if
        r%v = atan2(y%v, x%v)
    end function atan2_d3_d3

    pure function atan2_d3_r(y, x) result(r)
        type(avd_d3), intent(in) :: y
        real(8), intent(in)      :: x
        type(avd_d3) :: r
        r = atan2(y, avd_d3(x, 0.0d0, 0.0d0, 0.0d0))
    end function atan2_d3_r

    pure function atan2_r_d3(y, x) result(r)
        real(8), intent(in)      :: y
        type(avd_d3), intent(in) :: x
        type(avd_d3) :: r
        r = atan2(avd_d3(y, 0.0d0, 0.0d0, 0.0d0), x)
    end function atan2_r_d3

    pure function atan2_d4_d4(y, x) result(r)
        type(avd_d4), intent(in) :: y, x
        type(avd_d4) :: r
        if (x%v == 0 .and. y%v == 0) then
            r = x*ieee_value(1.0d0, ieee_quiet_nan)
        else if (abs(x%v) >= abs(y%v)) then
            r = atan(y/x)
        else
            r = -atan(x/y)
        end if
        r%v = atan2(y%v, x%v)
    end function atan2_d4_d4

    pure function atan2_d4_r(y, x) result(r)
        type(avd_d4), intent(in) :: y
        real(8), intent(in)      :: x
        type(avd_d4) :: r
        r = atan2(y, avd_d4(x, 0.0d0, 0.0d0, 0.0d0, 0.0d0))
    end function atan2_d4_r

    pure function atan2_r_d4(y, x) result(r)
        real(8), intent(in)      :: y
        type(avd_d4), intent(in) :: x
        type(avd_d4) :: r
        r = atan2(avd_d4(y, 0.0d0, 0.0d0, 0.0d0, 0.0d0), x)
    end function atan2_r_d4

    pure function avd1_equals_avd1(this, a) result(r)
        logical :: r
        class(avd_d1), intent(in) :: this
        type(avd_d1), intent(in) :: a
        r =  (abs(this%v - a%v) < 1.0e-6 .and. abs(this%d1 - a%d1) < 1.0e-6)
    end function avd1_equals_avd1

    pure function avd2_equals_avd2(this, a) result(r)
        logical :: r
        class(avd_d2), intent(in) :: this
        type(avd_d2), intent(in) :: a
        r =  (this%avd_d1 == a%avd_d1) .and. abs(this%d2 - a%d2) < 1.0e-6
    end function avd2_equals_avd2

    pure function avd3_equals_avd3(this, a) result(r)
        logical :: r
        class(avd_d3), intent(in) :: this
        type(avd_d3), intent(in) :: a
        r =  (this%avd_d2 == a%avd_d2) .and. abs(this%d3 - a%d3) < 1.0e-6
    end function avd3_equals_avd3

    pure function avd4_equals_avd4(this, a) result(r)
        logical :: r
        class(avd_d4), intent(in) :: this
        type(avd_d4), intent(in) :: a
        r =  (this%avd_d3 == a%avd_d3) .and. abs(this%d4 - a%d4) < 1.0e-6
    end function avd4_equals_avd4

    subroutine print_avd_d2(this, str)
        class(avd_d2), intent(in) :: this
        character(len=*), intent(in)  :: str
        write(*,'(a)') str//num_str(this%v,'(f0.4)')//':'//num_str(this%d1,'(f0.4)')// &
                       ','//num_str(this%d2,'(f0.4)')
    end subroutine print_avd_d2

    !> One number as text: the fixed format ffmt for ordinary magnitudes,
    !> exponent form for anything too large for it (or not finite), so the
    !> write can never overrun its buffer.
    pure function num_str(x, ffmt) result(r)
        real(8), intent(in)          :: x
        character(len=*), intent(in) :: ffmt
        character(len=:), allocatable :: r
        character(len=40) :: buff
        integer :: ios
        ios = 1
        if (abs(x) < 1.0d15) write(buff,fmt=ffmt,iostat=ios) x
        if (ios /= 0) write(buff,fmt='(es15.6e3)',iostat=ios) x
        if (ios /= 0) buff = '?'
        r = trim(adjustl(buff))
    end function num_str

    pure function as_string_d1(this) result(r)
        class(avd_d1), intent(in) :: this
        character(len=:), allocatable :: r
        r = '['//num_str(this%v,'(f0.6)')//':'//num_str(this%d1,'(f0.6)')//']'
    end function as_string_d1

    pure function as_string_d2(this) result(r)
        class(avd_d2), intent(in) :: this
        character(len=:), allocatable :: r
        r = '['//num_str(this%v,'(f0.6)')//':'//num_str(this%d1,'(f0.6)')// &
            ','//num_str(this%d2,'(f0.6)')//']'
    end function as_string_d2

    pure function as_string_d3(this) result(r)
        class(avd_d3), intent(in) :: this
        character(len=:), allocatable :: r
        r = '['//num_str(this%v,'(f0.6)')//':'//num_str(this%d1,'(f0.6)')// &
            ','//num_str(this%d2,'(f0.6)')//','//num_str(this%d3,'(f0.6)')//']'
    end function as_string_d3

    pure function as_string_d4(this) result(r)
        class(avd_d4), intent(in) :: this
        character(len=:), allocatable :: r
        r = '['//num_str(this%v,'(f0.6)')//':'//num_str(this%d1,'(f0.6)')// &
            ','//num_str(this%d2,'(f0.6)')//','//num_str(this%d3,'(f0.6)')// &
            ','//num_str(this%d4,'(f0.6)')//']'
    end function as_string_d4
    
    ! Times - d0  =============================================================

    pure function i_times_d0(this, a) result(r)
        type(avd_b), intent(in) :: this
        integer, intent(in)       :: a
        type(avd_b) :: r
        r%v = this%v * a
    end function i_times_d0

    pure function r_times_d0(this, a) result(r)
        type(avd_b), intent(in) :: this
        real(8), intent(in)       :: a
        type(avd_b) :: r
        r%v = this%v * a
    end function r_times_d0

    pure function d0_times_i(a, obj) result(r)
        type(avd_b), intent(in) :: obj
        integer, intent(in)       :: a
        type(avd_b) :: r
        r = obj*a
    end function d0_times_i

    pure function d0_times_r(a, obj) result(r)
        type(avd_b), intent(in) :: obj
        real(8), intent(in)       :: a
        type(avd_b) :: r
        r = obj*a
    end function d0_times_r

    ! Times - d1  =============================================================
    
    pure function i_times_d1(this, a) result(r)
        type(avd_d1), intent(in) :: this
        integer, intent(in)       :: a
        type(avd_d1) :: r
        r%v = this%v * a
        r%d1 = this%d1 * a
    end function i_times_d1

    pure function r_times_d1(this, a) result(r)
        type(avd_d1), intent(in) :: this
        real(8), intent(in)       :: a
        type(avd_d1) :: r
        r%v = this%v * a
        r%d1 = this%d1 * a
    end function r_times_d1

    pure function d1_times_i(a, obj) result(r)
        type(avd_d1), intent(in) :: obj
        integer, intent(in)       :: a
        type(avd_d1) :: r
        r = obj*a
    end function d1_times_i

    pure function d1_times_r(a, obj) result(r)
        type(avd_d1), intent(in) :: obj
        real(8), intent(in)       :: a
        type(avd_d1) :: r
        r = obj*a
    end function d1_times_r

    ! Times - d2  =============================================================

    pure function i_times_d2(this, a) result(r)
        type(avd_d2), intent(in) :: this
        integer, intent(in)       :: a
        type(avd_d2) :: r
        r%avd_d1 = this%avd_d1 * a
        r%d2 = this%d2 * a
    end function i_times_d2

    pure function r_times_d2(this, a) result(r)
        type(avd_d2), intent(in) :: this
        real(8), intent(in)       :: a
        type(avd_d2) :: r
        r%avd_d1 = this%avd_d1 * a
        r%d2 = this%d2 * a
    end function r_times_d2

    pure function d2_times_i(a, obj) result(r)
        type(avd_d2), intent(in) :: obj
        integer, intent(in)       :: a
        type(avd_d2) :: r
        r = obj*a
    end function d2_times_i

    pure function d2_times_r(a, obj) result(r)
        type(avd_d2), intent(in) :: obj
        real(8), intent(in)       :: a
        type(avd_d2) :: r
        r = obj*a
    end function d2_times_r

    ! Times - d3  =============================================================

    pure function i_times_d3(this, a) result(r)
        type(avd_d3), intent(in) :: this
        integer, intent(in)       :: a
        type(avd_d3) :: r
        r%avd_d2 = this%avd_d2 * a
        r%d3 = this%d3 * a
    end function i_times_d3

    pure function r_times_d3(this, a) result(r)
        type(avd_d3), intent(in) :: this
        real(8), intent(in)       :: a
        type(avd_d3) :: r
        r%avd_d2 = this%avd_d2 * a
        r%d3 = this%d3 * a
    end function r_times_d3

    pure function d3_times_i(a, obj) result(r)
        type(avd_d3), intent(in) :: obj
        integer, intent(in)       :: a
        type(avd_d3) :: r
        r = obj*a
    end function d3_times_i

    pure function d3_times_r(a, obj) result(r)
        type(avd_d3), intent(in) :: obj
        real(8), intent(in)       :: a
        type(avd_d3) :: r
        r = obj*a
    end function d3_times_r

    ! Times - d4  =============================================================

    pure function i_times_d4(this, a) result(r)
        type(avd_d4), intent(in) :: this
        integer, intent(in)       :: a
        type(avd_d4) :: r
        r%avd_d3 = this%avd_d3 * a
        r%d4 = this%d4 * a
    end function i_times_d4

    pure function r_times_d4(this, a) result(r)
        type(avd_d4), intent(in) :: this
        real(8), intent(in)       :: a
        type(avd_d4) :: r
        r%avd_d3 = this%avd_d3 * a
        r%d4 = this%d4 * a
    end function r_times_d4

    pure function d4_times_i(a, obj) result(r)
        type(avd_d4), intent(in) :: obj
        integer, intent(in)       :: a
        type(avd_d4) :: r
        r = obj*a
    end function d4_times_i

    pure function d4_times_r(a, obj) result(r)
        type(avd_d4), intent(in) :: obj
        real(8), intent(in)       :: a
        type(avd_d4) :: r
        r = obj*a
    end function d4_times_r

    ! minus  d0  =================================================================

    pure function d0_minus_d0(a, b) result(r)
        type(avd_b) :: r
        type(avd_b), intent(in) :: a, b
        r%v = a%v - b%v
    end function d0_minus_d0

    pure function minus_d0(this) result(r)
        type(avd_b), intent(in) :: this
        type(avd_b) :: r
        r%v = -this%v
    end function minus_d0

    pure function i_minus_d0(a, obj) result(r)
        type(avd_b), intent(in) :: obj
        integer, intent(in)     :: a
        type(avd_b) :: r
        r%v = a - obj%v
    end function i_minus_d0

    pure function r_minus_d0(a, obj) result(r)
        type(avd_b), intent(in) :: obj
        real(8), intent(in)     :: a
        type(avd_b) :: r
        r%v = a - obj%v
    end function r_minus_d0

    pure function d0_minus_i(obj, a) result(r)
        type(avd_b), intent(in) :: obj
        integer, intent(in)     :: a
        type(avd_b) :: r
        r = -(a - obj)
    end function d0_minus_i

    pure function d0_minus_r(obj, a) result(r)
        type(avd_b), intent(in) :: obj
        real(8), intent(in)     :: a
        type(avd_b) :: r
        r = -(a - obj)
    end function d0_minus_r
    
    ! minus  d1  =================================================================

    pure function d1_minus_d1(a, b) result(r)
        type(avd_d1) :: r
        type(avd_d1), intent(in) :: a, b
        r%avd_b = a%avd_b - b%avd_b
        r%d1 = a%d1 - b%d1
    end function d1_minus_d1

    pure function minus_d1(this) result(r)
        type(avd_d1), intent(in) :: this
        type(avd_d1) :: r
        r%v = -this%v
        r%d1 = -this%d1
    end function minus_d1

    pure function i_minus_d1(this, a) result(r)
        type(avd_d1), intent(in) :: this
        integer, intent(in)       :: a
        type(avd_d1) :: r
        r%v = this%v - a
        r%d1 = this%d1
    end function i_minus_d1

    pure function r_minus_d1(this, a) result(r)
        type(avd_d1), intent(in) :: this
        real(8), intent(in)       :: a
        type(avd_d1) :: r
        r%v = this%v - a
        r%d1 = this%d1
    end function r_minus_d1

    pure function d1_minus_i(a, obj) result(r)
        type(avd_d1), intent(in) :: obj
        integer, intent(in)       :: a
        type(avd_d1) :: r
        r%v = a - obj%v
        r%d1 = -obj%d1
    end function d1_minus_i

    pure function d1_minus_r(a, obj) result(r)
        type(avd_d1), intent(in) :: obj
        real(8), intent(in)       :: a
        type(avd_d1) :: r
        r%v = a - obj%v
        r%d1 = -obj%d1
    end function d1_minus_r

    ! minus  d2  =================================================================

    pure function d2_minus_d2(a, b) result(r)
        type(avd_d2) :: r
        type(avd_d2), intent(in) :: a, b
        r%avd_d1 = a%avd_d1 - b%avd_d1
        r%d2 = a%d2 - b%d2
    end function d2_minus_d2

    pure function minus_d2(this) result(r)
        type(avd_d2), intent(in) :: this
        type(avd_d2) :: r
        r%avd_d1 = -this%avd_d1
        r%d2 = -this%d2
    end function minus_d2

    pure function i_minus_d2(a, obj) result(r)
        type(avd_d2), intent(in) :: obj
        integer, intent(in)       :: a
        type(avd_d2) :: r
        r%avd_d1 = a - obj%avd_d1
        r%d2 = -obj%d2
    end function i_minus_d2

    pure function r_minus_d2(a, obj) result(r)
        type(avd_d2), intent(in) :: obj
        real(8), intent(in)      :: a
        type(avd_d2) :: r
        r%avd_d1 = a - obj%avd_d1
        r%d2 = -obj%d2
    end function r_minus_d2

    pure function d2_minus_i(obj, a) result(r)
        type(avd_d2), intent(in) :: obj
        integer, intent(in)       :: a
        type(avd_d2) :: r
        r = -(a - obj)
    end function d2_minus_i

    pure function d2_minus_r(obj, a) result(r)
        type(avd_d2), intent(in) :: obj
        real(8), intent(in)       :: a
        type(avd_d2) :: r
        r = -(a - obj)
    end function d2_minus_r

    ! minus  d3  =================================================================

    pure function d3_minus_d3(a, b) result(r)
        type(avd_d3) :: r
        type(avd_d3), intent(in) :: a, b
        r%avd_d2 = a%avd_d2 - b%avd_d2
        r%d3 = a%d3 - b%d3
    end function d3_minus_d3

    pure function minus_d3(this) result(r)
        type(avd_d3), intent(in) :: this
        type(avd_d3) :: r
        r%avd_d2 = -this%avd_d2
        r%d3 = -this%d3
    end function minus_d3

    pure function i_minus_d3(a, obj) result(r)
        type(avd_d3), intent(in) :: obj
        integer, intent(in)      :: a
        type(avd_d3) :: r
        r%avd_d2 = a - obj%avd_d2
        r%d3 = -obj%d3
    end function i_minus_d3

    pure function r_minus_d3(a, obj) result(r)
        type(avd_d3), intent(in) :: obj
        real(8), intent(in)       :: a
        type(avd_d3) :: r
        r%avd_d2 = a - obj%avd_d2
        r%d3 = -obj%d3
    end function r_minus_d3

    pure function d3_minus_i(obj, a) result(r)
        type(avd_d3), intent(in) :: obj
        integer, intent(in)       :: a
        type(avd_d3) :: r
        r = -(a - obj)
    end function d3_minus_i

    pure function d3_minus_r(obj, a) result(r)
        type(avd_d3), intent(in) :: obj
        real(8), intent(in)       :: a
        type(avd_d3) :: r
        r = -(a - obj)
    end function d3_minus_r

    ! minus  d4  =================================================================

    pure function d4_minus_d4(a, b) result(r)
        type(avd_d4) :: r
        type(avd_d4), intent(in) :: a, b
        r%avd_d3 = a%avd_d3 - b%avd_d3
        r%d4 = a%d4 - b%d4
    end function d4_minus_d4

    pure function minus_d4(this) result(r)
        type(avd_d4), intent(in) :: this
        type(avd_d4) :: r
        r%avd_d3 = -this%avd_d3
        r%d4 = -this%d4
    end function minus_d4

    pure function i_minus_d4(a, obj) result(r)
        type(avd_d4), intent(in) :: obj
        integer, intent(in)      :: a
        type(avd_d4) :: r
        r%avd_d3 = a - obj%avd_d3
        r%d4 = -obj%d4
    end function i_minus_d4

    pure function r_minus_d4(a, obj) result(r)
        type(avd_d4), intent(in) :: obj
        real(8), intent(in)      :: a
        type(avd_d4) :: r
        r%avd_d3 = a - obj%avd_d3
        r%d4 = -obj%d4
    end function r_minus_d4

    pure function d4_minus_i(obj, a) result(r)
        type(avd_d4), intent(in) :: obj
        integer, intent(in)       :: a
        type(avd_d4) :: r
        r = -(a - obj)
    end function d4_minus_i

    pure function d4_minus_r(obj, a) result(r)
        type(avd_d4), intent(in) :: obj
        real(8), intent(in)       :: a
        type(avd_d4) :: r
        r = -(a - obj)
    end function d4_minus_r

    ! set  =================================================================
    ! Assigning a real makes the independent variable at that value:
    ! d1 = 1 and the higher derivatives zero, whatever was held before.
    pure subroutine set_v(this, v)
        type(avd_b), intent(inout) :: this
        real(8), intent(in)        :: v
        this%v = v
    end subroutine set_v

    pure subroutine set_v_d1(this, v)
        type(avd_d1), intent(inout) :: this
        real(8), intent(in)         :: v
        this%v  = v
        this%d1 = 1
    end subroutine set_v_d1

    pure subroutine set_v_d2(this, v)
        type(avd_d2), intent(inout) :: this
        real(8), intent(in)         :: v
        this%v  = v
        this%d1 = 1
        this%d2 = 0
    end subroutine set_v_d2

    pure subroutine set_v_d3(this, v)
        type(avd_d3), intent(inout) :: this
        real(8), intent(in)         :: v
        this%v  = v
        this%d1 = 1
        this%d2 = 0
        this%d3 = 0
    end subroutine set_v_d3

    pure subroutine set_v_d4(this, v)
        type(avd_d4), intent(inout) :: this
        real(8), intent(in)         :: v
        this%v  = v
        this%d1 = 1
        this%d2 = 0
        this%d3 = 0
        this%d4 = 0
    end subroutine set_v_d4

    pure subroutine set_d1_from_d2(this, v)
        type(avd_d1), intent(inout) :: this
        type(avd_d2), intent(in)    :: v
        this%v = v%v
        this%d1 = v%d1
    end subroutine set_d1_from_d2

    pure subroutine set_d2_from_d3(this, v)
        type(avd_d2), intent(inout) :: this
        type(avd_d3), intent(in)    :: v
        this%avd_d1 = avd_d1(v%v,v%d1)
        this%d2 = v%d2
    end subroutine set_d2_from_d3

    pure subroutine set_d3_from_d4(this, v)
        type(avd_d3), intent(inout) :: this
        type(avd_d4), intent(in)    :: v
        this%avd_d2 = avd_d2(v%v,v%d1,v%d2)
        this%d3 = v%d3
    end subroutine set_d3_from_d4

    pure subroutine set_from_avd1(this, v)
        class(avd_d1), intent(inout) :: this
        type(avd_d1), intent(in)    :: v
        this%v = v%v
        this%d1 = v%d1
    end subroutine set_from_avd1

    pure subroutine set_from_avd2(this, v)
        class(avd_d2), intent(inout) :: this
        type(avd_d2), intent(in)    :: v
        this%avd_d1 = avd_d1(v%v,v%d1)
        this%d2 = v%d2
    end subroutine set_from_avd2

    pure subroutine set_from_avd3(this, v)
        class(avd_d3), intent(inout) :: this
        type(avd_d3), intent(in)    :: v
        this%avd_d2 = avd_d2(v%v,v%d1,v%d2)
        this%d3 = v%d3
    end subroutine set_from_avd3

    pure subroutine set_from_avd4(this, v)
        class(avd_d4), intent(inout) :: this
        type(avd_d4), intent(in)    :: v
        this%avd_d3 = avd_d3(v%v,v%d1,v%d2,v%d3)
        this%d4 = v%d4
    end subroutine set_from_avd4

    ! Power =================================================================
    pure function d0_pow_i(obj, n) result(r)
        type(avd_b) :: r
        type(avd_b), intent(in) :: obj
        integer, intent(in)     :: n
        r%v = obj%v**n
    end function d0_pow_i

    pure function d0_pow_r(obj, x) result(r)
        type(avd_b) :: r
        type(avd_b), intent(in) :: obj
        real(8), intent(in)     :: x
        r%v = obj%v**x
    end function d0_pow_r
    
    pure function i_pow_d0(n, obj) result(r)
        type(avd_b) :: r
        type(avd_b), intent(in) :: obj
        integer, intent(in)     :: n
        r%v = n**obj%v
    end function i_pow_d0

    pure function r_pow_d0(x, obj) result(r)
        type(avd_b) :: r
        type(avd_b), intent(in) :: obj
        real(8), intent(in)     :: x
        r%v = x**obj%v
    end function r_pow_d0
    
    !> k-th derivative with respect to v of v**x:
    !> x*(x-1)*...*(x-k+1) * v**(x-k), with k = 0 giving v**x itself.
    !> A zero coefficient gives exactly zero (so a polynomial differentiated
    !> past its degree is 0 at v = 0, not 0*Inf), and an integral x uses an
    !> integer exponent so that a negative base is well defined.
    pure function dpow(v, x, k) result(r)
        real(8) :: r
        real(8), intent(in) :: v, x
        integer, intent(in) :: k
        real(8) :: c
        integer :: i
        c = 1
        do i = 0, k-1
            c = c*(x - i)
        end do
        if (c == 0) then
            r = 0
        else if (x == aint(x) .and. abs(x) < 1.0d9) then
            r = c*v**(int(x) - k)
        else
            r = c*v**(x - k)
        end if
    end function dpow

    pure function d1_pow_i(obj, n) result(r)
        type(avd_d1) :: r
        type(avd_d1), intent(in) :: obj
        integer, intent(in)     :: n
        real(8) :: f1
        r%v = obj%v**n
        f1 = dpow(obj%v,real(n,8),1)
        associate(g1=>obj%d1)
            r%d1 = f1*g1
        end associate
    end function d1_pow_i

    pure function d1_pow_r(obj, x) result(r)
        type(avd_d1) :: r
        type(avd_d1), intent(in) :: obj
        real(8), intent(in)     :: x
        real(8) :: f1
        r%v = dpow(obj%v,x,0)
        f1 = dpow(obj%v,x,1)
        associate(g1=>obj%d1)
            r%d1 = f1*g1
        end associate
    end function d1_pow_r
   
    pure function i_pow_d1(n, obj) result(r)
        type(avd_d1) :: r
        type(avd_d1), intent(in) :: obj
        integer, intent(in)     :: n
        real(8) :: f1
        r%v = n**obj%v
        f1 = log(real(n,8))*n**obj%v
        associate(g1=>obj%d1)
            r%d1 = f1*g1
        end associate
    end function i_pow_d1

    pure function r_pow_d1(x, obj) result(r)
        type(avd_d1) :: r
        type(avd_d1), intent(in) :: obj
        real(8), intent(in)     :: x
        real(8) :: f1
        r%v = x**obj%v
        f1 = log(x)*x**obj%v
        associate(g1=>obj%d1)
            r%d1 = f1*g1
        end associate
    end function r_pow_d1

    pure function d2_pow_i(obj, n) result(r)
        type(avd_d2) :: r
        type(avd_d2), intent(in) :: obj
        integer, intent(in)     :: n
        r = d2_pow_r(obj,real(n,8))
    end function d2_pow_i

    pure function d2_pow_r(obj, x) result(r)
        type(avd_d2) :: r
        type(avd_d2), intent(in) :: obj
        real(8), intent(in)     :: x
        real(8) :: f1, f2
        r%avd_d1 = obj%avd_d1**x
        f1 = dpow(obj%v,x,1)
        f2 = dpow(obj%v,x,2)
        associate(g1=>obj%d1, g2=>obj%d2)
            r%d2 = f2*g1**2 + f1*g2
        end associate
    end function d2_pow_r

    pure function i_pow_d2(n, obj) result(r)
        type(avd_d2) :: r
        type(avd_d2), intent(in) :: obj
        integer, intent(in)     :: n
        r = r_pow_d2(real(n,8),obj)
    end function i_pow_d2

    pure function r_pow_d2(x, obj) result(r)
        type(avd_d2) :: r
        type(avd_d2), intent(in) :: obj
        real(8), intent(in)     :: x
        real(8) :: f1, f2
        r%avd_d1 = x**obj%avd_d1
        f1 = log(x)*x**obj%v
        f2 = log(x)**2*x**obj%v
        associate(g1=>obj%d1, g2=>obj%d2)
            r%d2 = f2*g1**2 + f1*g2
        end associate
    end function r_pow_d2

    pure function d3_pow_i(obj, n) result(r)
        type(avd_d3) :: r
        type(avd_d3), intent(in) :: obj
        integer, intent(in)      :: n
        r = obj**(real(n,8))
    end function d3_pow_i

    pure function d3_pow_r(obj, x) result(r)
        type(avd_d3) :: r
        type(avd_d3), intent(in) :: obj
        real(8), intent(in)     :: x
        real(8) :: f1, f2, f3
        r%avd_d2 = obj%avd_d2**x
        f1 = dpow(obj%v,x,1)
        f2 = dpow(obj%v,x,2)
        f3 = dpow(obj%v,x,3)
        associate(g1=>obj%d1, g2=>obj%d2, g3=>obj%d3)
            r%d3 = f3*g1**3 + 3*g1*g2*f2 + f1*g3
        end associate
    end function d3_pow_r
    
    pure function d4_pow_i(obj, n) result(r)
        type(avd_d4) :: r
        type(avd_d4), intent(in) :: obj
        integer, intent(in)     :: n
        r = obj**(real(n,8))
   end function d4_pow_i

    pure function d4_pow_r(obj, x) result(r)
        type(avd_d4) :: r
        type(avd_d4), intent(in) :: obj
        real(8), intent(in)     :: x
        real(8) :: f1, f2, f3, f4
        r%avd_d3 = obj%avd_d3**x
        f1 = dpow(obj%v,x,1)
        f2 = dpow(obj%v,x,2)
        f3 = dpow(obj%v,x,3)
        f4 = dpow(obj%v,x,4)
        associate(g1=>obj%d1, g2=>obj%d2, g3=>obj%d3, g4=>obj%d4)
            r%d4 = g4*f1 + 4*g3*g1*f2 + 3*g2**2*f2 + 6*g1**2*g2*f3 + g1**4*f4
        end associate
    end function d4_pow_r

    pure function d1_pow_d1(obj, exp_obj) result(r)
        type(avd_d1) :: r
        type(avd_d1), intent(in) :: obj, exp_obj
        r = exp(exp_obj * log(obj))
    end function d1_pow_d1

    pure function d2_pow_d2(obj, exp_obj) result(r)
        type(avd_d2) :: r
        type(avd_d2), intent(in) :: obj, exp_obj
        r = exp(exp_obj * log(obj))
    end function d2_pow_d2

    pure function d3_pow_d3(obj, exp_obj) result(r)
        type(avd_d3) :: r
        type(avd_d3), intent(in) :: obj, exp_obj
        r = exp(exp_obj * log(obj))
    end function d3_pow_d3

    pure function d4_pow_d4(obj, exp_obj) result(r)
        type(avd_d4) :: r
        type(avd_d4), intent(in) :: obj, exp_obj
        r = exp(exp_obj * log(obj))
    end function d4_pow_d4

    pure function i_pow_d3(n, obj) result(r)
        type(avd_d3) :: r
        type(avd_d3), intent(in) :: obj
        integer, intent(in)     :: n
        r = r_pow_d3(real(n,8), obj)
    end function i_pow_d3

    pure function r_pow_d3(x, obj) result(r)
        type(avd_d3) :: r
        type(avd_d3), intent(in) :: obj
        real(8), intent(in)     :: x
        r = exp(obj * log(x))
    end function r_pow_d3

    pure function i_pow_d4(n, obj) result(r)
        type(avd_d4) :: r
        type(avd_d4), intent(in) :: obj
        integer, intent(in)     :: n
        r = r_pow_d4(real(n,8), obj)
    end function i_pow_d4

    pure function r_pow_d4(x, obj) result(r)
        type(avd_d4) :: r
        type(avd_d4), intent(in) :: obj
        real(8), intent(in)     :: x
        r = exp(obj * log(x))
    end function r_pow_d4

    ! Plus  =================================================================

    pure function d0_plus_d0(a, b) result(r)
        type(avd_b) :: r
        type(avd_b), intent(in) :: a, b
        r%v = a%v + b%v
    end function d0_plus_d0

    pure function d0_plus_i(obj, n) result(r)
        type(avd_b) :: r
        type(avd_b), intent(in) :: obj
        integer, intent(in)     :: n
        r%v = obj%v + n
    end function d0_plus_i

    pure function d0_plus_r(obj, x) result(r)
        type(avd_b) :: r
        type(avd_b), intent(in) :: obj
        real(8), intent(in)     :: x
        r%v = obj%v + x
    end function d0_plus_r

    pure function i_plus_d0(n, obj) result(r)
        type(avd_b) :: r
        type(avd_b), intent(in) :: obj
        integer, intent(in)     :: n
        r%v = obj%v + n
    end function i_plus_d0

    pure function r_plus_d0(x, obj) result(r)
        type(avd_b) :: r
        type(avd_b), intent(in) :: obj
        real(8), intent(in)     :: x
        r%v = obj%v + x
    end function r_plus_d0

    pure function d1_plus_d1(a, b) result(r)
        type(avd_d1) :: r
        type(avd_d1), intent(in) :: a, b
        r%avd_b = a%avd_b + b%avd_b
        r%d1 = a%d1 + b%d1
    end function d1_plus_d1

    pure function d1_plus_i(obj, n) result(r)
        type(avd_d1) :: r
        type(avd_d1), intent(in) :: obj
        integer, intent(in)     :: n
        r%avd_b = obj%avd_b + n
        r%d1 = obj%d1
    end function d1_plus_i

    pure function d1_plus_r(obj, x) result(r)
        type(avd_d1) :: r
        type(avd_d1), intent(in) :: obj
        real(8), intent(in)     :: x
        r%avd_b = obj%avd_b + x
        r%d1 = obj%d1
    end function d1_plus_r

    pure function i_plus_d1(n, obj) result(r)
        type(avd_d1) :: r
        type(avd_d1), intent(in) :: obj
        integer, intent(in)     :: n
        r%avd_b = obj%avd_b + n
        r%d1 = obj%d1
    end function i_plus_d1

    pure function r_plus_d1(x, obj) result(r)
        type(avd_d1) :: r
        type(avd_d1), intent(in) :: obj
        real(8), intent(in)     :: x
        r%avd_b = obj%avd_b + x
        r%d1 = obj%d1
    end function r_plus_d1

    pure function d2_plus_d2(a, b) result(r)
        type(avd_d2) :: r
        type(avd_d2), intent(in) :: a, b
        r%avd_d1 = a%avd_d1 + b%avd_d1
        r%d2 = a%d2 + b%d2
    end function d2_plus_d2

    pure function d2_plus_i(obj, n) result(r)
        type(avd_d2) :: r
        type(avd_d2), intent(in) :: obj
        integer, intent(in)     :: n
        r%avd_d1 = obj%avd_d1 + n
        r%d2 = obj%d2
    end function d2_plus_i

    pure function d2_plus_r(obj, x) result(r)
        type(avd_d2) :: r
        type(avd_d2), intent(in) :: obj
        real(8), intent(in)     :: x
        r%avd_d1 = obj%avd_d1 + x
        r%d2 = obj%d2
    end function d2_plus_r

    pure function i_plus_d2(n, obj) result(r)
        type(avd_d2) :: r
        type(avd_d2), intent(in) :: obj
        integer, intent(in)     :: n
        r%avd_d1 = obj%avd_d1 + n
        r%d2 = obj%d2
    end function i_plus_d2

    pure function r_plus_d2(x, obj) result(r)
        type(avd_d2) :: r
        type(avd_d2), intent(in) :: obj
        real(8), intent(in)     :: x
        r%avd_d1 = obj%avd_d1 + x
        r%d2 = obj%d2
    end function r_plus_d2

    pure function d3_plus_d3(a, b) result(r)
        type(avd_d3) :: r
        type(avd_d3), intent(in) :: a, b
        r%avd_d2 = a%avd_d2 + b%avd_d2
        r%d3 = a%d3 + b%d3
    end function d3_plus_d3

    pure function d3_plus_i(obj, n) result(r)
        type(avd_d3) :: r
        type(avd_d3), intent(in) :: obj
        integer, intent(in)     :: n
        r%avd_d2 = obj%avd_d2 + n
        r%d3 = obj%d3
    end function d3_plus_i

    pure function d3_plus_r(obj, x) result(r)
        type(avd_d3) :: r
        type(avd_d3), intent(in) :: obj
        real(8), intent(in)     :: x
        r%avd_d2 = obj%avd_d2 + x
        r%d3 = obj%d3
    end function d3_plus_r

    pure function i_plus_d3(n, obj) result(r)
        type(avd_d3) :: r
        type(avd_d3), intent(in) :: obj
        integer, intent(in)     :: n
        r%avd_d2 = obj%avd_d2 + n
        r%d3 = obj%d3
    end function i_plus_d3

    pure function r_plus_d3(x, obj) result(r)
        type(avd_d3) :: r
        type(avd_d3), intent(in) :: obj
        real(8), intent(in)     :: x
        r%avd_d2 = obj%avd_d2 + x
        r%d3 = obj%d3
    end function r_plus_d3

    pure function d4_plus_d4(a, b) result(r)
        type(avd_d4) :: r
        type(avd_d4), intent(in) :: a, b
        r%avd_d3 = a%avd_d3 + b%avd_d3
        r%d4 = a%d4 + b%d4
    end function d4_plus_d4

    pure function d4_plus_i(obj, n) result(r)
        type(avd_d4) :: r
        type(avd_d4), intent(in) :: obj
        integer, intent(in)     :: n
        r%avd_d3 = obj%avd_d3 + n
        r%d4 = obj%d4
    end function d4_plus_i

    pure function d4_plus_r(obj, x) result(r)
        type(avd_d4) :: r
        type(avd_d4), intent(in) :: obj
        real(8), intent(in)     :: x
        r%avd_d3 = obj%avd_d3 + x
        r%d4 = obj%d4
    end function d4_plus_r

    pure function i_plus_d4(n, obj) result(r)
        type(avd_d4) :: r
        type(avd_d4), intent(in) :: obj
        integer, intent(in)     :: n
        r%avd_d3 = obj%avd_d3 + n
        r%d4 = obj%d4
    end function i_plus_d4

    pure function r_plus_d4(x, obj) result(r)
        type(avd_d4) :: r
        type(avd_d4), intent(in) :: obj
        real(8), intent(in)     :: x
        r%avd_d3 = obj%avd_d3 + x
        r%d4 = obj%d4
    end function r_plus_d4

end module AVD

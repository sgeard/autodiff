!> Every AVD operator and function at every order.
!>
!> The operands are built directly from two reference jets (value and four
!> derivatives, arbitrary numbers), so each operation is tested on its own.
!> The expected result comes from a small reference implementation here that
!> shares no code with the library: Leibniz's rule for a product and Faa di
!> Bruno's formula for a composition, fed with the textbook derivatives of
!> each elementary function. Results are compared to a relative 1e-12.
module avd_order_tests

    use AVD, T0=>avd_b, T1=>avd_d1, T2=>avd_d2, T3=>avd_d3, T4=>avd_d4

    implicit none
    private
    public :: run_order_tests

    !> Reference jets of the two operands: value, d1 .. d4
    real(8), parameter :: ja(0:4) = [1.3d0,  0.7d0, -0.4d0, 0.9d0, -1.1d0]
    real(8), parameter :: jb(0:4) = [0.8d0, -0.5d0,  0.6d0, 0.3d0, -0.2d0]
    !> The jet of the constant 1
    real(8), parameter :: e0(0:4) = [1.0d0, 0.0d0, 0.0d0, 0.0d0, 0.0d0]

    !> Scalar operands
    integer, parameter :: n = 3
    real(8), parameter :: c = 2.5d0

    real(8), parameter :: tol = 1.0d-12

    integer :: np = 0, nf = 0

    interface chk
        module procedure chk0, chk1, chk2, chk3, chk4
    end interface

contains

    subroutine run_order_tests(npass, nfail)
        integer, intent(inout) :: npass, nfail
        np = 0
        nf = 0
        call orders_0
        call orders_1
        call orders_2
        call orders_3
        call orders_4
        call conversions
        npass = npass + np
        nfail = nfail + nf
    end subroutine run_order_tests

    !> Order 0 carries a value only, and has no d ** d or d / d: its cases
    !> are written out instead of using the shared list
    subroutine orders_0
        type(T0) :: a, b, w
        a = T0(ja(0))
        b = T0(jb(0))
        w = a + n ;  call chk('d + i', w, ja + e0*n)
        w = a + c ;  call chk('d + r', w, ja + e0*c)
        w = n + a ;  call chk('i + d', w, ja + e0*n)
        w = c + a ;  call chk('r + d', w, ja + e0*c)
        w = a + b ;  call chk('d + d', w, ja + jb)
        w = a - n ;  call chk('d - i', w, ja - e0*n)
        w = a - c ;  call chk('d - r', w, ja - e0*c)
        w = n - a ;  call chk('i - d', w, e0*n - ja)
        w = c - a ;  call chk('r - d', w, e0*c - ja)
        w = a - b ;  call chk('d - d', w, ja - jb)
        w = -a    ;  call chk('-d',    w, -ja)
        w = a * n ;  call chk('d * i', w, ja*n)
        w = a * c ;  call chk('d * r', w, ja*c)
        w = n * a ;  call chk('i * d', w, ja*n)
        w = c * a ;  call chk('r * d', w, ja*c)
        w = a * b ;  call chk('d * d', w, jmul(ja, jb))
        w = a / n ;  call chk('d / i', w, ja/n)
        w = a / c ;  call chk('d / r', w, ja/c)
        w = n / a ;  call chk('i / d', w, n*f_pow(ja(0), -1.0d0))
        w = c / a ;  call chk('r / d', w, c*f_pow(ja(0), -1.0d0))
        w = a ** n ;  call chk('d ** i', w, f_pow(ja(0), real(n,8)))
        w = a ** c ;  call chk('d ** r', w, f_pow(ja(0), c))
        w = n ** a ;  call chk('i ** d', w, f_expb(real(n,8), ja(0)))
        w = c ** a ;  call chk('r ** d', w, f_expb(c, ja(0)))
        w = sin(a)   ;  call chk('sin(d)',   w, f_sin(ja(0)))
        w = cos(a)   ;  call chk('cos(d)',   w, f_cos(ja(0)))
        w = tan(a)   ;  call chk('tan(d)',   w, f_tan(ja(0)))
        w = sinh(a)  ;  call chk('sinh(d)',  w, f_sinh(ja(0)))
        w = cosh(a)  ;  call chk('cosh(d)',  w, f_cosh(ja(0)))
        w = tanh(a)  ;  call chk('tanh(d)',  w, f_tanh(ja(0)))
        w = sqrt(a)  ;  call chk('sqrt(d)',  w, f_pow(ja(0), 0.5d0))
        w = exp(a)   ;  call chk('exp(d)',   w, f_expb(exp(1.0d0), ja(0)))
        w = log(a)   ;  call chk('log(d)',   w, f_log(ja(0)))
        w = log10(a) ;  call chk('log10(d)', w, f_log(ja(0))/log(10.0d0))
        w = asin(b)  ;  call chk('asin(d)',  w, f_asin(jb(0)))
        w = acos(b)  ;  call chk('acos(d)',  w, acos(jb(0))*e0)
        w = atan(a)  ;  call chk('atan(d)',  w, f_atan(ja(0)))
        w = atan2(a, -b) ;  call chk('atan2(d, d)', w, atan2(ja(0), -jb(0))*e0)
        w = atan2(a, -c) ;  call chk('atan2(d, r)', w, atan2(ja(0), -c)*e0)
        w = atan2(-c, a) ;  call chk('atan2(r, d)', w, atan2(-c, ja(0))*e0)
        w = abs(-a)  ;  call chk('abs(d)',   w, ja)
        w = 4.5d0    ;  call chk('d = r',    w, 4.5d0*e0)
    end subroutine orders_0

    !> Assignment down one order keeps the leading terms; as_string and
    !> print at the orders the other tests do not reach
    subroutine conversions
        type(T1) :: a1
        type(T2) :: a2
        type(T3) :: a3
        type(T4) :: a4
        a4 = T4(ja(0), ja(1), ja(2), ja(3), ja(4))
        a3 = a4 ;  call chk('d3 = d4', a3, ja)
        a2 = a3 ;  call chk('d2 = d3', a2, ja)
        a1 = a2 ;  call chk('d1 = d2', a1, ja)
        if (a3%as_string() == '[1.300000:.700000,-.400000,.900000]') then
            np = np + 1
            write(*,'(a)') 'passed :: T3 => as_string'
        else
            nf = nf + 1
            write(*,'(a)') 'FAILED :: T3 => as_string => '//a3%as_string()
        end if
        call a2%print('T2 print (by eye): ')

        ! abs at exactly zero: the value is 0 and no derivative exists
        a2 = abs(T2(0.0d0, 1.0d0, 0.5d0))
        if (a2%v == 0 .and. a2%d1 /= a2%d1 .and. a2%d2 /= a2%d2) then
            np = np + 1
            write(*,'(a)') 'passed :: T2 => abs at zero has NaN derivatives'
        else
            nf = nf + 1
            write(*,'(a)') 'FAILED :: T2 => abs at zero has NaN derivatives => '//a2%as_string()
        end if

        ! atan2 at the origin has no derivative
        a2 = atan2(T2(0.0d0, 1.0d0, 0.0d0), T2(0.0d0, 1.0d0, 0.0d0))
        if (a2%d1 /= a2%d1) then
            np = np + 1
            write(*,'(a)') 'passed :: T2 => atan2 at the origin has NaN derivatives'
        else
            nf = nf + 1
            write(*,'(a)') 'FAILED :: T2 => atan2 at the origin has NaN derivatives => '//a2%as_string()
        end if

        ! The asin and atan derivative tables used as references, against
        ! central differences of the derivative below each
        call check_table('asin', 0.8d0)
        call check_table('atan', 1.3d0)
    end subroutine conversions

    subroutine orders_1
        type(T1) :: a, b, w
        a = T1(ja(0), ja(1))
        b = T1(jb(0), jb(1))
        include 'av_order_cases.inc'
    end subroutine orders_1

    subroutine orders_2
        type(T2) :: a, b, w
        a = T2(ja(0), ja(1), ja(2))
        b = T2(jb(0), jb(1), jb(2))
        include 'av_order_cases.inc'
    end subroutine orders_2

    subroutine orders_3
        type(T3) :: a, b, w
        a = T3(ja(0), ja(1), ja(2), ja(3))
        b = T3(jb(0), jb(1), jb(2), jb(3))
        include 'av_order_cases.inc'
    end subroutine orders_3

    subroutine orders_4
        type(T4) :: a, b, w
        a = T4(ja(0), ja(1), ja(2), ja(3), ja(4))
        b = T4(jb(0), jb(1), jb(2), jb(3), jb(4))
        include 'av_order_cases.inc'
    end subroutine orders_4

    !> A reference table f(0:4) at x: each entry must be the slope of the one
    !> before it, here by a central difference to 1e-7
    subroutine check_table(name, x)
        character(len=*), intent(in) :: name
        real(8), intent(in)          :: x
        real(8), parameter :: h = 1.0d-5
        real(8) :: f(0:4), fp(0:4), fm(0:4), slope(1:4)
        if (name == 'asin') then
            f = f_asin(x) ; fp = f_asin(x + h) ; fm = f_asin(x - h)
        else
            f = f_atan(x) ; fp = f_atan(x + h) ; fm = f_atan(x - h)
        end if
        slope = (fp(0:3) - fm(0:3))/(2*h)
        if (all(abs(slope - f(1:4)) <= 1.0d-7*max(1.0d0, abs(f(1:4))))) then
            np = np + 1
            write(*,'(a)') 'passed :: reference table for '//name
        else
            nf = nf + 1
            write(*,'(a)') 'FAILED :: reference table for '//name
        end if
    end subroutine check_table

    ! --- Checking --------------------------------------------------------------

    !> Compare the first k+1 terms of a result with the reference jet
    subroutine report(k, str, res, ref)
        integer, intent(in)          :: k
        character(len=*), intent(in) :: str
        real(8), intent(in)          :: res(0:), ref(0:)
        character(len=1) :: ord
        write(ord,'(i1)') k
        if (all(abs(res(0:k) - ref(0:k)) <= tol*max(1.0d0, abs(ref(0:k))))) then
            np = np + 1
            write(*,'(a)') 'passed :: T'//ord//' => '//str
        else
            nf = nf + 1
            write(*,'(a)') 'FAILED :: T'//ord//' => '//str
            write(*,'(a,5(1x,es22.15))') '   got', res(0:k)
            write(*,'(a,5(1x,es22.15))') '   ref', ref(0:k)
        end if
    end subroutine report

    subroutine chk0(str, w, ref)
        character(len=*), intent(in) :: str
        type(T0), intent(in)         :: w
        real(8), intent(in)          :: ref(0:)
        call report(0, str, [w%v], ref)
    end subroutine chk0

    subroutine chk1(str, w, ref)
        character(len=*), intent(in) :: str
        type(T1), intent(in)         :: w
        real(8), intent(in)          :: ref(0:)
        call report(1, str, [w%v, w%d1], ref)
    end subroutine chk1

    subroutine chk2(str, w, ref)
        character(len=*), intent(in) :: str
        type(T2), intent(in)         :: w
        real(8), intent(in)          :: ref(0:)
        call report(2, str, [w%v, w%d1, w%d2], ref)
    end subroutine chk2

    subroutine chk3(str, w, ref)
        character(len=*), intent(in) :: str
        type(T3), intent(in)         :: w
        real(8), intent(in)          :: ref(0:)
        call report(3, str, [w%v, w%d1, w%d2, w%d3], ref)
    end subroutine chk3

    subroutine chk4(str, w, ref)
        character(len=*), intent(in) :: str
        type(T4), intent(in)         :: w
        real(8), intent(in)          :: ref(0:)
        call report(4, str, [w%v, w%d1, w%d2, w%d3, w%d4], ref)
    end subroutine chk4

    ! --- Reference jet arithmetic ----------------------------------------------

    !> Product by Leibniz's rule: (uv)^(m) = sum C(m,k) u^(k) v^(m-k)
    pure function jmul(u, v) result(r)
        real(8), intent(in) :: u(0:), v(0:)
        real(8) :: r(0:4)
        integer, parameter :: binom(0:4,0:4) = reshape( &
            [1,0,0,0,0, 1,1,0,0,0, 1,2,1,0,0, 1,3,3,1,0, 1,4,6,4,1], [5,5])
        integer :: m, k
        do m = 0, 4
            r(m) = sum([(binom(k,m)*u(k)*v(m-k), k = 0, m)])
        end do
    end function jmul

    !> Composition f(g(x)) by Faa di Bruno's formula; f holds the value and
    !> the first four derivatives of the outer function at g(0)
    pure function jcomp(f, g) result(r)
        real(8), intent(in) :: f(0:), g(0:)
        real(8) :: r(0:4)
        r(0) = f(0)
        r(1) = f(1)*g(1)
        r(2) = f(2)*g(1)**2 + f(1)*g(2)
        r(3) = f(3)*g(1)**3 + 3*f(2)*g(1)*g(2) + f(1)*g(3)
        r(4) = f(4)*g(1)**4 + 6*f(3)*g(1)**2*g(2) + 3*f(2)*g(2)**2 &
             + 4*f(2)*g(1)*g(3) + f(1)*g(4)
    end function jcomp

    !> u**v as exp(v*log(u))
    pure function jpow(u, v) result(r)
        real(8), intent(in) :: u(0:), v(0:)
        real(8) :: r(0:4), w(0:4)
        w = jmul(v, jcomp(f_log(u(0)), u))
        r = jcomp(f_expb(exp(1.0d0), w(0)), w)
    end function jpow

    !> atan2(y, x): the value from the intrinsic, and the derivatives from
    !> theta' = (x y' - y x')/(x**2 + y**2), whose jet needs only the first
    !> four terms of the shifted operands
    pure function jatan2(y, x) result(r)
        real(8), intent(in) :: y(0:), x(0:)
        real(8) :: r(0:4), yd(0:4), xd(0:4), q(0:4), den(0:4)
        yd = [y(1:4), 0.0d0]
        xd = [x(1:4), 0.0d0]
        den = jmul(x, x) + jmul(y, y)
        q = jmul(jmul(x, yd) - jmul(y, xd), jcomp(f_pow(den(0), -1.0d0), den))
        r(0) = atan2(y(0), x(0))
        r(1:4) = q(0:3)
    end function jatan2

    ! --- Derivatives of the elementary functions at a point --------------------

    !> x**p: p(p-1)...(p-k+1) x**(p-k)
    pure function f_pow(x, p) result(f)
        real(8), intent(in) :: x, p
        real(8) :: f(0:4), coef
        integer :: k
        coef = 1
        do k = 0, 4
            f(k) = coef*x**(p - k)
            coef = coef*(p - k)
        end do
    end function f_pow

    !> b**x: log(b)**k b**x
    pure function f_expb(b, x) result(f)
        real(8), intent(in) :: b, x
        real(8) :: f(0:4)
        integer :: k
        f = [(log(b)**k*b**x, k = 0, 4)]
    end function f_expb

    !> log(x): (-1)**(k-1) (k-1)! / x**k
    pure function f_log(x) result(f)
        real(8), intent(in) :: x
        real(8) :: f(0:4)
        f = [log(x), 1/x, -1/x**2, 2/x**3, -6/x**4]
    end function f_log

    pure function f_asin(x) result(f)
        real(8), intent(in) :: x
        real(8) :: f(0:4), s
        s = 1 - x**2
        f = [asin(x), s**(-0.5d0), x*s**(-1.5d0), (1 + 2*x**2)*s**(-2.5d0), (9*x + 6*x**3)*s**(-3.5d0)]
    end function f_asin

    pure function f_atan(x) result(f)
        real(8), intent(in) :: x
        real(8) :: f(0:4), s
        s = 1 + x**2
        f = [atan(x), 1/s, -2*x/s**2, (6*x**2 - 2)/s**3, 24*x*(1 - x**2)/s**4]
    end function f_atan

    pure function f_sin(x) result(f)
        real(8), intent(in) :: x
        real(8) :: f(0:4)
        f = [sin(x), cos(x), -sin(x), -cos(x), sin(x)]
    end function f_sin

    pure function f_cos(x) result(f)
        real(8), intent(in) :: x
        real(8) :: f(0:4)
        f = [cos(x), -sin(x), -cos(x), sin(x), cos(x)]
    end function f_cos

    !> tan: with y = tan(x) and s = 1 + y**2
    pure function f_tan(x) result(f)
        real(8), intent(in) :: x
        real(8) :: f(0:4), y, s
        y = tan(x)
        s = 1 + y**2
        f = [y, s, 2*y*s, 2*s*(1 + 3*y**2), 8*y*s*(2 + 3*y**2)]
    end function f_tan

    pure function f_sinh(x) result(f)
        real(8), intent(in) :: x
        real(8) :: f(0:4)
        f = [sinh(x), cosh(x), sinh(x), cosh(x), sinh(x)]
    end function f_sinh

    pure function f_cosh(x) result(f)
        real(8), intent(in) :: x
        real(8) :: f(0:4)
        f = [cosh(x), sinh(x), cosh(x), sinh(x), cosh(x)]
    end function f_cosh

    !> tanh: with y = tanh(x) and s = 1 - y**2
    pure function f_tanh(x) result(f)
        real(8), intent(in) :: x
        real(8) :: f(0:4), y, s
        y = tanh(x)
        s = 1 - y**2
        f = [y, s, -2*y*s, -2*s*(1 - 3*y**2), 8*y*s*(2 - 3*y**2)]
    end function f_tanh

end module avd_order_tests

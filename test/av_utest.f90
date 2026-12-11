program utest

    use AVD, T1=>avd_d1, T2=>avd_d2, T3=>avd_d3, T4=>avd_d4
    use avd_order_tests, only: run_order_tests

    real(8)  :: c, t
    integer  :: nfail = 0, npass = 0

    t = 0.5d0
    call testFlag('not initialised before init',.not. avd_initialised())
    call init
    call testFlag('initialised after init',avd_initialised())

    t_1: block
        type(T1) :: a, u, v, w, s, ref
        a = t
        u = sin(a)
        v = cos(a)
        w = u*v ! w = sin(x)*cos(x) == 0.5*sin(2x) :: D(w) = cos(2x) ; DD(w) = -2*sin(2x)
        ref = T1(0.5*sin(1.0),cos(1.0)) !,-2*sin(1.0d0)) !,-4*cos(1.0d0),8*sin(1.0d0))
        call testResult_av1('T1 => sin(x)*cos(x)',ref,w)

        u = 0.5d0*sin(2*a)
        call testResult_av1('T1 => 0.5*sin(2x)',ref,u)

        s = 0.5d0
        w = s**3 + s
        ref = T1(0.5**3+0.5,3*0.5**2 + 1) !,6*0.5) !, 6, 0)
        call testResult_av1('T1 => x**3 + x',ref,w)

        w = (3*s + 1) * (1 + s) * (1 - s)
        ref = T1((3*t + 1)*(1 + t)*(1 - t),3-2*t-9*t**2) !,-18*t-2,-18.0d0)
        call testResult_av1('T1 => (3*x + 1)*(1 + x)*(1 - x)',ref,w)

        w = 3**s
        ref = T1(3**t, log(3.0d0)*3**t)
        call testResult_av1('T1 => 3**x',ref,w)
        

        ! polynomials at zero, and x**0
        s = 0.0d0
        w = s**0
        ref = T1(1.0d0, 0.0d0)
        call testResult_av1('T1 => x**0 at 0',ref,w)
        w = s**0.0d0
        call testResult_av1('T1 => x**0.0 at 0',ref,w)
        w = s**3 + s
        ref = T1(0.0d0, 1.0d0)
        call testResult_av1('T1 => x**3 + x at 0',ref,w)

        ! log10 to full double precision
        s = 2.0d0
        w = log10(s)
        call testClose('T1 => log10(x) value',log10(2.0d0),w%v)
        call testClose('T1 => log10(x) d1',1/(2*log(10.0d0)),w%d1)
    end block t_1

    ! Assigning a real resets the derivatives left by an earlier result
    t_set: block
        type(T2) :: a2, w2
        type(T4) :: a4, w4
        a2 = t
        w2 = sin(a2)*cos(a2)
        w2 = 3.0d0
        call testStr('T2 => real assigned over a result','[3.000000:1.000000,.000000]',w2%as_string())
        a4 = t
        w4 = sin(a4)*cos(a4)
        w4 = 3.0d0
        call testResult_av4('T4 => real assigned over a result',T4(3.0d0,1.0d0,0.0d0,0.0d0,0.0d0),w4)
    end block t_set

    t_str: block
        type(T1) :: a
        type(T4) :: b
        a = T1(0.123456d0, 0.654321d0)
        call testStr('T1 => as_string','[.123456:.654321]',a%as_string())
        b = T4(1.5d0, 2.5d0, 3.5d0, 4.5d0, 5.5d0)
        call testStr('T4 => as_string','[1.500000:2.500000,3.500000,4.500000,5.500000]',b%as_string())
        a = T1(1.0d200, 1.0d0)
        call testStr('T1 => as_string of a large value','[1.000000E+200:1.000000]',a%as_string())
    end block t_str

    t_2z: block
        type(T2) :: w, s, ref
        s = 0.0d0
        w = s**1
        ref = T2(0.0d0, 1.0d0, 0.0d0)
        if (w == ref) then
            npass = npass + 1
            write(*,'(a)') 'passed :: T2 => x**1 at 0'
        else
            nfail = nfail + 1
            write(*,'(a)') 'FAILED :: T2 => x**1 at 0 => '//w%as_string()//' != '//ref%as_string()
        end if
    end block t_2z

    t_2: block
        type(T2) :: a, u, v, w, s, ref
        a = t
        u = sin(a)
        v = cos(a)
        w = u*v ! w = sin(x)*cos(x) == 0.5*sin(2x) :: D(w) = cos(2x) ; DD(w) = -2*sin(2x)
        ref = T2(0.5*sin(1.0),cos(1.0),-2*sin(1.0)) !,-4*cos(1.0d0),8*sin(1.0d0))
        call testResult_av2('T2 => sin(x)*cos(x)',ref,w)

        u = 0.5d0*sin(2*a)
        call testResult_av2('T2 => 0.5*sin(2x)',ref,u)

        u = sin(a)
        w = u/v ! w = T2(tan(t),sec(t)**2,2(tan(t)*sec(t)**2))
        ref = T2(tan(t),1.0d0/cos(t)**2,2*tan(t)/cos(t)**2)
        call testResult_av2('T2 => sin(x)/cos(x)',ref,w)

        s = 0.5d0
        w = s**3 + s
        ref = T2(0.5**3+0.5,3*0.5**2 + 1,6*0.5) !, 6, 0)
        call testResult_av2('T2 => x**3 + x',ref,w)

        w = (3*s + 1) * (1 + s) * (1 - s)
        ref = T2((3*t + 1)*(1 + t)*(1 - t),3-2*t-9*t**2,-18*t-2) !,-18.0d0)
        call testResult_av2('T2 => (3*x + 1)*(1 + x)*(1 - x)',ref,w)

        w = 3**s
        ref = T2(3**t, log(3.0d0)*3**t, log(3.0d0)**2*3**t)
        call testResult_av2('T2 => 3**x',ref,w)
        
    end block t_2

    t_3: block
        type(T3) :: a, u, v, w, s, ref

        a = t
        u = sin(a)
        v = cos(a)
        w = u*v ! w = sin(x)*cos(x) == 0.5*sin(2x) :: D(w) = cos(2x) ; DD(w) = -2*sin(2x)
        ref = T3(0.5*sin(1.0),cos(1.0),-2*sin(1.0),-4*cos(1.0)) !,8*sin(1.0d0))
        call testResult_av3('T3 => sin(x)*cos(x)',ref,w)

        u = 0.5d0*sin(2*a)
        call testResult_av3('T3 => 0.5*sin(2x)',ref,u)

        u = sin(a)
        w = u/v
        ref = T3(tan(t),1.0d0/cos(t)**2,2*tan(t)/cos(t)**2,2*(1.0d0+3*tan(t)**2)/cos(t)**2)
        call testResult_av3('T3 => sin(x)/cos(x) (d3_over_d3)',ref,w)

        s = 0.5d0
        w = s**3 + s
        ref = T3(0.5**3+0.5,3*0.5**2 + 1,6*0.5, 6)
        call testResult_av3('T3 => x**3 + x',ref,w)

        w = (3*s + 1) * (1 - s) * (1 + s)
        ref = T3((3*t + 1)*(1 + t)*(1 - t),3-2*t-9*t**2,-18*t-2,-18.0)
        call testResult_av3('T3 => (3*x + 1)*(1 + x)*(1 - x)',ref,w)

        w = s**5
        c = t
        ref = T3(c**5,5*c**4,5*4*c**3,5*4*3*c**2)
        call testResult_av3('T3 => x**5',ref,w)

        w = (2 - 3*s)**5
        c = (2 - 3*t)
        ref = T3(c**5,5*(-3)*c**4,5*4*(-3)*(-3)*c**3,5*4*3*(-3)*(-3)*(-3)*c**2)
        call testResult_av3('T3 => (2-3x)**5',ref,w)
    end block t_3

    t_4: block
        type(T4) :: a, u, v, w, s, ref
        real(8)  :: r4, s4, y, y1, y2, y3
        a = t
        u = sin(a)
        v = cos(a)
        w = u*v ! w = sin(x)*cos(x) == 0.5*sin(2x)
                ! D(w) = cos(2x) ; DD(w) = -2*sin(2x) ; D3(w) = -4cos(2x) ; D4(w) = 8sin(2x)
        ref = T4(0.5*sin(1.0d0),cos(1.0d0),-2*sin(1.0d0),-4*cos(1.0d0),8*sin(1.0d0))
        call testResult_av4('T4 => sin(x)*cos(x)',ref,w)

        u = 0.5d0*sin(2*a)
        call testResult_av4('T4 => 0.5*sin(2x)',ref,u)

        s = 0.5d0
        w = s**3 + s
        ref = T4(0.5**3+0.5,3*0.5**2 + 1,6*0.5, 6, 0)
        call testResult_av4('T4 => x**3 + x',ref,w)

        w = (3*s + 1) * (1 + s) * (1 - s)
        ref = T4((3*t + 1)*(1 + t)*(1 - t),3-2*t-9*t**2,-18*t-2,-18.0, 0.0)
        call testResult_av4('T4 => (3*x + 1)*(1 + x)*(1 - x)',ref,w)

        w = (2 - 3*s)**5
        c = (2 - 3*t)
        ref = T4(c**5,5*(-3)*c**4,5*4*(-3)*(-3)*c**3,5*4*3*(-3)*(-3)*(-3)*c**2,5*4*3*2*(-3)*(-3)*(-3)*(-3)*c)
        call testResult_av4('T4 => (2-3x)**5',ref,w)

        w = 1/s;
        ref = T4(1/0.5d0,-(1/0.5d0**2),2/(0.5d0**3),-6/(0.5d0**4),24/(0.5d0**5))
        call testResult_av4('T4 => 1/x',ref,w)

        w = 1/sqrt(4-s**2)
        s4 = 1/sqrt(4-t**2)
        r4 = 24*(0.5d0**4 + 12*0.5d0**2 + 6)*s4**9
        ref = T4( &
        s4, &
        0.5d0*s4**3, &
        s4**3 + 3*0.5d0**2*s4**5, &
        3*0.5d0*s4**5*(3+5*(0.5d0*s4)**2), &
        r4)
        call testResult_av4('T4 => 1/sqrt(4-x**2)',ref,w)

        w = tan(s)
        y = tan(t)
        ref = T4(y, 1+y**2, 2*y*(1+y**2), 2*(1+3*y**2)*(1+y**2), 8*y*(3*y**2+2)*(1+y**2))
        call testResult_av4('T4 => tan(x)',ref,w)
        w = 2*tan(s/2) / (1-tan(s/2)**2)
        call testResult_av4('T4 => 2tan(x/2)/(1-tan(x/2)**2) == tan(x)',ref,w)

        w = s*exp(2*s)
        y = exp(2*t)
        ref = T4(t*y,(2*t+1)*y,4*(t+1)*y,4*(2*t+3)*y,16*(t+2)*y)
        call testResult_av4('T4 => x*exp(2x)',ref,w)

        w = s*log(2*s)
        y = log(2*t)
        ref = T4(t*y,1+log(2.0)+log(t),1/t,-1/t**2,2/t**3)
        call testResult_av4('T4 => x*log(2x)',ref,w)

        u = 0.5d0*sinh(2*a)
        ref = T4(0.5d0*sinh(1.0d0),cosh(1.0d0),2*sinh(1.0d0),4*cosh(1.0d0),8*sinh(1.0d0))
        call testResult_av4('T4 => 0.5*sinh(2x)',ref,u)

        u = 0.5d0*cosh(2*a)
        ref = T4(0.5d0*cosh(1.0d0),sinh(1.0d0),2*cosh(1.0d0),4*sinh(1.0d0),8*cosh(1.0d0))
        call testResult_av4('T4 => 0.5*cosh(2x)',ref,u)

        w = tanh(s)
        y = tanh(t)
        y1 = 1 - y**2
        y2 = -2*y*y1
        y3 = -2*(y1**2 + y*y2)
        ref = T4(y, y1, y2, y3, -2*(3*y1*y2 + y*y3))
        call testResult_av4('T4 => tanh(x)',ref,w)

        w = 2*tanh(s/2) / (1+tanh(s/2)**2)
        call testResult_av4('T4 => 2tanh(x/2)/(1+tanh(x/2)**2) == tanh(x)',ref,w)

        w = 2**s
        ref = T4(2**t, log(2.0d0)*2**t, log(2.0d0)**2*2**t, log(2.0d0)**3*2**t, log(2.0d0)**4*2**t)
        call testResult_av4('T4 => 2**x',ref,w)

        w = s**s
        ref = exp(s * log(s))
        call testResult_av4('T4 => x**x (variable-to-variable exponentiation)',ref,w)

        ! polynomials at zero: every derivative finite
        s = 0.0d0
        w = s**3 + s
        ref = T4(0.0d0, 1.0d0, 0.0d0, 6.0d0, 0.0d0)
        call testResult_av4('T4 => x**3 + x at 0',ref,w)

        ! integer power of a negative base
        s = -2.0d0
        w = s**3
        ref = T4(-8.0d0, 12.0d0, -12.0d0, 6.0d0, 0.0d0)
        call testResult_av4('T4 => x**3 at -2',ref,w)
        w = 1/s
        ref = T4(-0.5d0, -0.25d0, -0.25d0, -0.375d0, -0.75d0)
        call testResult_av4('T4 => 1/x at -2',ref,w)

        ! log10 to full double precision
        s = 2.0d0
        w = log10(s)
        y = 1/log(10.0d0)
        call testClose('T4 => log10(x) d1',y/2,w%d1)
        call testClose('T4 => log10(x) d2',-y/4,w%d2)
        call testClose('T4 => log10(x) d3',2*y/8,w%d3)
        call testClose('T4 => log10(x) d4',-6*y/16,w%d4)
    end block t_4

    ! Every operator and function at every order
    call run_order_tests(npass, nfail)

    write(*,'(a,i0,a,i0,a)') 'avd: ',npass,' passed, ',nfail,' failed'
    if (nfail > 0) error stop 1
    stop
    contains
!        subroutine testResult(str,ref,res)
!            character(len=*), intent(in) :: str
!            class(auto_var_u), intent(in) :: res
!            class(auto_var_u), intent(in) :: ref
!            if (res == ref) then
!                write(*,'(a)') 'passed'//' :: '//str
!                return
!            end if
!            write(*,'(a)') 'FAILED :: '//str//' => '//res%as_string()//' != '//ref%as_string()
!        end subroutine testResult

        ! Scalar comparison to a relative 1e-13: the == on the AVD types
        ! allows 1e-6, which hides single-precision constants.
        subroutine testClose(str,ref,res)
            character(len=*), intent(in) :: str
            real(8), intent(in) :: ref, res
            if (abs(res - ref) <= 1.0d-13*max(1.0d0,abs(ref))) then
                npass = npass + 1
                write(*,'(a)') 'passed'//' :: '//str
                return
            end if
            nfail = nfail + 1
            write(*,'(a,2(1x,es24.16))') 'FAILED :: '//str//' =>',res,ref
        end subroutine testClose

        subroutine testFlag(str,ok)
            character(len=*), intent(in) :: str
            logical, intent(in) :: ok
            if (ok) then
                npass = npass + 1
                write(*,'(a)') 'passed'//' :: '//str
                return
            end if
            nfail = nfail + 1
            write(*,'(a)') 'FAILED :: '//str
        end subroutine testFlag

        subroutine testStr(str,ref,res)
            character(len=*), intent(in) :: str, ref, res
            if (res == ref) then
                npass = npass + 1
                write(*,'(a)') 'passed'//' :: '//str
                return
            end if
            nfail = nfail + 1
            write(*,'(a)') 'FAILED :: '//str//' => '//res//' != '//ref
        end subroutine testStr

        subroutine testResult_av1(str,ref,res)
            character(len=*), intent(in) :: str
            type(T1), intent(in) :: res
            type(T1), intent(in) :: ref
            if (res == ref) then
                npass = npass + 1
                write(*,'(a)') 'passed'//' :: '//str
                return
            end if
            nfail = nfail + 1
            write(*,'(a)') 'FAILED :: '//str//' => '//res%as_string()//' != '//ref%as_string()
        end subroutine testResult_av1

        subroutine testResult_av2(str,ref,res)
            character(len=*), intent(in) :: str
            type(T2), intent(in) :: res
            type(T2), intent(in) :: ref
            if (res == ref) then
                npass = npass + 1
                write(*,'(a)') 'passed'//' :: '//str
                return
            end if
            nfail = nfail + 1
            write(*,'(a)') 'FAILED :: '//str//' => '//res%as_string()//' != '//ref%as_string()
        end subroutine testResult_av2

        subroutine testResult_av3(str,ref,res)
            character(len=*), intent(in) :: str
            type(T3), intent(in) :: res
            type(T3), intent(in) :: ref
            if (res == ref) then
                npass = npass + 1
                write(*,'(a)') 'passed'//' :: '//str
                return
            end if
            nfail = nfail + 1
            write(*,'(a)') 'FAILED :: '//str//' => '//res%as_string()//' != '//ref%as_string()
        end subroutine testResult_av3

        subroutine testResult_av4(str,ref,res)
            character(len=*), intent(in) :: str
            type(T4), intent(in) :: res
            type(T4), intent(in) :: ref
            if (res == ref) then
                npass = npass + 1
                write(*,'(a)') 'passed'//' :: '//trim(str)
                return
            end if
            nfail = nfail + 1
            write(*,'(a)') 'FAILED :: '//trim(str)//' => '//res%as_string()//' != '//ref%as_string()
        end subroutine testResult_av4

end program utest

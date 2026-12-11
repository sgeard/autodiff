program intersection

    ! Only need first derivatives from the autodiff library
    use AVD, T1=>avd_d1

    implicit none
    
    ! Equation parameters
    real(8), parameter :: A = 100.0d0
    real(8), parameter :: K = 0.5d0
    integer, parameter :: E = 210000
    
    ! Solver parameters
    real(8), parameter :: eps = 1.0d-8
    integer, parameter :: max_iterations = 20
    
    ! Local variables
    real(8)  :: x
    type(T1) :: r
    logical  :: solved
    integer  :: counter
    
    ! -------------------------------------------------------------------------
    
    ! Initialize autodiff
    call init

    ! Calculate solution using NR (using associate to enhance readability)
    x = 1.0d0
    solved = .false.
    associate (fx => r%v, dfx => r%d1)
        newton_raphson: do counter=1,max_iterations
            r = f(x)
            if (abs(fx) < eps) then
                solved = .true.
                exit newton_raphson
            end if
            if (abs(dfx) < 1.0d-12) then
                exit newton_raphson
            end if
            x = x - fx/dfx
        end do newton_raphson
    end associate
    
    if (solved) then
        write(*,'(a,f10.8)') 'Result = ',x
    else
        write(*,'(a)') 'FAILED'
    end if

    stop
    
contains

    ! Wrapper to simplify the NR code
    type(T1) function f(x)
        real(8), intent(in) :: x
        type(T1) :: z
        z = T1(x,1)
        f = f1(z) - f2(z)
    end function f
    
    ! x=y/E+(y/K)^1/n
    type(T1) function f1(x)
        type(T1), intent(in) :: x
        real(8), parameter   :: n = 0.14d0
        f1 = x/E + (x/K)**(1/n)
    end function f1
    
    ! x=A^2/(E*y)
    type(T1) function f2(x)
        type(T1), intent(in) :: x
        f2 = A**2/(E*x)
    end function f2

end program intersection

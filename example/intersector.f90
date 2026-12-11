program intersector

    use AVD, T1=>avd_d1
    use intersect

    ! x=y/E+(y/K)^1/n
    ! x=A^2/(E*y)

    ! E = 210000
    ! n = 0.14
    ! A = input by user

    real(8)  :: A, K, x, res
    integer, parameter :: E = 210000
    real(8), parameter :: eps = 1.0d-6
    type(info_t) :: info
    
    call init
    
    A = 100.0d0
    K = 0.5d0

    x = 1.0d0
    call intersect_curves(f1, f2, x, res, eps, info=info)
    if (info%solved) then
        print *,'Result = ',res
    else
        print *,'Failed: ',info
    end if
    stop
    
contains

    type(T1) function f1(x)
        type(T1), intent(in) :: x
        real(8), parameter   :: n = 0.14d0
        f1 = x/E + (x/K)**(1/n)
    end function f1
    
    type(T1) function f2(x)
        type(T1), intent(in) :: x
        f2 = A**2/(E*x)
    end function f2
end program intersector

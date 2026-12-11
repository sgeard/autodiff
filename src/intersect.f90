module intersect

    ! Use automatic differentiation to intersect two curves using Newton Raphson
    use AVD, T1=>avd_d1
    
    ! Required interface for the two curves
    abstract interface
        function curve_i(x) result(r)
            import T1
            type(T1) :: r
            type(T1), intent(in) :: x
        end function curve_i
    end interface

    ! Information about the result
    type info_t
        integer :: n_iterations = 0
        real(8) :: residue = 0.0d0
        logical :: solved = .false.
    end type info_t
    
    ! Default accuracy
    real(8) :: eps0 = 1.0d-8
    
contains

    ! Intersect two one-parameter curves using Newton-Raphson
    subroutine intersect_curves(f1, f2, x_start, x_result, eps, info)
        procedure(curve_i)   :: f1, f2
        real(8), intent(in)  :: x_start
        real(8), intent(out) :: x_result
        real(8), intent(in), optional       :: eps
        type(info_t), intent(out), optional :: info
        
        real(8)  :: e, x
        integer  :: counter
        type(T1) :: r
        
        integer, parameter :: max_iterations = 20
        
        if (present(eps)) then
            e = eps
        else
            e = eps0
        end if

        x = x_start
        nr: do counter=1,max_iterations
            r = f(x)
            if (abs(r%v) < e) then
                exit nr
            end if
            if (abs(r%d1) < 1.0d-12) then
                exit nr
            end if
            x = x - r%v/r%d1
        end do nr

        ! Iterations exhausted: r belongs to the previous x, so evaluate
        ! the final iterate before reporting on it
        if (counter > max_iterations) r = f(x)

        x_result = x
        if (present(info)) then
            info = info_t(min(counter, max_iterations), r%v, abs(r%v) < e)
        end if
        return
        
    contains
        ! Wrapper to simplify the NR code
        type(T1) function f(x)
            real(8), intent(in) :: x
            type(T1) :: z
            z = T1(x,1)
            f = f1(z) - f2(z)
        end function f
    
    end subroutine intersect_curves

end module intersect

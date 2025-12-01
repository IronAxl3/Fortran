! ==============================================================================
! EJERCICIO 1 - SECCIÓN 4.3
!
! Enunciado: Aproxime las siguientes integrales usando la regla trapezoidal.
!
! Integrales:
!   a. Int(0.5 a 1.0) x^4 dx
!   b. Int(0.0 a 0.5) 2/(x-4) dx
!   c. Int(1.0 a 1.5) x^2 * ln(x) dx
!   d. Int(0.0 a 1.0) x^2 * e^(-x) dx
!   e. Int(1.0 a 1.6) 2x / (x^2 - 4) dx
!   f. Int(0.0 a 0.35) 2 / (x^2 - 4) dx
!   g. Int(0.0 a PI/3) x * sin(x) dx
!   h. Int(0.0 a PI/4) e^(3x) * sin(2x) dx
! ==============================================================================

module integrandos_43_1
    implicit none
    integer, parameter :: dp = selected_real_kind(15, 307)
contains

    ! a. f(x) = x^4
    function f_a(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = x**4
    end function f_a

    ! b. f(x) = 2 / (x - 4)
    function f_b(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = 2.0_dp / (x - 4.0_dp)
    end function f_b

    ! c. f(x) = x^2 * ln(x)
    function f_c(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = (x**2) * log(x)
    end function f_c

    ! d. f(x) = x^2 * e^(-x)
    function f_d(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = (x**2) * exp(-x)
    end function f_d

    ! e. f(x) = 2x / (x^2 - 4)
    function f_e(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = (2.0_dp * x) / (x**2 - 4.0_dp)
    end function f_e

    ! f. f(x) = 2 / (x^2 - 4)
    function f_f(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = 2.0_dp / (x**2 - 4.0_dp)
    end function f_f

    ! g. f(x) = x * sin(x)
    function f_g(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = x * sin(x)
    end function f_g

    ! h. f(x) = e^(3x) * sin(2x)
    function f_h(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = exp(3.0_dp * x) * sin(2.0_dp * x)
    end function f_h

end module integrandos_43_1

program ejercicio1_cap43
    use integrandos_43_1
    implicit none
    
    real(dp) :: pi
    
    print *, "============================================================"
    print *, " Solucion Ejercicio 1 - Seccion 4.3 (Regla Trapezoidal)"
    print *, "============================================================"
    print *, " Formula: I ~ (h/2) * [f(a) + f(b)]"
    print *, ""
    print *, " Caso |     a    |     b    | Aproximacion"
    print *, "--------------------------------------------"

    pi = 4.0_dp * atan(1.0_dp)

    call resolver_trapecio("a", 0.5_dp, 1.0_dp, f_a)
    call resolver_trapecio("b", 0.0_dp, 0.5_dp, f_b)
    call resolver_trapecio("c", 1.0_dp, 1.5_dp, f_c)
    call resolver_trapecio("d", 0.0_dp, 1.0_dp, f_d)
    call resolver_trapecio("e", 1.0_dp, 1.6_dp, f_e)
    call resolver_trapecio("f", 0.0_dp, 0.35_dp, f_f)
    call resolver_trapecio("g", 0.0_dp, pi/3.0_dp, f_g)
    call resolver_trapecio("h", 0.0_dp, pi/4.0_dp, f_h)
    
    print *, "============================================================"

contains

    subroutine resolver_trapecio(caso, a, b, func)
        character(len=*), intent(in) :: caso
        real(dp), intent(in) :: a, b
        real(dp) :: h, integral
        
        interface
            function func(x) result(y)
                import dp
                real(dp), intent(in) :: x
                real(dp) :: y
            end function func
        end interface

        h = b - a
        integral = (h / 2.0_dp) * (func(a) + func(b))
        
        write(*, '(2X, A, 3X, "| ", F8.4, " | ", F8.4, " | ", F12.7)') &
            caso, a, b, integral

    end subroutine resolver_trapecio

end program ejercicio1_cap43
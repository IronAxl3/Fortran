! ==============================================================================
! EJERCICIO 5 - SECCIÓN 4.3
!
! Enunciado: Repita el ejercicio 1 con la regla de Simpson.
!
! Fórmula Simpson (1/3): I ~ (h/3) * [f(x0) + 4f(x1) + f(x2)]
! donde h = (b-a)/2, x0=a, x1=(a+b)/2, x2=b
!
! Integrales (mismas del Ejercicio 1):
!   a. x^4
!   b. 2/(x-4)
!   c. x^2 * ln(x)
!   d. x^2 * e^(-x)
!   e. 2x / (x^2 - 4)
!   f. 2 / (x^2 - 4)
!   g. x * sin(x)
!   h. e^(3x) * sin(2x)
! ==============================================================================

module integrandos_43_5
    implicit none
    integer, parameter :: dp = selected_real_kind(15, 307)
contains
    ! Reutilizamos las funciones del Ejercicio 1
    function f_a(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = x**4
    end function f_a

    function f_b(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = 2.0_dp / (x - 4.0_dp)
    end function f_b

    function f_c(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = (x**2) * log(x)
    end function f_c

    function f_d(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = (x**2) * exp(-x)
    end function f_d

    function f_e(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = (2.0_dp * x) / (x**2 - 4.0_dp)
    end function f_e

    function f_f(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = 2.0_dp / (x**2 - 4.0_dp)
    end function f_f

    function f_g(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = x * sin(x)
    end function f_g

    function f_h(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = exp(3.0_dp * x) * sin(2.0_dp * x)
    end function f_h

end module integrandos_43_5

program ejercicio5_cap43
    use integrandos_43_5
    implicit none
    
    real(dp) :: pi
    
    print *, "============================================================"
    print *, " Solucion Ejercicio 5 - Seccion 4.3 (Regla de Simpson)"
    print *, "============================================================"
    print *, " Formula: I ~ (h/3) * [f(a) + 4f(mid) + f(b)]"
    print *, ""
    print *, " Caso |     a     |     b     | Aproximacion"
    print *, "--------------------------------------------"

    pi = 4.0_dp * atan(1.0_dp)

    call resolver_simpson("a", 0.5_dp, 1.0_dp, f_a)
    call resolver_simpson("b", 0.0_dp, 0.5_dp, f_b)
    call resolver_simpson("c", 1.0_dp, 1.5_dp, f_c)
    call resolver_simpson("d", 0.0_dp, 1.0_dp, f_d)
    call resolver_simpson("e", 1.0_dp, 1.6_dp, f_e)
    call resolver_simpson("f", 0.0_dp, 0.35_dp, f_f)
    call resolver_simpson("g", 0.0_dp, pi/3.0_dp, f_g)
    call resolver_simpson("h", 0.0_dp, pi/4.0_dp, f_h)
    
    print *, "============================================================"

contains

    subroutine resolver_simpson(caso, a, b, func)
        character(len=*), intent(in) :: caso
        real(dp), intent(in) :: a, b
        real(dp) :: h, integral, f_a, f_b, f_mid, mid
        
        interface
            function func(x) result(y)
                import dp
                real(dp), intent(in) :: x
                real(dp) :: y
            end function func
        end interface

        ! En Simpson h = (b - a) / 2
        h = (b - a) / 2.0_dp
        mid = a + h
        
        f_a = func(a)
        f_mid = func(mid)
        f_b = func(b)
        
        integral = (h / 3.0_dp) * (f_a + 4.0_dp*f_mid + f_b)
        
        write(*, '(2X, A, 3X, "| ", F9.5, " | ", F9.5, " | ", F12.7)') &
            caso, a, b, integral

    end subroutine resolver_simpson

end program ejercicio5_cap43
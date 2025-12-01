! ==============================================================================
! EJERCICIO 2 - SECCIÓN 4.3
!
! Enunciado: Aproxime las siguientes integrales con la regla trapezoidal.
!
! Integrales:
!   a. Int(-0.25 a 0.25) (cos x)^2 dx
!   b. Int(-0.5 a 0.0)   x * ln(x+1) dx
!   c. Int(0.75 a 1.3)   (sin x)^2 - 2x*sin(x) + 1 dx
!   d. Int(e a e+1)      1 / (x * ln(x)) dx
! ==============================================================================

module integrandos_43_2
    implicit none
    integer, parameter :: dp = selected_real_kind(15, 307)
contains

    ! a. f(x) = (cos(x))^2
    function f_a(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = cos(x)**2
    end function f_a

    ! b. f(x) = x * ln(x + 1)
    function f_b(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        ! Nota: En x=0, ln(1)=0, f(0)=0. El limite existe.
        if (x == -1.0_dp) then
            ! Evitar singularidad logaritmica si se evaluara, 
            ! aunque el limite inferior es -0.5
            y = 0.0_dp 
        else
            y = x * log(x + 1.0_dp)
        end if
    end function f_b

    ! c. f(x) = (sin(x))^2 - 2x*sin(x) + 1
    function f_c(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = (sin(x)**2) - (2.0_dp * x * sin(x)) + 1.0_dp
    end function f_c

    ! d. f(x) = 1 / (x * ln(x))
    function f_d(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = 1.0_dp / (x * log(x))
    end function f_d

end module integrandos_43_2

program ejercicio2_cap43
    use integrandos_43_2
    implicit none
    
    real(dp) :: e_val
    
    print *, "============================================================"
    print *, " Solucion Ejercicio 2 - Seccion 4.3 (Regla Trapezoidal)"
    print *, "============================================================"
    print *, " Formula: I ~ (h/2) * [f(a) + f(b)]"
    print *, ""
    print *, " Caso |     a     |     b     | Aproximacion"
    print *, "--------------------------------------------"

    ! Valor de e (Euler)
    e_val = exp(1.0_dp)

    call resolver_trapecio("a", -0.25_dp, 0.25_dp, f_a)
    call resolver_trapecio("b", -0.5_dp,  0.0_dp,  f_b)
    call resolver_trapecio("c", 0.75_dp,  1.3_dp,  f_c)
    call resolver_trapecio("d", e_val,    e_val + 1.0_dp, f_d)
    
    print *, "============================================================"

contains

    subroutine resolver_trapecio(caso, a, b, func)
        character(len=*), intent(in) :: caso
        real(dp), intent(in) :: a, b
        real(dp) :: h, integral, fa, fb
        
        interface
            function func(x) result(y)
                import dp
                real(dp), intent(in) :: x
                real(dp) :: y
            end function func
        end interface

        h = b - a
        fa = func(a)
        fb = func(b)
        
        integral = (h / 2.0_dp) * (fa + fb)
        
        write(*, '(2X, A, 3X, "| ", F9.5, " | ", F9.5, " | ", F12.7)') &
            caso, a, b, integral

    end subroutine resolver_trapecio

end program ejercicio2_cap43
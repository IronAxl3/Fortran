! ==============================================================================
! EJERCICIO 6 - SECCIÓN 4.3
!
! Enunciado: Repita el ejercicio 2 con la regla de Simpson.
!
! Fórmula Simpson: I ~ (h/3) * [f(a) + 4f(mid) + f(b)]
! h = (b-a)/2
!
! Integrales:
!   a. Int(-0.25 a 0.25) (cos x)^2 dx
!   b. Int(-0.5 a 0.0)   x * ln(x+1) dx
!   c. Int(0.75 a 1.3)   (sin x)^2 - 2x*sin(x) + 1 dx
!   d. Int(e a e+1)      1 / (x * ln(x)) dx
! ==============================================================================

module integrandos_43_6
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
        ! Manejo de límite en x = -1 (aunque no se evalúa aquí)
        if (x <= -1.0_dp) then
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

end module integrandos_43_6

program ejercicio6_cap43
    use integrandos_43_6
    implicit none
    
    real(dp) :: e_val
    
    print *, "============================================================"
    print *, " Solucion Ejercicio 6 - Seccion 4.3 (Regla de Simpson)"
    print *, "============================================================"
    print *, " Formula: I ~ (h/3) * [f(a) + 4f(mid) + f(b)]"
    print *, ""
    print *, " Caso |     a     |     b     | Aproximacion"
    print *, "--------------------------------------------"

    e_val = exp(1.0_dp)

    call resolver_simpson("a", -0.25_dp, 0.25_dp, f_a)
    call resolver_simpson("b", -0.5_dp,  0.0_dp,  f_b)
    call resolver_simpson("c", 0.75_dp,  1.3_dp,  f_c)
    call resolver_simpson("d", e_val,    e_val + 1.0_dp, f_d)
    
    print *, "============================================================"

contains

    subroutine resolver_simpson(caso, a, b, func)
        character(len=*), intent(in) :: caso
        real(dp), intent(in) :: a, b
        real(dp) :: h, mid, integral
        real(dp) :: fa, fb, fmid
        
        interface
            function func(x) result(y)
                import dp
                real(dp), intent(in) :: x
                real(dp) :: y
            end function func
        end interface

        ! Calculamos paso y punto medio
        h = (b - a) / 2.0_dp
        mid = a + h
        
        fa = func(a)
        fb = func(b)
        fmid = func(mid)
        
        integral = (h / 3.0_dp) * (fa + 4.0_dp*fmid + fb)
        
        write(*, '(2X, A, 3X, "| ", F9.5, " | ", F9.5, " | ", F12.7)') &
            caso, a, b, integral

    end subroutine resolver_simpson

end program ejercicio6_cap43
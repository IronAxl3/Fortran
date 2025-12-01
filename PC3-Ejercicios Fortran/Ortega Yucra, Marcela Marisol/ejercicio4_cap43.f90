! ==============================================================================
! EJERCICIO 4 - SECCIÓN 4.3 (CORREGIDO)
!
! Enunciado: Encuentre una cota para el error en el ejercicio 2 con la fórmula
! de error y compárela con el error real.
!
! Fórmulas:
!   Exacta: F(b) - F(a) (usando primitivas analíticas)
!   Trapecio: (h/2) * [f(a) + f(b)]
!   Cota Error: (h^3 / 12) * max|f''(x)|
! ==============================================================================

module analisis_error_trap_2
    implicit none
    integer, parameter :: dp = selected_real_kind(15, 307)
contains

    ! --- CASO A: f(x) = (cos x)^2 ---
    function f_a(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = cos(x)**2
    end function f_a
    
    function F_exact_a(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = x/2.0_dp + sin(2.0_dp*x)/4.0_dp
    end function F_exact_a
    
    function d2f_a(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = -2.0_dp * cos(2.0_dp*x)
    end function d2f_a

    ! --- CASO B: f(x) = x * ln(x+1) ---
    function f_b(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        if (abs(x + 1.0_dp) < 1.0e-10) then
            y = 0.0_dp 
        else
            y = x * log(x + 1.0_dp)
        end if
    end function f_b
    
    function F_exact_b(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = 0.5_dp * ((x**2)*log(x+1.0_dp) - (x**2)/2.0_dp + x - log(x+1.0_dp))
    end function F_exact_b
    
    function d2f_b(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = (x + 2.0_dp) / ((x + 1.0_dp)**2)
    end function d2f_b

    ! --- CASO C: f(x) = sin^2(x) - 2x*sin(x) + 1 ---
    function f_c(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y  ! <--- CORREGIDO: Declaración añadida
        y = (sin(x)**2) - 2.0_dp*x*sin(x) + 1.0_dp
    end function f_c
    
    function F_exact_c(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y  ! <--- CORREGIDO: Declaración añadida
        real(dp) :: term1, term2, term3
        
        term1 = x/2.0_dp - sin(2.0_dp*x)/4.0_dp
        term2 = 2.0_dp*x*cos(x) - 2.0_dp*sin(x)
        term3 = x
        y = term1 + term2 + term3
    end function F_exact_c
    
    function d2f_c(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = 2.0_dp*cos(2.0_dp*x) - 4.0_dp*cos(x) + 2.0_dp*x*sin(x)
    end function d2f_c

    ! --- CASO D: f(x) = 1 / (x ln x) ---
    function f_d(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = 1.0_dp / (x * log(x))
    end function f_d
    
    function F_exact_d(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = log(abs(log(x)))
    end function F_exact_d
    
    function d2f_d(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y  ! <--- CORREGIDO: Declaración añadida
        real(dp) :: lnx, num, den
        lnx = log(x)
        num = 2.0_dp*(lnx**2) + 3.0_dp*lnx + 2.0_dp
        den = (x**3) * (lnx**3)
        y = num / den
    end function d2f_d

end module analisis_error_trap_2

program ejercicio4_cap43
    use analisis_error_trap_2
    implicit none
    real(dp) :: e_val
    
    print *, "==================================================================="
    print *, " Solucion Ejercicio 4 - Seccion 4.3 (Analisis Error Trapecio)"
    print *, "==================================================================="
    print *, " Caso |  Integral Exacta  |  Aprox. Trapecio  |  Error Real   |  Cota Teorica"
    print *, "-------------------------------------------------------------------"

    e_val = exp(1.0_dp)

    call procesar("a", -0.25_dp, 0.25_dp, f_a, F_exact_a, d2f_a)
    call procesar("b", -0.5_dp,  0.0_dp,  f_b, F_exact_b, d2f_b)
    call procesar("c", 0.75_dp,  1.3_dp,  f_c, F_exact_c, d2f_c)
    call procesar("d", e_val,    e_val + 1.0_dp, f_d, F_exact_d, d2f_d)

    print *, "==================================================================="

contains

    subroutine procesar(caso, a, b, f, F_prim, d2f)
        character(len=*), intent(in) :: caso
        real(dp), intent(in) :: a, b
        real(dp) :: h, exact, aprox, err_real, max_d2f, err_bound, x_test
        integer :: i, n_steps
        
        interface
            function f(x) result(y)
                import dp
                real(dp), intent(in) :: x
                real(dp) :: y
            end function f
            function F_prim(x) result(y)
                import dp
                real(dp), intent(in) :: x
                real(dp) :: y
            end function F_prim
            function d2f(x) result(y)
                import dp
                real(dp), intent(in) :: x
                real(dp) :: y
            end function d2f
        end interface

        h = b - a

        ! 1. Integral Exacta
        exact = F_prim(b) - F_prim(a)

        ! 2. Aproximacion Trapecio (n=1)
        aprox = (h / 2.0_dp) * (f(a) + f(b))

        ! 3. Error Real
        err_real = abs(exact - aprox)

        ! 4. Cota de Error: (h^3 / 12) * max|f''(x)|
        n_steps = 2000
        max_d2f = 0.0_dp
        do i = 0, n_steps
            x_test = a + (h * real(i, dp) / real(n_steps, dp))
            max_d2f = max(max_d2f, abs(d2f(x_test)))
        end do
        
        err_bound = (h**3 / 12.0_dp) * max_d2f

        write(*, '(2X, A, 3X, "| ", F15.7, " | ", F15.7, " | ", F11.7, " | ", F11.7)') &
            caso, exact, aprox, err_real, err_bound

    end subroutine procesar

end program ejercicio4_cap43
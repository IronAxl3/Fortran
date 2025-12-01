! ==============================================================================
! EJERCICIO 3 - SECCIÓN 4.3
!
! Enunciado: Encuentre una cota para el error en el ejercicio 1 con la fórmula
! de error y compárela con el error real.
!
! Fórmula Cota Error Trapecio: |E| <= (h^3 / 12) * max|f''(x)|
! ==============================================================================

module analisis_error_trap
    implicit none
    integer, parameter :: dp = selected_real_kind(15, 307)
    real(dp), parameter :: pi = 3.14159265358979323846_dp
contains

    ! --- CASO A: f(x) = x^4 ---
    ! Exacta: x^5 / 5
    ! f''(x): 12x^2
    function f_a(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = x**4
    end function f_a
    function F_exact_a(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = (x**5) / 5.0_dp
    end function F_exact_a
    function d2f_a(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = 12.0_dp * x**2
    end function d2f_a

    ! --- CASO B: f(x) = 2/(x-4) ---
    ! Exacta: 2 * ln|x-4|
    ! f''(x): 4 / (x-4)^3
    function f_b(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = 2.0_dp / (x - 4.0_dp)
    end function f_b
    function F_exact_b(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = 2.0_dp * log(abs(x - 4.0_dp))
    end function F_exact_b
    function d2f_b(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = 4.0_dp / ((x - 4.0_dp)**3)
    end function d2f_b

    ! --- CASO C: f(x) = x^2 * ln(x) ---
    ! Exacta: (x^3/3)ln(x) - x^3/9
    ! f''(x): 2*ln(x) + 3
    function f_c(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = (x**2) * log(x)
    end function f_c
    function F_exact_c(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = ((x**3)/3.0_dp)*log(x) - (x**3)/9.0_dp
    end function F_exact_c
    function d2f_c(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = 2.0_dp * log(x) + 3.0_dp
    end function d2f_c

    ! --- CASO D: f(x) = x^2 * e^(-x) ---
    ! Exacta: -e^(-x)(x^2 + 2x + 2)
    ! f''(x): e^(-x)(x^2 - 4x + 2)
    function f_d(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = (x**2) * exp(-x)
    end function f_d
    function F_exact_d(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = -exp(-x) * (x**2 + 2.0_dp*x + 2.0_dp)
    end function F_exact_d
    function d2f_d(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = exp(-x) * (x**2 - 4.0_dp*x + 2.0_dp)
    end function d2f_d

    ! --- CASO E: f(x) = 2x / (x^2 - 4) ---
    ! Exacta: ln|x^2 - 4|
    ! f''(x): (4x(x^2+12)) / (x^2-4)^3
    function f_e(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = (2.0_dp * x) / (x**2 - 4.0_dp)
    end function f_e
    function F_exact_e(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = log(abs(x**2 - 4.0_dp))
    end function F_exact_e
    function d2f_e(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = (4.0_dp*x*(x**2 + 12.0_dp)) / ((x**2 - 4.0_dp)**3)
    end function d2f_e

    ! --- CASO F: f(x) = 2 / (x^2 - 4) ---
    ! Exacta: 0.5 * ln|(x-2)/(x+2)|
    ! f''(x): (4(3x^2+4)) / (x^2-4)^3
    function f_f(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = 2.0_dp / (x**2 - 4.0_dp)
    end function f_f
    function F_exact_f(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = 0.5_dp * log(abs((x - 2.0_dp)/(x + 2.0_dp)))
    end function F_exact_f
    function d2f_f(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = (4.0_dp*(3.0_dp*x**2 + 4.0_dp)) / ((x**2 - 4.0_dp)**3)
    end function d2f_f

    ! --- CASO G: f(x) = x * sin(x) ---
    ! Exacta: sin(x) - x*cos(x)
    ! f''(x): 2*cos(x) - x*sin(x)
    function f_g(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = x * sin(x)
    end function f_g
    function F_exact_g(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = sin(x) - x*cos(x)
    end function F_exact_g
    function d2f_g(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = 2.0_dp*cos(x) - x*sin(x)
    end function d2f_g

    ! --- CASO H: f(x) = e^(3x) * sin(2x) ---
    ! Exacta: (e^(3x)/13) * (3sin(2x) - 2cos(2x))
    ! f''(x): e^(3x) * (5sin(2x) + 12cos(2x))
    function f_h(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = exp(3.0_dp * x) * sin(2.0_dp * x)
    end function f_h
    function F_exact_h(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = (exp(3.0_dp*x)/13.0_dp) * (3.0_dp*sin(2.0_dp*x) - 2.0_dp*cos(2.0_dp*x))
    end function F_exact_h
    function d2f_h(x) result(y)
        real(dp), intent(in) :: x
        real(dp) :: y
        y = exp(3.0_dp*x) * (5.0_dp*sin(2.0_dp*x) + 12.0_dp*cos(2.0_dp*x))
    end function d2f_h

end module analisis_error_trap

program ejercicio3_cap43
    use analisis_error_trap
    implicit none
    
    print *, "==================================================================="
    print *, " Solucion Ejercicio 3 - Seccion 4.3 (Analisis Error Trapecio)"
    print *, "==================================================================="
    print *, " Caso |  Integral Exacta  |  Aprox. Trapecio  |  Error Real   |  Cota Teorica"
    print *, "-------------------------------------------------------------------"

    call procesar("a", 0.5_dp, 1.0_dp, f_a, F_exact_a, d2f_a)
    call procesar("b", 0.0_dp, 0.5_dp, f_b, F_exact_b, d2f_b)
    call procesar("c", 1.0_dp, 1.5_dp, f_c, F_exact_c, d2f_c)
    call procesar("d", 0.0_dp, 1.0_dp, f_d, F_exact_d, d2f_d)
    call procesar("e", 1.0_dp, 1.6_dp, f_e, F_exact_e, d2f_e)
    call procesar("f", 0.0_dp, 0.35_dp, f_f, F_exact_f, d2f_f)
    call procesar("g", 0.0_dp, pi/3.0_dp, f_g, F_exact_g, d2f_g)
    call procesar("h", 0.0_dp, pi/4.0_dp, f_h, F_exact_h, d2f_h)

    print *, "==================================================================="

contains

    subroutine procesar(caso, a, b, f, F_prim, d2f)
        character(len=*), intent(in) :: caso
        real(dp), intent(in) :: a, b
        real(dp) :: h, exact, aprox, err_real, max_d2f, err_bound, x_test
        integer :: i, n_steps
        
        ! Interfaces para funciones pasadas como argumentos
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
        ! Encontramos el maximo de f'' escaneando el intervalo
        n_steps = 1000
        max_d2f = 0.0_dp
        do i = 0, n_steps
            x_test = a + (h * real(i, dp) / real(n_steps, dp))
            max_d2f = max(max_d2f, abs(d2f(x_test)))
        end do
        
        err_bound = (h**3 / 12.0_dp) * max_d2f

        write(*, '(2X, A, 3X, "| ", F15.7, " | ", F15.7, " | ", F11.7, " | ", F11.7)') &
            caso, exact, aprox, err_real, err_bound

    end subroutine procesar

end program ejercicio3_cap43
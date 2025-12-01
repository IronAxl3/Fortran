! ==============================================================================
! EJERCICIO 7 - SECCIÓN 4.1
!
! Enunciado: Los datos del Ejercicio 5 se tomaron de las siguientes funciones.
! Calcule los errores reales y encuentre cotas de error.
!
! Fórmulas de Cota de Error (O(h^2)):
!   - Puntos Interiores (Centrada):  |E| <= (h^2 / 6) * max|f'''(z)|
!   - Puntos Extremos (3-Puntos):    |E| <= (h^2 / 3) * max|f'''(z)|
! ==============================================================================

module funciones_derivas
    implicit none
    integer, parameter :: dp = selected_real_kind(15, 307)
contains

    ! --- Caso A: f(x) = e^(2x) ---
    function f_a(x) result(res)
        real(dp), intent(in) :: x
        real(dp) :: res
        res = exp(2.0_dp * x)
    end function f_a

    function df_a(x) result(res) ! Derivada Exacta
        real(dp), intent(in) :: x
        real(dp) :: res
        res = 2.0_dp * exp(2.0_dp * x)
    end function df_a

    function d3f_a(x) result(res) ! 3ra Derivada (para cota)
        real(dp), intent(in) :: x
        real(dp) :: res
        res = 8.0_dp * exp(2.0_dp * x)
    end function d3f_a

    ! --- Caso B: f(x) = x * ln(x) ---
    function f_b(x) result(res)
        real(dp), intent(in) :: x
        real(dp) :: res
        res = x * log(x)
    end function f_b

    function df_b(x) result(res)
        real(dp), intent(in) :: x
        real(dp) :: res
        res = log(x) + 1.0_dp
    end function df_b

    function d3f_b(x) result(res)
        real(dp), intent(in) :: x
        real(dp) :: res
        res = -1.0_dp / (x**2)
    end function d3f_b

    ! --- Caso C: f(x) = x*cos(x) - x^2*sin(x) ---
    function f_c(x) result(res)
        real(dp), intent(in) :: x
        real(dp) :: res
        res = x*cos(x) - (x**2)*sin(x)
    end function f_c

    function df_c(x) result(res)
        real(dp), intent(in) :: x
        real(dp) :: res
        res = (1.0_dp - x**2)*cos(x) - 3.0_dp*x*sin(x)
    end function df_c

    function d3f_c(x) result(res)
        real(dp), intent(in) :: x
        real(dp) :: res
        res = (x**2 - 9.0_dp)*cos(x) + 7.0_dp*x*sin(x)
    end function d3f_c

    ! --- Caso D: f(x) = 2(ln x)^2 + 3 sin(x) ---
    function f_d(x) result(res)
        real(dp), intent(in) :: x
        real(dp) :: res
        res = 2.0_dp * (log(x)**2) + 3.0_dp * sin(x)
    end function f_d

    function df_d(x) result(res)
        real(dp), intent(in) :: x
        real(dp) :: res
        res = (4.0_dp * log(x) / x) + 3.0_dp * cos(x)
    end function df_d

    function d3f_d(x) result(res)
        real(dp), intent(in) :: x
        real(dp) :: res
        res = ((8.0_dp * log(x) - 12.0_dp)/(x**3)) - 3.0_dp*cos(x)
    end function d3f_d

end module funciones_derivas

program ejercicio7_cap41
    use funciones_derivas
    implicit none
    
    real(dp) :: x_a(4), x_b(4), x_c(4), x_d(4)

    print *, "============================================================"
    print *, " Solucion Ejercicio 7 - Seccion 4.1 (Analisis de Error)"
    print *, "============================================================"
    print *, ""

    ! Definición de puntos
    x_a = (/ 1.1_dp, 1.2_dp, 1.3_dp, 1.4_dp /)
    x_b = (/ 8.1_dp, 8.3_dp, 8.5_dp, 8.7_dp /)
    x_c = (/ 2.9_dp, 3.0_dp, 3.1_dp, 3.2_dp /)
    x_d = (/ 2.0_dp, 2.1_dp, 2.2_dp, 2.3_dp /)

    ! Llamadas al procesador
    call procesar_caso("A: e^(2x)", x_a, f_a, df_a, d3f_a)
    call procesar_caso("B: x ln(x)", x_b, f_b, df_b, d3f_b)
    call procesar_caso("C: xcos(x)-x^2sin(x)", x_c, f_c, df_c, d3f_c)
    call procesar_caso("D: 2(ln x)^2+3sin(x)", x_d, f_d, df_d, d3f_d)

contains

    subroutine procesar_caso(titulo, x, f, df, d3f)
        character(len=*), intent(in) :: titulo
        real(dp), intent(in) :: x(4)
        
        ! Interfaces para recibir funciones como argumentos
        interface
            function f(val) result(r)
                import dp
                real(dp), intent(in) :: val
                real(dp) :: r
            end function f
            function df(val) result(r)
                import dp
                real(dp), intent(in) :: val
                real(dp) :: r
            end function df
            function d3f(val) result(r)
                import dp
                real(dp), intent(in) :: val
                real(dp) :: r
            end function d3f
        end interface

        real(dp) :: h, num_deriv, ex_deriv, err_real, max_d3, cota
        integer :: i
        real(dp) :: term3_puntos, term_centrada

        h = x(2) - x(1)
        term3_puntos = (h**2) / 3.0_dp
        term_centrada = (h**2) / 6.0_dp

        print *, "--- Caso ", titulo, " (h =", h, ") ---"
        print *, "  x   |  Numerica  |   Exacta   |  Err Real  | Cota Error"
        print *, "------------------------------------------------------------"

        do i = 1, 4
            ex_deriv = df(x(i))
            
            if (i == 1) then
                ! Extremo Izquierdo (3 puntos progresiva)
                ! usa x(1), x(2), x(3)
                num_deriv = (-3.0_dp*f(x(1)) + 4.0_dp*f(x(2)) - f(x(3))) / (2.0_dp*h)
                ! Cota: max|f'''| en [x(1), x(3)]
                max_d3 = max(abs(d3f(x(1))), abs(d3f(x(3)))) 
                cota = term3_puntos * max_d3

            else if (i == 4) then
                ! Extremo Derecho (3 puntos regresiva)
                ! usa x(2), x(3), x(4)
                num_deriv = (f(x(2)) - 4.0_dp*f(x(3)) + 3.0_dp*f(x(4))) / (2.0_dp*h)
                ! Cota: max|f'''| en [x(2), x(4)]
                max_d3 = max(abs(d3f(x(2))), abs(d3f(x(4))))
                cota = term3_puntos * max_d3

            else
                ! Centro (Diferencia Central)
                ! usa x(i-1), x(i+1)
                num_deriv = (f(x(i+1)) - f(x(i-1))) / (2.0_dp*h)
                ! Cota: max|f'''| en [x(i-1), x(i+1)]
                max_d3 = max(abs(d3f(x(i-1))), abs(d3f(x(i+1))))
                cota = term_centrada * max_d3
            end if

            err_real = abs(num_deriv - ex_deriv)
            
            write(*, '(F5.2, " | ", F10.6, " | ", F10.6, " | ", F10.7, " | ", F10.7)') &
                x(i), num_deriv, ex_deriv, err_real, cota
        end do
        print *, ""

    end subroutine procesar_caso

end program ejercicio7_cap41
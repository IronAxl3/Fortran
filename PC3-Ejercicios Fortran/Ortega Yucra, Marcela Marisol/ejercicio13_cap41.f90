! ==============================================================================
! EJERCICIO 13 - SECCIÓN 4.1
!
! Enunciado: Use los datos y las cotas de derivadas dadas para aproximar f'(3)
! con la mayor precisión posible.
!
! Datos:
!   x:    1       2       3       4       5
!   f(x): 2.4142  2.6734  2.8974  3.0976  3.2804
!
! Cotas de Derivadas en [1, 5]:
!   |f'|<=2, |f''|<=3, |f'''|<=6, |f(4)|<=12, |f(5)|<=23
!
! Estrategia:
!   Comparar el error teórico de la fórmula de 3 puntos vs 5 puntos.
!   - Error 3-ptos: (h^2 / 6) * max|f'''|
!   - Error 5-ptos: (h^4 / 30) * max|f(5)|
! ==============================================================================

program ejercicio13_cap41
    implicit none
    integer, parameter :: dp = selected_real_kind(15, 307)
    
    ! Datos del problema
    real(dp) :: x(5), f(5)
    real(dp) :: h, deriv_3pt, deriv_5pt
    real(dp) :: error_3pt_teorico, error_5pt_teorico
    real(dp) :: max_d3, max_d5
    integer :: i_center

    print *, "============================================================"
    print *, " Solucion Ejercicio 13 - Seccion 4.1 (Derivacion Numerica)"
    print *, "============================================================"
    print *, ""

    ! Inicializacion de datos
    x = (/ 1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp /)
    f = (/ 2.4142_dp, 2.6734_dp, 2.8974_dp, 3.0976_dp, 3.2804_dp /)
    
    ! Cotas dadas en el enunciado
    max_d3 = 6.0_dp   ! Cota para f'''
    max_d5 = 23.0_dp  ! Cota para f(5)

    ! El punto de interés es x=3, que está en el índice 3
    i_center = 3
    h = x(2) - x(1) ! h = 1.0

    print *, "Datos:"
    print *, "  Punto interes: x =", x(i_center)
    print *, "  Paso h       :", h
    print *, ""

    ! -----------------------------------------------------------
    ! 1. Calculo con Formula de 3 Puntos (Centrada)
    ! f'(x0) ~ (f(x0+h) - f(x0-h)) / 2h
    ! -----------------------------------------------------------
    deriv_3pt = (f(i_center + 1) - f(i_center - 1)) / (2.0_dp * h)
    
    ! Cota de Error Teorica: (h^2 / 6) * M3
    error_3pt_teorico = (h**2 / 6.0_dp) * max_d3

    print *, "--- Metodo 1: Formula de 3 Puntos (Centrada) ---"
    print *, "  f'(3) Aprox  :", deriv_3pt
    print *, "  Cota Error   :", error_3pt_teorico
    print *, "  Formula      : (f(4) - f(2)) / 2h"
    print *, ""

    ! -----------------------------------------------------------
    ! 2. Calculo con Formula de 5 Puntos (Centrada)
    ! f'(x0) ~ ( f(x0-2h) - 8f(x0-h) + 8f(x0+h) - f(x0+2h) ) / 12h
    ! -----------------------------------------------------------
    deriv_5pt = ( f(i_center - 2) - 8.0_dp * f(i_center - 1) + &
                  8.0_dp * f(i_center + 1) - f(i_center + 2) ) / (12.0_dp * h)

    ! Cota de Error Teorica: (h^4 / 30) * M5
    error_5pt_teorico = (h**4 / 30.0_dp) * max_d5

    print *, "--- Metodo 2: Formula de 5 Puntos (Centrada) ---"
    print *, "  f'(3) Aprox  :", deriv_5pt
    print *, "  Cota Error   :", error_5pt_teorico
    print *, "  Formula      : (f(1) - 8f(2) + 8f(4) - f(5)) / 12h"
    print *, ""

    ! -----------------------------------------------------------
    ! 3. Conclusion
    ! -----------------------------------------------------------
    print *, "--- Conclusion ---"
    if (error_5pt_teorico < error_3pt_teorico) then
        print *, "  La formula de 5 puntos es mas precisa (menor cota error)."
        print *, "  Resultado Final: ", deriv_5pt
        print *, "  Incertidumbre  : +/- ", error_5pt_teorico
    else
        print *, "  La formula de 3 puntos es mas precisa."
        print *, "  Resultado Final: ", deriv_3pt
    end if
    print *, "============================================================"

end program ejercicio13_cap41
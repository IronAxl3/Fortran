! ==============================================================================
! EJERCICIO 22 - SECCIÓN 4.1 (APLICADO)
!
! Enunciado: En un circuito con voltaje E(t), inductancia L y resistencia R,
! la primera ley de Kirchhoff da la relación: E(t) = L(di/dt) + Ri.
!
! Datos:
!   L = 0.98 henrios, R = 0.142 ohms
!   t = [1.00, 1.01, 1.02, 1.03, 1.04]
!   i = [3.10, 3.12, 3.14, 3.18, 3.24]
!
! Objetivo: Aproximar E(t) para cada tiempo dado.
! ==============================================================================

program ejercicio22_cap41
    implicit none
    integer, parameter :: dp = selected_real_kind(15, 307)

    ! Constantes del circuito
    real(dp), parameter :: L = 0.98_dp
    real(dp), parameter :: R = 0.142_dp
    
    ! Datos experimentales
    real(dp) :: t(5), i_amp(5)
    real(dp) :: h, didt, voltaje
    integer :: k
    character(len=20) :: metodo

    print *, "============================================================"
    print *, " Solucion Ejercicio 22 - Seccion 4.1 (Ley de Kirchhoff)"
    print *, "============================================================"
    print *, ""
    print *, "Parametros:"
    print *, "  Inductancia (L):", L, " H"
    print *, "  Resistencia (R):", R, " Ohm"
    print *, ""

    ! Inicialización de datos
    t = (/ 1.00_dp, 1.01_dp, 1.02_dp, 1.03_dp, 1.04_dp /)
    i_amp = (/ 3.10_dp, 3.12_dp, 3.14_dp, 3.18_dp, 3.24_dp /)
    
    ! Paso de tiempo h (asumimos constante)
    h = t(2) - t(1) ! 0.01

    print *, "   t (s)  |  i (A)   | di/dt (A/s) | Voltaje E(t) | Formula Derivada"
    print *, "---------------------------------------------------------------------"

    do k = 1, 5
        ! Calculo de la derivada di/dt usando formulas de 3 puntos
        if (k == 1) then
            ! Extremo Inicial: 3 Puntos Progresiva
            ! f'(x0) = (1/2h) * [-3f(x0) + 4f(x1) - f(x2)]
            didt = (-3.0_dp*i_amp(k) + 4.0_dp*i_amp(k+1) - i_amp(k+2)) / (2.0_dp*h)
            metodo = "3-Ptos Progresiva"
            
        else if (k == 5) then
            ! Extremo Final: 3 Puntos Regresiva
            ! f'(xn) = (1/2h) * [f(xn-2) - 4f(xn-1) + 3f(xn)]
            didt = (i_amp(k-2) - 4.0_dp*i_amp(k-1) + 3.0_dp*i_amp(k)) / (2.0_dp*h)
            metodo = "3-Puntos Regresiva"
            
        else
            ! Puntos Interiores: Diferencia Central
            ! f'(xi) = (1/2h) * [f(xi+1) - f(xi-1)]
            didt = (i_amp(k+1) - i_amp(k-1)) / (2.0_dp*h)
            metodo = "Diferencia Central"
        end if

        ! Calculo del Voltaje usando la Ecuacion Diferencial
        ! E = L * (di/dt) + R * i
        voltaje = L * didt + R * i_amp(k)

        write(*, '(F6.2, "    | ", F6.2, "   | ", F8.3, "    | ", F9.4, "    | ", A)') &
            t(k), i_amp(k), didt, voltaje, metodo
    end do
    
    print *, "============================================================"

end program ejercicio22_cap41
! ==============================================================================
! EJERCICIO 23 - SECCIÓN 4.1 (APLICADO)
!
! Enunciado: Predecir la velocidad de un automovil dados sus datos de posicion.
!
! Datos (Tiempo t vs Distancia s):
!   t:   0    3    5    8    10   13
!   s:   0   225  383  623  742  993
!
! Reto: Los pasos de tiempo NO son constantes (3s, 2s, 3s...).
! Solución: Usar la derivada del Polinomio de Interpolación de Lagrange
!           usando 3 puntos de soporte para cada estimación.
!
! Velocidad v(t) = ds/dt
! ==============================================================================

program ejercicio23_cap41
    implicit none
    integer, parameter :: dp = selected_real_kind(15, 307)
    
    integer, parameter :: N = 6
    real(dp) :: t(N), s(N)
    real(dp) :: velocidad
    integer :: i
    
    ! Datos del problema
    t = (/ 0.0_dp,   3.0_dp,   5.0_dp,   8.0_dp,  10.0_dp,  13.0_dp /)
    s = (/ 0.0_dp, 225.0_dp, 383.0_dp, 623.0_dp, 742.0_dp, 993.0_dp /)

    print *, "============================================================"
    print *, " Solucion Ejercicio 23 - Seccion 4.1 (Paso Variable)"
    print *, "============================================================"
    print *, ""
    print *, "   t (s)  | Distancia (ft) | Velocidad (ft/s)"
    print *, "---------------------------------------------------"

    do i = 1, N
        if (i == 1) then
            ! Extremo Inicial: Usamos t(1), t(2), t(3)
            ! Evaluamos la derivada en t(1)
            velocidad = deriv_lagrange_3pt(t(1), t(2), t(3), &
                                           s(1), s(2), s(3), t(1))
                                           
        else if (i == N) then
            ! Extremo Final: Usamos t(N-2), t(N-1), t(N)
            ! Evaluamos la derivada en t(N)
            velocidad = deriv_lagrange_3pt(t(N-2), t(N-1), t(N), &
                                           s(N-2), s(N-1), s(N), t(N))
            
        else
            ! Puntos Interiores: Usamos el punto anterior, el actual y el siguiente
            ! t(i-1), t(i), t(i+1). Evaluamos en t(i).
            velocidad = deriv_lagrange_3pt(t(i-1), t(i), t(i+1), &
                                           s(i-1), s(i), s(i+1), t(i))
        end if

        write(*, '(F6.1, "    | ", F10.1, "     | ", F10.4)') &
            t(i), s(i), velocidad
    end do
    
    print *, "============================================================"

contains

    ! --------------------------------------------------------------------------
    ! Función: Calcula P'(t_eval) donde P es el polinomio que pasa por 3 puntos.
    ! Funciona para puntos NO equiespaciados.
    ! --------------------------------------------------------------------------
    function deriv_lagrange_3pt(x0, x1, x2, y0, y1, y2, x_eval) result(res)
        real(dp), intent(in) :: x0, x1, x2  ! Puntos en x (tiempo)
        real(dp), intent(in) :: y0, y1, y2  ! Puntos en y (distancia)
        real(dp), intent(in) :: x_eval      ! Donde queremos la derivada
        real(dp) :: res
        
        real(dp) :: L0_prime, L1_prime, L2_prime
        
        ! Derivada del término L0(x) = (x-x1)(x-x2) / (x0-x1)(x0-x2)
        ! L0'(x) = (2x - x1 - x2) / denom0
        L0_prime = (2.0_dp*x_eval - x1 - x2) / ((x0 - x1) * (x0 - x2))
        
        ! Derivada del término L1(x) = (x-x0)(x-x2) / (x1-x0)(x1-x2)
        L1_prime = (2.0_dp*x_eval - x0 - x2) / ((x1 - x0) * (x1 - x2))
        
        ! Derivada del término L2(x) = (x-x0)(x-x1) / (x2-x0)(x2-x1)
        L2_prime = (2.0_dp*x_eval - x0 - x1) / ((x2 - x0) * (x2 - x1))
        
        ! P'(x) = y0*L0' + y1*L1' + y2*L2'
        res = y0 * L0_prime + y1 * L1_prime + y2 * L2_prime
        
    end function deriv_lagrange_3pt

end program ejercicio23_cap41
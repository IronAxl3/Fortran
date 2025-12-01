! ==============================================================================
! EJERCICIO 6 - SECCIÓN 4.1
!
! Enunciado: Use la fórmula de tres puntos más adecuada para determinar todas
! las entradas faltantes en las tablas.
!
! Datos:
!   a) x: -0.3, -0.2, -0.1,  0.0 | f(x): -0.27652, -0.25074, -0.16134, 0.0
!   b) x:  7.4,  7.6,  7.8,  8.0 | f(x): -68.3193, -71.6982, -75.1576, -78.6974
!   c) x:  1.1,  1.2,  1.3,  1.4 | f(x):  1.52918,  1.64024,  1.70470,  1.71277
!   d) x: -2.7, -2.5, -2.3, -2.1 | f(x): 0.054797,  0.11342,  0.65536,  0.98472
! ==============================================================================

program ejercicio6_cap41
    implicit none
    integer, parameter :: dp = selected_real_kind(15, 307)
    
    ! Arreglos para los datos
    real(dp) :: x_a(4), f_a(4)
    real(dp) :: x_b(4), f_b(4)
    real(dp) :: x_c(4), f_c(4)
    real(dp) :: x_d(4), f_d(4)

    print *, "============================================================"
    print *, " Solucion Ejercicio 6 - Seccion 4.1"
    print *, "============================================================"
    print *, ""

    ! --- CASO A ---
    x_a = (/ -0.3_dp, -0.2_dp, -0.1_dp, 0.0_dp /)
    f_a = (/ -0.27652_dp, -0.25074_dp, -0.16134_dp, 0.00000_dp /)
    call resolver_derivadas("A", 4, x_a, f_a)

    ! --- CASO B ---
    x_b = (/ 7.4_dp, 7.6_dp, 7.8_dp, 8.0_dp /)
    f_b = (/ -68.3193_dp, -71.6982_dp, -75.1576_dp, -78.6974_dp /)
    call resolver_derivadas("B", 4, x_b, f_b)

    ! --- CASO C ---
    x_c = (/ 1.1_dp, 1.2_dp, 1.3_dp, 1.4_dp /)
    f_c = (/ 1.52918_dp, 1.64024_dp, 1.70470_dp, 1.71277_dp /)
    call resolver_derivadas("C", 4, x_c, f_c)

    ! --- CASO D ---
    x_d = (/ -2.7_dp, -2.5_dp, -2.3_dp, -2.1_dp /)
    f_d = (/ 0.054797_dp, 0.11342_dp, 0.65536_dp, 0.98472_dp /)
    call resolver_derivadas("D", 4, x_d, f_d)

    print *, "============================================================"

contains

    subroutine resolver_derivadas(caso, n, x, f)
        character(len=*), intent(in) :: caso
        integer, intent(in) :: n
        real(dp), intent(in) :: x(n), f(n)
        
        real(dp) :: h, deriv
        integer :: i
        character(len=25) :: metodo

        ! Calculo del paso h (asumiendo equiespaciado)
        h = x(2) - x(1)

        print *, "--- CASO ", caso, " (h =", h, ") ---"
        print *, "   x    |    f(x)     |  f'(x) Aprox. | Formula"
        print *, "------------------------------------------------------------"

        do i = 1, n
            if (i == 1) then
                ! Extremo Inicial: 3 puntos progresiva
                ! f'(x0) = (1/2h) * [-3f(x0) + 4f(x1) - f(x2)]
                deriv = (-3.0_dp*f(i) + 4.0_dp*f(i+1) - f(i+2)) / (2.0_dp*h)
                metodo = "3-Ptos Progresiva"
            else if (i == n) then
                ! Extremo Final: 3 puntos regresiva
                ! f'(xn) = (1/2h) * [f(xn-2) - 4f(xn-1) + 3f(xn)]
                deriv = (f(i-2) - 4.0_dp*f(i-1) + 3.0_dp*f(i)) / (2.0_dp*h)
                metodo = "3-Puntos Regresiva"
            else
                ! Puntos Interiores: Diferencia Central
                ! f'(xi) = (1/2h) * [f(xi+1) - f(xi-1)]
                deriv = (f(i+1) - f(i-1)) / (2.0_dp*h)
                metodo = "Diferencia Central"
            end if

            write(*, '(F6.2, "  | ", F11.6, " | ", F11.6, "   | ", A)') &
                x(i), f(i), deriv, metodo
        end do
        print *, "" 
    end subroutine resolver_derivadas

end program ejercicio6_cap41
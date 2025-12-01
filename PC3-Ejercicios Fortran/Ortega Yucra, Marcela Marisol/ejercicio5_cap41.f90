! ==============================================================================
! EJERCICIO 5 - SECCIÓN 4.1
!
! Enunciado: Utilice la fórmula de tres puntos más adecuada para determinar
! todas las entradas faltantes en las tablas.
!
! Estrategia:
!   - Puntos interiores: Fórmula del Punto Medio (Centrada).
!   - Puntos extremos: Fórmula de Tres Puntos (Endpoint).
!
! Error esperado: O(h^2)
! ==============================================================================

program ejercicio5_cap41
    implicit none
    integer, parameter :: dp = selected_real_kind(15, 307)
    
    ! Declaramos arreglos para los 4 casos
    real(dp) :: x_a(4), f_a(4)
    real(dp) :: x_b(4), f_b(4)
    real(dp) :: x_c(4), f_c(4)
    real(dp) :: x_d(4), f_d(4)

    print *, "============================================================"
    print *, " Solucion Ejercicio 5 - Seccion 4.1 (Formulas de 3 Puntos)"
    print *, "============================================================"
    print *, ""

    ! --- CASO A ---
    x_a = (/ 1.1_dp, 1.2_dp, 1.3_dp, 1.4_dp /)
    f_a = (/ 9.025013_dp, 11.02318_dp, 13.46374_dp, 16.44465_dp /)
    call resolver_derivadas("A", 4, x_a, f_a)

    ! --- CASO B ---
    x_b = (/ 8.1_dp, 8.3_dp, 8.5_dp, 8.7_dp /)
    f_b = (/ 16.94410_dp, 17.56492_dp, 18.19056_dp, 18.82091_dp /)
    call resolver_derivadas("B", 4, x_b, f_b)

    ! --- CASO C ---
    x_c = (/ 2.9_dp, 3.0_dp, 3.1_dp, 3.2_dp /)
    f_c = (/ -4.827866_dp, -4.240058_dp, -3.496909_dp, -2.596792_dp /)
    call resolver_derivadas("C", 4, x_c, f_c)

    ! --- CASO D ---
    x_d = (/ 2.0_dp, 2.1_dp, 2.2_dp, 2.3_dp /)
    f_d = (/ 3.6887983_dp, 3.6905701_dp, 3.6688192_dp, 3.6245909_dp /)
    call resolver_derivadas("D", 4, x_d, f_d)

    print *, "============================================================"

contains

    ! Subrutina genérica para aplicar la lógica de 3 puntos
    subroutine resolver_derivadas(caso, n, x, f)
        character(len=*), intent(in) :: caso
        integer, intent(in) :: n
        real(dp), intent(in) :: x(n), f(n)
        
        real(dp) :: h, deriv
        integer :: i
        character(len=20) :: metodo

        ! Calculamos h asumiendo puntos equiespaciados
        h = x(2) - x(1)

        print *, "--- CASO ", caso, " (h =", h, ") ---"
        print *, "   x    |    f(x)     |  f'(x) Aprox. | Formula Usada"
        print *, "------------------------------------------------------------"

        do i = 1, n
            if (i == 1) then
                ! Extremo Inicial: Fórmula de 3 puntos progresiva (Endpoint Forward)
                ! f'(x0) = (1/2h) * [-3f(x0) + 4f(x1) - f(x2)]
                deriv = (-3.0_dp*f(i) + 4.0_dp*f(i+1) - f(i+2)) / (2.0_dp*h)
                metodo = "3-Puntos (Inicio)"
            else if (i == n) then
                ! Extremo Final: Fórmula de 3 puntos regresiva (Endpoint Backward)
                ! f'(xn) = (1/2h) * [f(xn-2) - 4f(xn-1) + 3f(xn)]
                deriv = (f(i-2) - 4.0_dp*f(i-1) + 3.0_dp*f(i)) / (2.0_dp*h)
                metodo = "3-Puntos (Final)"
            else
                ! Puntos Interiores: Fórmula del Punto Medio (Midpoint / Centrada)
                ! f'(xi) = (1/2h) * [f(xi+1) - f(xi-1)]
                deriv = (f(i+1) - f(i-1)) / (2.0_dp*h)
                metodo = "Punto Medio"
            end if

            write(*, '(F6.2, "  | ", F11.6, " | ", F11.6, "   | ", A)') &
                x(i), f(i), deriv, metodo
        end do
        print *, "" ! Espacio
    end subroutine resolver_derivadas

end program ejercicio5_cap41
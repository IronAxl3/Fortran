! ==============================================================================
! EJERCICIO 2 - SECCIÓN 4.1
!
! Enunciado: Utilice las fórmulas de diferencias hacia adelante y de diferencias
! hacia atrás para determinar todas las entradas faltantes en las tablas.
!
! Datos recuperados del contexto (verificados con Ejercicio 4):
! a. x = [-0.3, -0.2, -0.1], f(x) = [1.9507, 2.0421, 2.0601]
! b. x = [1.0, 1.2, 1.4],    f(x) = [1.0000, 1.2625, 1.6595]
! ==============================================================================

program ejercicio_2_cap41
    implicit none
    
    integer, parameter :: dp = selected_real_kind(15, 307)
    
    ! --- Variables Parte A ---
    real(dp) :: x_a(3), f_a(3), h_a
    ! --- Variables Parte B ---
    real(dp) :: x_b(3), f_b(3), h_b
    
    print *, "==========================================="
    print *, " Solucion Ejercicio 2 - Seccion 4.1"
    print *, "==========================================="
    print *, ""

    ! ========================
    !        PARTE A
    ! ========================
    x_a = (/ -0.3_dp, -0.2_dp, -0.1_dp /)
    f_a = (/ 1.9507_dp, 2.0421_dp, 2.0601_dp /)
    ! Calculamos h automáticamente
    h_a = x_a(2) - x_a(1) 

    print *, "--- PARTE A (h =", h_a, ") ---"
    print *, " x        |  f(x)      |  f'(x) Aprox. | Metodo"
    print *, "--------------------------------------------------------"

    ! x = -0.3: Solo Diferencia Hacia Adelante (Forward)
    ! f'(x0) ~ (f(x1) - f(x0)) / h
    write(*, '(F8.4, " | ", F8.4, " | ", F9.4, "   | Adelante")') &
        x_a(1), f_a(1), (f_a(2) - f_a(1)) / h_a

    ! x = -0.2: Punto central, podemos calcular ambas para comparar
    ! Hacia Atrás (Backward): f'(x1) ~ (f(x1) - f(x0)) / h
    write(*, '(F8.4, " | ", F8.4, " | ", F9.4, "   | Atras")') &
        x_a(2), f_a(2), (f_a(2) - f_a(1)) / h_a
    ! Hacia Adelante (Forward): f'(x1) ~ (f(x2) - f(x1)) / h
    write(*, '(9X, "| ", 9X, "| ", F9.4, "   | Adelante")') &
        (f_a(3) - f_a(2)) / h_a

    ! x = -0.1: Solo Diferencia Hacia Atrás (Backward)
    ! f'(x2) ~ (f(x2) - f(x1)) / h
    write(*, '(F8.4, " | ", F8.4, " | ", F9.4, "   | Atras")') &
        x_a(3), f_a(3), (f_a(3) - f_a(2)) / h_a

    print *, ""
    print *, ""

    ! ========================
    !        PARTE B
    ! ========================
    x_b = (/ 1.0_dp, 1.2_dp, 1.4_dp /)
    f_b = (/ 1.0000_dp, 1.2625_dp, 1.6595_dp /)
    h_b = x_b(2) - x_b(1)

    print *, "--- PARTE B (h =", h_b, ") ---"
    print *, " x        |  f(x)      |  f'(x) Aprox. | Metodo"
    print *, "--------------------------------------------------------"

    ! x = 1.0: Adelante
    write(*, '(F8.4, " | ", F8.4, " | ", F9.4, "   | Adelante")') &
        x_b(1), f_b(1), (f_b(2) - f_b(1)) / h_b

    ! x = 1.2: Centro
    write(*, '(F8.4, " | ", F8.4, " | ", F9.4, "   | Atras")') &
        x_b(2), f_b(2), (f_b(2) - f_b(1)) / h_b
    write(*, '(9X, "| ", 9X, "| ", F9.4, "   | Adelante")') &
        (f_b(3) - f_b(2)) / h_b

    ! x = 1.4: Atrás
    write(*, '(F8.4, " | ", F8.4, " | ", F9.4, "   | Atras")') &
        x_b(3), f_b(3), (f_b(3) - f_b(2)) / h_b

    print *, "==========================================="

end program ejercicio_2_cap41
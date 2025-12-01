! ==============================================================================
! EJERCICIO 1 - SECCIÓN 4.1
!
! Enunciado: Utilice las fórmulas de diferencias hacia adelante y de diferencias
! hacia atrás para determinar todas las entradas faltantes en las tablas.
!
! Fórmulas utilizadas (Error O(h)):
!   Diferencia Hacia Adelante: f'(x0) ~ (f(x0 + h) - f(x0)) / h
!   Diferencia Hacia Atrás:    f'(x0) ~ (f(x0) - f(x0 - h)) / h
! ==============================================================================

program ejercicio_4_1_1
    implicit none
    
    ! Definimos precisión doble para mayor exactitud numérica
    integer, parameter :: dp = selected_real_kind(15, 307)
    
    ! Variables para el caso (a)
    real(dp) :: x_a(3), f_a(3), h_a
    ! Variables para el caso (b)
    real(dp) :: x_b(3), f_b(3), h_b
    
    integer :: i

    print *, "==========================================="
    print *, " Solucion Ejercicio 1 - Seccion 4.1"
    print *, "==========================================="
    print *, ""

    ! ---------------------------------------------------------
    ! PARTE A
    ! Datos: x = [0.5, 0.6, 0.7], f(x) = [0.4794, 0.5646, 0.6442]
    ! ---------------------------------------------------------
    x_a = (/ 0.5_dp, 0.6_dp, 0.7_dp /)
    f_a = (/ 0.4794_dp, 0.5646_dp, 0.6442_dp /)
    h_a = 0.1_dp  ! Paso h calculado (0.6 - 0.5)

    print *, "--- PARTE A (h = 0.1) ---"
    print *, " x      |  f(x)    |  f'(x) Estimada"
    print *, "-------------------------------------------"

    ! Para el primer punto (x=0.5), solo podemos usar Diferencia Hacia Adelante
    ! f'(x0) ~ (f(x1) - f(x0)) / h
    write(*, '(F5.2, " | ", F8.4, " | ", F8.4, " (Adelante)")') &
        x_a(1), f_a(1), (f_a(2) - f_a(1)) / h_a

    ! Para el punto medio (x=0.6), podemos usar ambas para ver la diferencia
    ! Backward usando x=0.5
    write(*, '(F5.2, " | ", F8.4, " | ", F8.4, " (Atras)")') &
        x_a(2), f_a(2), (f_a(2) - f_a(1)) / h_a
    ! Forward usando x=0.7
    write(*, '(5x, " | ", 8x, " | ", F8.4, " (Adelante)")') &
        (f_a(3) - f_a(2)) / h_a

    ! Para el último punto (x=0.7), solo podemos usar Diferencia Hacia Atrás
    ! f'(x2) ~ (f(x2) - f(x1)) / h
    write(*, '(F5.2, " | ", F8.4, " | ", F8.4, " (Atras)")') &
        x_a(3), f_a(3), (f_a(3) - f_a(2)) / h_a

    print *, ""
    print *, ""

    ! ---------------------------------------------------------
    ! PARTE B
    ! Datos: x = [0.0, 0.2, 0.4], f(x) = [0.00000, 0.74140, 1.3718]
    ! ---------------------------------------------------------
    x_b = (/ 0.0_dp, 0.2_dp, 0.4_dp /)
    f_b = (/ 0.00000_dp, 0.74140_dp, 1.37180_dp /)
    h_b = 0.2_dp ! Paso h calculado (0.2 - 0.0)

    print *, "--- PARTE B (h = 0.2) ---"
    print *, " x      |  f(x)    |  f'(x) Estimada"
    print *, "-------------------------------------------"

    ! Primer punto (x=0.0) -> Diferencia Hacia Adelante
    write(*, '(F5.2, " | ", F8.5, " | ", F8.5, " (Adelante)")') &
        x_b(1), f_b(1), (f_b(2) - f_b(1)) / h_b

    ! Punto medio (x=0.2) -> Ambas
    write(*, '(F5.2, " | ", F8.5, " | ", F8.5, " (Atras)")') &
        x_b(2), f_b(2), (f_b(2) - f_b(1)) / h_b
    write(*, '(5x, " | ", 8x, " | ", F8.5, " (Adelante)")') &
        (f_b(3) - f_b(2)) / h_b

    ! Último punto (x=0.4) -> Diferencia Hacia Atrás
    write(*, '(F5.2, " | ", F8.5, " | ", F8.5, " (Atras)")') &
        x_b(3), f_b(3), (f_b(3) - f_b(2)) / h_b

    print *, "==========================================="

end program ejercicio_4_1_1
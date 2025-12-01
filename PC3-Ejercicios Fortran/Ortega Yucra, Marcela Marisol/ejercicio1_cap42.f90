! ==============================================================================
! EJERCICIO 1 - SECCIÓN 4.2
!
! Enunciado: Aplique extrapolación de Richardson para determinar N3(h).
!
! Fórmulas:
!   N1(h) = (f(x0+h) - f(x0-h)) / 2h
!   Nj(h) = N_{j-1}(h/2) + (N_{j-1}(h/2) - N_{j-1}(h)) / (4^(j-1) - 1)
!
! Funciones:
!   a) f(x) = ln(x)        x0=1.0   h=0.4
!   b) f(x) = x + e^x      x0=0.0   h=0.4
!   c) f(x) = 2^x * sin(x) x0=1.05  h=0.4
!   d) f(x) = x^3 * cos(x) x0=2.3   h=0.4
! ==============================================================================

module funciones_richardson
    implicit none
    integer, parameter :: dp = selected_real_kind(15, 307)
contains

    ! --- Funciones del ejercicio ---
    function f_a(x) result(res)
        real(dp), intent(in) :: x
        real(dp) :: res
        res = log(x)
    end function f_a

    function f_b(x) result(res)
        real(dp), intent(in) :: x
        real(dp) :: res
        res = x + exp(x)
    end function f_b

    function f_c(x) result(res)
        real(dp), intent(in) :: x
        real(dp) :: res
        ! 2^x = exp(x * ln(2))
        res = (2.0_dp**x) * sin(x)
    end function f_c

    function f_d(x) result(res)
        real(dp), intent(in) :: x
        real(dp) :: res
        res = (x**3) * cos(x)
    end function f_d

end module funciones_richardson

program ejercicio1_cap42
    use funciones_richardson
    implicit none
    
    real(dp) :: h_base
    
    print *, "============================================================"
    print *, " Solucion Ejercicio 1 - Seccion 4.2 (Extrapolacion)"
    print *, "============================================================"
    print *, ""

    h_base = 0.4_dp

    ! Procesar cada caso
    call procesar_caso("A: ln(x)",          1.0_dp,  h_base, f_a)
    call procesar_caso("B: x + e^x",        0.0_dp,  h_base, f_b)
    call procesar_caso("C: 2^x * sin(x)",   1.05_dp, h_base, f_c)
    call procesar_caso("D: x^3 * cos(x)",   2.3_dp,  h_base, f_d)

contains

    subroutine procesar_caso(nombre, x0, h, func)
        character(len=*), intent(in) :: nombre
        real(dp), intent(in) :: x0, h
        
        ! Interfaz para recibir funcion como argumento
        interface
            function func(v) result(r)
                import dp
                real(dp), intent(in) :: v
                real(dp) :: r
            end function func
        end interface

        ! Matriz de Richardson D(fila, col)
        ! Fila i corresponde a paso h / 2^(i-1)
        ! Columna j corresponde a orden de extrapolación j
        real(dp) :: D(3, 3)
        real(dp) :: h_i
        integer :: i, j

        print *, "--- Caso ", nombre, " (x0 =", x0, ", h =", h, ") ---"

        ! 1. Calcular la primera columna (N1) usando Diferencia Central
        !    D(i, 1) = N1(h / 2^(i-1))
        do i = 1, 3
            h_i = h / (2.0_dp**(i-1))
            D(i, 1) = (func(x0 + h_i) - func(x0 - h_i)) / (2.0_dp * h_i)
        end do

        ! 2. Calcular columnas siguientes (Extrapolación)
        !    Formula: D(i,j) = D(i,j-1) + (D(i,j-1) - D(i-1,j-1)) / (4^(j-1) - 1)
        do j = 2, 3
            do i = j, 3 ! Solo calculamos la diagonal y debajo
                D(i, j) = D(i, j-1) + (D(i, j-1) - D(i-1, j-1)) / (4.0_dp**(j-1) - 1.0_dp)
            end do
        end do

        ! 3. Imprimir Tabla
        print *, "  N1(h)        |  N2(h)        |  N3(h)"
        print *, "--------------------------------------------------"
        
        ! Fila 1 (h)
        write(*, '(F12.8)') D(1, 1)
        
        ! Fila 2 (h/2)
        write(*, '(F12.8, " | ", F12.8)') D(2, 1), D(2, 2)
        
        ! Fila 3 (h/4) -> Aquí está el resultado N3(h) en D(3,3)
        write(*, '(F12.8, " | ", F12.8, " | ", F12.8)') D(3, 1), D(3, 2), D(3, 3)
        
        print *, ""
        print *, "  >> Aproximacion Final N3(h): ", D(3, 3)
        print *, ""

    end subroutine procesar_caso

end program ejercicio1_cap42
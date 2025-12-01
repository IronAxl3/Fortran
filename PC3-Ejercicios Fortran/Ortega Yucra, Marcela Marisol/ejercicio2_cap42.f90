! ==============================================================================
! EJERCICIO 2 - SECCIÓN 4.2
! Enunciado: Añada otra línea a la tabla de extrapolación para obtener N4(h).
!
! Esto implica calcular hasta la fila 4 (h/8) para obtener una precisión O(h^8).
! ==============================================================================

module funciones_richardson_2
    implicit none
    integer, parameter :: dp = selected_real_kind(15, 307)
contains

    ! --- Funciones del Ejercicio 1 (reutilizadas) ---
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
        res = (2.0_dp**x) * sin(x)
    end function f_c

    function f_d(x) result(res)
        real(dp), intent(in) :: x
        real(dp) :: res
        res = (x**3) * cos(x)
    end function f_d

end module funciones_richardson_2

program ejercicio2_cap42
    use funciones_richardson_2
    implicit none
    
    real(dp) :: h_base
    
    print *, "============================================================"
    print *, " Solucion Ejercicio 2 - Seccion 4.2 (Extrapolacion N4)"
    print *, "============================================================"
    print *, ""

    h_base = 0.4_dp

    ! Procesar cada caso con matriz 4x4
    call procesar_caso_n4("A: ln(x)",          1.0_dp,  h_base, f_a)
    call procesar_caso_n4("B: x + e^x",        0.0_dp,  h_base, f_b)
    call procesar_caso_n4("C: 2^x * sin(x)",   1.05_dp, h_base, f_c)
    call procesar_caso_n4("D: x^3 * cos(x)",   2.3_dp,  h_base, f_d)

contains

    subroutine procesar_caso_n4(nombre, x0, h, func)
        character(len=*), intent(in) :: nombre
        real(dp), intent(in) :: x0, h
        
        interface
            function func(v) result(r)
                import dp
                real(dp), intent(in) :: v
                real(dp) :: r
            end function func
        end interface

        ! Matriz de Richardson D(4, 4) para llegar a N4
        real(dp) :: D(4, 4)
        real(dp) :: h_i
        integer :: i, j

        print *, "--- Caso ", nombre, " ---"

        ! 1. Primera Columna: Diferencias Centrales (O(h^2))
        !    Iteramos hasta 4 (h, h/2, h/4, h/8)
        do i = 1, 4
            h_i = h / (2.0_dp**(i-1))
            D(i, 1) = (func(x0 + h_i) - func(x0 - h_i)) / (2.0_dp * h_i)
        end do

        ! 2. Extrapolación de Richardson (Columnas 2 a 4)
        !    Formula: D(i,j) = D(i,j-1) + [D(i,j-1) - D(i-1,j-1)] / (4^(j-1) - 1)
        do j = 2, 4
            do i = j, 4 
                D(i, j) = D(i, j-1) + (D(i, j-1) - D(i-1, j-1)) / (4.0_dp**(j-1) - 1.0_dp)
            end do
        end do

        ! 3. Imprimir Tabla Formateada
        print *, "  N1(h)      |  N2(h)      |  N3(h)      |  N4(h)"
        print *, "--------------------------------------------------------------"
        
        do i = 1, 4
            write(*, '(F11.7)', advance='no') D(i, 1)
            do j = 2, i
                write(*, '(" | ", F11.7)', advance='no') D(i, j)
            end do
            print *, "" ! Nueva línea
        end do
        
        print *, ""
        print *, "  >> Resultado N4(h): ", D(4, 4)
        print *, "--------------------------------------------------------------"
        print *, ""

    end subroutine procesar_caso_n4

end program ejercicio2_cap42
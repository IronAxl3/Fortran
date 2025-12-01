program interpolacion_newton
    implicit none
    
    real(8) :: x(4), y(4), dd(4,4), x0, p1, p2, p3
    integer :: i, j, n
    real(8) :: prod
    
    n = 4
    
    ! Datos dados
    x = [8.1d0, 8.3d0, 8.6d0, 8.7d0]
    y = [16.94410d0, 17.56492d0, 18.50515d0, 18.82091d0]
    x0 = 8.4d0
    
    print *, 'INTERPOLACIÓN POR DIFERENCIAS DIVIDIDAS DE NEWTON'
    print *, '================================================='
    print *, ''
    print *, 'Datos:'
    print *, 'x    | f(x)'
    print *, '------------'
    do i = 1, n
        print '(F4.1, A, F10.5)', x(i), ' | ', y(i)
    end do
    print *, ''
    print *, 'Punto a interpolar: x =', x0
    print *, ''
    
    ! Construir tabla de diferencias divididas
    call construir_diferencias_divididas(x, y, n, dd)
    
    ! Mostrar tabla de diferencias divididas
    print *, 'TABLA DE DIFERENCIAS DIVIDIDAS:'
    print *, 'i | x(i)   | f[i]     | f[i,i+1] | f[i,i+1,i+2] | f[i,i+1,i+2,i+3]'
    print *, '-------------------------------------------------------------------'
    do i = 1, n
        if (i == 1) then
            print '(I1, A, F6.1, A, F9.5, A, F10.6, A, F14.8, A, F18.10)', &
                  i, ' | ', x(i), ' | ', dd(i,1), ' | ', dd(i,2), ' | ', dd(i,3), ' | ', dd(i,4)
        else if (i == 2) then
            print '(I1, A, F6.1, A, F9.5, A, F10.6, A, F14.8, A, A18)', &
                  i, ' | ', x(i), ' | ', dd(i,1), ' | ', dd(i,2), ' | ', dd(i,3), ' | ', '---'
        else if (i == 3) then
            print '(I1, A, F6.1, A, F9.5, A, F10.6, A, A14, A, A18)', &
                  i, ' | ', x(i), ' | ', dd(i,1), ' | ', dd(i,2), ' | ', '---', ' | ', '---'
        else
            print '(I1, A, F6.1, A, F9.5, A, A10, A, A14, A, A18)', &
                  i, ' | ', x(i), ' | ', dd(i,1), ' | ', '---', ' | ', '---', ' | ', '---'
        end if
    end do
    print *, ''
    
    ! Polinomio de grado 1 (usando x(2) y x(3): 8.3 y 8.6)
    p1 = dd(2,1) + dd(2,2) * (x0 - x(2))
    print *, '1. POLINOMIO INTERPOLANTE DE GRADO 1:'
    print *, '   Puntos usados: (8.3, 17.56492) y (8.6, 18.50515)'
    print *, '   Fórmula: P1(x) = f[x2] + f[x2,x3]*(x - x2)'
    print *, '   P1(8.4) =', dd(2,1), '+', dd(2,2), '*(8.4 - 8.3)'
    print *, '           =', p1
    print *, ''
    
    ! Polinomio de grado 2 (usando x(1), x(2), x(3): 8.1, 8.3, 8.6)
    p2 = dd(1,1) + dd(1,2) * (x0 - x(1)) + dd(1,3) * (x0 - x(1)) * (x0 - x(2))
    print *, '2. POLINOMIO INTERPOLANTE DE GRADO 2:'
    print *, '   Puntos usados: (8.1, 16.94410), (8.3, 17.56492), (8.6, 18.50515)'
    print *, '   Fórmula: P2(x) = f[x1] + f[x1,x2]*(x - x1) + f[x1,x2,x3]*(x - x1)*(x - x2)'
    print *, '   P2(8.4) =', dd(1,1), '+', dd(1,2), '*(8.4 - 8.1) +', dd(1,3), '*(8.4 - 8.1)*(8.4 - 8.3)'
    print *, '           =', p2
    print *, ''
    
    ! Polinomio de grado 3 (usando todos los puntos)
    p3 = dd(1,1) + dd(1,2) * (x0 - x(1)) + dd(1,3) * (x0 - x(1)) * (x0 - x(2)) &
         + dd(1,4) * (x0 - x(1)) * (x0 - x(2)) * (x0 - x(3))
    print *, '3. POLINOMIO INTERPOLANTE DE GRADO 3:'
    print *, '   Puntos usados: todos'
    print *, '   Fórmula: P3(x) = f[x1] + f[x1,x2]*(x - x1) + f[x1,x2,x3]*(x - x1)*(x - x2) + '
    print *, '                  f[x1,x2,x3,x4]*(x - x1)*(x - x2)*(x - x3)'
    print *, '   P3(8.4) =', dd(1,1), '+', dd(1,2), '*(8.4 - 8.1) +', dd(1,3), '*(8.4 - 8.1)*(8.4 - 8.3) +'
    print *, '           ', dd(1,4), '*(8.4 - 8.1)*(8.4 - 8.3)*(8.4 - 8.6)'
    print *, '           =', p3
    print *, ''
    
    ! Resumen
    print *, 'RESUMEN DE APROXIMACIONES PARA f(8.4):'
    print *, '======================================'
    print *, 'Polinomio grado 1: ', p1
    print *, 'Polinomio grado 2: ', p2
    print *, 'Polinomio grado 3: ', p3
    print *, ''
    print *, 'Diferencia entre grado 2 y 3:', abs(p2 - p3)
    
contains
    
    subroutine construir_diferencias_divididas(x, y, n, dd)
        real(8), intent(in) :: x(:), y(:)
        integer, intent(in) :: n
        real(8), intent(out) :: dd(:,:)
        integer :: i, j
        
        ! Inicializar primera columna con los valores de la función
        do i = 1, n
            dd(i,1) = y(i)
        end do
        
        ! Calcular diferencias divididas
        do j = 2, n
            do i = 1, n - j + 1
                dd(i,j) = (dd(i+1,j-1) - dd(i,j-1)) / (x(i+j-1) - x(i))
            end do
        end do
    end subroutine construir_diferencias_divididas

end program interpolacion_newton
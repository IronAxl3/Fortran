program interpolacion_chebyshev
    implicit none
    
    real(8) :: x(3), y(3), dd(3,3), coef(3)
    real(8) :: pi, x_val, p2, exact, error
    integer :: i, j, n
    character(len=50) :: formato
    
    n = 3
    pi = 4.0d0 * atan(1.0d0)
    
    ! Calcular ceros de Chebyshev de grado 3 (para polinomio de grado 2)
    do i = 1, n
        x(i) = cos((2.0d0 * i - 1.0d0) * pi / (2.0d0 * n))
    end do
    
    ! Evaluar f(x) = e^x en los nodos de Chebyshev
    do i = 1, n
        y(i) = exp(x(i))
    end do
    
    print *, 'INTERPOLACIÓN CON CEROS DE CHEBYSHEV - f(x) = e^x'
    print *, '================================================='
    print *, ''
    print *, 'Nodos de Chebyshev (grado 3) en [-1, 1]:'
    do i = 1, n
        print '(A, I1, A, F10.7)', 'x', i, ' = ', x(i)
    end do
    print *, ''
    
    print *, 'Valores de la función en los nodos:'
    do i = 1, n
        print '(A, F10.7, A, F10.7)', 'f(x', i, ') = e^', x(i), ' = ', y(i)
    end do
    print *, ''
    
    ! Construir tabla de diferencias divididas
    call construir_diferencias_divididas(x, y, n, dd)
    
    ! Mostrar tabla de diferencias divididas
    print *, 'TABLA DE DIFERENCIAS DIVIDIDAS:'
    print *, 'i | x(i)     | f[i]      | f[i,i+1]   | f[i,i+1,i+2]'
    print *, '-----------------------------------------------------'
    do i = 1, n
        if (i == 1) then
            print '(I1, A, F9.6, A, F10.7, A, F12.8, A, F15.10)', &
                  i, ' | ', x(i), ' | ', dd(i,1), ' | ', dd(i,2), ' | ', dd(i,3)
        else if (i == 2) then
            print '(I1, A, F9.6, A, F10.7, A, F12.8, A, A15)', &
                  i, ' | ', x(i), ' | ', dd(i,1), ' | ', dd(i,2), ' | ', '---'
        else
            print '(I1, A, F9.6, A, F10.7, A, A12, A, A15)', &
                  i, ' | ', x(i), ' | ', dd(i,1), ' | ', '---', ' | ', '---'
        end if
    end do
    print *, ''
    
    ! Construir polinomio interpolante P₂(x)
    coef(1) = dd(1,1)
    coef(2) = dd(1,2)
    coef(3) = dd(1,3)
    
    print *, 'POLINOMIO INTERPOLANTE DE GRADO 2:'
    print *, 'P₂(x) = a₀ + a₁(x - x₁) + a₂(x - x₁)(x - x₂)'
    print *, ''
    print *, 'Coeficientes:'
    print *, 'a₀ =', coef(1)
    print *, 'a₁ =', coef(2)
    print *, 'a₂ =', coef(3)
    print *, ''
    print *, 'Forma expandida:'
    print *, 'P₂(x) =', coef(1), '+', coef(2), '*(x - (', x(1), ')) +', &
             coef(3), '*(x - (', x(1), '))*(x - (', x(2), '))'
    print *, ''
    
    ! Evaluar el polinomio en algunos puntos para verificar
    print *, 'EVALUACIÓN DEL POLINOMIO:'
    print *, 'x     | P₂(x)     | e^x       | Error'
    print *, '--------------------------------------'
    
    formato = '(F5.2, A, F10.7, A, F10.7, A, E10.3)'
    
    do i = -10, 10
        x_val = i * 0.1d0
        if (x_val >= -1.0d0 .and. x_val <= 1.0d0) then
            p2 = coef(1) + coef(2) * (x_val - x(1)) + &
                 coef(3) * (x_val - x(1)) * (x_val - x(2))
            exact = exp(x_val)
            error = abs(p2 - exact)
            print formato, x_val, ' | ', p2, ' | ', exact, ' | ', error
        end if
    end do
    
    print *, ''
    print *, 'PUNTOS DE INTERPOLACIÓN EXACTOS:'
    do i = 1, n
        p2 = coef(1) + coef(2) * (x(i) - x(1)) + &
             coef(3) * (x(i) - x(1)) * (x(i) - x(2))
        exact = exp(x(i))
        print '(A, F9.6, A, F10.7, A, F10.7, A, E10.3)', &
              'x =', x(i), ' | P₂(x) =', p2, ' | e^x =', exact, ' | Error =', abs(p2 - exact)
    end do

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

end program interpolacion_chebyshev
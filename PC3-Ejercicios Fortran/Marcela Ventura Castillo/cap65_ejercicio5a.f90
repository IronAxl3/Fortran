program factorizacion_lu_detallada
    implicit none
    
    real(8) :: A(3,3), L(3,3), U(3,3)
    integer :: i, j, k, n
    real(8) :: sum
    
    n = 3
    
    ! Matriz A del problema a
    A(1,:) = [2.0d0, -1.0d0, 1.0d0]
    A(2,:) = [3.0d0, 3.0d0, 9.0d0]
    A(3,:) = [3.0d0, 3.0d0, 5.0d0]
    
    print *, 'FACTORIZACIÓN LU DETALLADA - MATRIZ a'
    print *, '====================================='
    print *, ''
    print *, 'Matriz original A:'
    call mostrar_matriz(A, n)
    print *, ''
    
    ! Inicializar L y U
    L = 0.0d0
    U = 0.0d0
    
    print *, 'PASO 1: k = 1'
    print *, '---------'
    k = 1
    L(k,k) = 1.0d0
    print *, 'L(1,1) = 1.0'
    print *, ''
    
    ! Calcular U(1,j)
    print *, 'Calculando U(1,j):'
    do j = 1, n
        sum = 0.0d0
        do i = 1, k-1
            sum = sum + L(k,i) * U(i,j)
        end do
        U(k,j) = A(k,j) - sum
        print *, 'U(1,', j, ') = A(1,', j, ') - sum =', A(k,j), '-', sum, '=', U(k,j)
    end do
    print *, ''
    
    ! Calcular L(i,1)
    print *, 'Calculando L(i,1):'
    do i = 2, n
        sum = 0.0d0
        do j = 1, k-1
            sum = sum + L(i,j) * U(j,k)
        end do
        L(i,k) = (A(i,k) - sum) / U(k,k)
        print *, 'L(', i, ',1) = (A(', i, ',1) - sum) / U(1,1) = (', A(i,k), '-', sum, ') /', U(k,k), '=', L(i,k)
    end do
    print *, ''
    
    print *, 'Después del paso 1:'
    print *, 'L ='
    call mostrar_matriz(L, n)
    print *, 'U ='
    call mostrar_matriz(U, n)
    print *, ''
    
    print *, 'PASO 2: k = 2'
    print *, '---------'
    k = 2
    L(k,k) = 1.0d0
    print *, 'L(2,2) = 1.0'
    print *, ''
    
    ! Calcular U(2,j)
    print *, 'Calculando U(2,j):'
    do j = 2, n
        sum = 0.0d0
        do i = 1, k-1
            sum = sum + L(k,i) * U(i,j)
        end do
        U(k,j) = A(k,j) - sum
        print *, 'U(2,', j, ') = A(2,', j, ') - sum =', A(k,j), '-', sum, '=', U(k,j)
    end do
    print *, ''
    
    ! Calcular L(i,2)
    print *, 'Calculando L(i,2):'
    do i = 3, n
        sum = 0.0d0
        do j = 1, k-1
            sum = sum + L(i,j) * U(j,k)
        end do
        L(i,k) = (A(i,k) - sum) / U(k,k)
        print *, 'L(', i, ',2) = (A(', i, ',2) - sum) / U(2,2) = (', A(i,k), '-', sum, ') /', U(k,k), '=', L(i,k)
    end do
    print *, ''
    
    print *, 'Después del paso 2:'
    print *, 'L ='
    call mostrar_matriz(L, n)
    print *, 'U ='
    call mostrar_matriz(U, n)
    print *, ''
    
    print *, 'PASO 3: k = 3'
    print *, '---------'
    k = 3
    L(k,k) = 1.0d0
    print *, 'L(3,3) = 1.0'
    print *, ''
    
    ! Calcular U(3,j)
    print *, 'Calculando U(3,j):'
    do j = 3, n
        sum = 0.0d0
        do i = 1, k-1
            sum = sum + L(k,i) * U(i,j)
        end do
        U(k,j) = A(k,j) - sum
        print *, 'U(3,', j, ') = A(3,', j, ') - sum =', A(k,j), '-', sum, '=', U(k,j)
    end do
    print *, ''
    
    print *, 'RESULTADO FINAL:'
    print *, '==============='
    print *, 'Matriz L:'
    call mostrar_matriz(L, n)
    print *, 'Matriz U:'
    call mostrar_matriz(U, n)
    print *, ''
    
    ! Verificación
    print *, 'VERIFICACIÓN: L * U = A'
    print *, 'Matriz producto L*U:'
    do i = 1, n
        do j = 1, n
            sum = 0.0d0
            do k = 1, n
                sum = sum + L(i,k) * U(k,j)
            end do
            print '(F10.6, $)', sum
        end do
        print *, ''
    end do
    
contains
    
    subroutine mostrar_matriz(M, n)
        real(8), intent(in) :: M(n,n)
        integer, intent(in) :: n
        integer :: i, j
        do i = 1, n
            do j = 1, n
                print '(F10.6, $)', M(i,j)
            end do
            print *, ''
        end do
    end subroutine mostrar_matriz

end program factorizacion_lu_detallada
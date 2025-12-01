program householder_tridiagonal
    implicit none
    integer, parameter :: dp = kind(1.0d0)
    real(dp) :: A(3,3), v(2), beta, sigma, norm_x, w_left(3), w_right(3)
    integer :: i, j, k

    ! Matriz original
    A = reshape([12.0_dp, 10.0_dp, 4.0_dp, &
                10.0_dp, 8.0_dp, -5.0_dp, &
                4.0_dp, -5.0_dp, 3.0_dp], [3,3])

    print *, 'Matriz original A:'
    do i = 1, 3
        print '(3F12.6)', A(i,:)
    end do
    print *, ''

    k = 1
    ! Calcular norma de la subcolumna
    norm_x = sqrt(A(2,1)**2 + A(3,1)**2)
    sigma = sign(norm_x, A(2,1))
    v = A(2:3,1)
    v(1) = v(1) + sigma
    beta = 2.0_dp / dot_product(v, v)

    print *, 'Paso k = 1'
    print *, '---------'
    print *, 'x = A(2:3,1) = [', A(2,1), ', ', A(3,1), ']'
    print *, 'norm(x) = ', norm_x
    print *, 'sigma = ', sigma
    print *, 'v = [', v(1), ', ', v(2), ']'
    print *, 'beta = ', beta
    print *, ''

    ! Actualización izquierda (usar la traspuesta para que las dimensiones casen)
    w_left = beta * matmul(transpose(A(2:3,1:3)), v)
    print *, 'w_left = beta * transpose(A(2:3,1:3)) * v = [', w_left(1), ', ', w_left(2), ', ', w_left(3), ']'

    do j = 1, 3
        do i = 2, 3
            A(i,j) = A(i,j) - v(i-1) * w_left(j)
        end do
    end do

    print *, 'Después de actualización izquierda:'
    do i = 1, 3
        print '(3F12.6)', A(i,:)
    end do
    print *, ''

    ! Actualización derecha
    w_right = beta * matmul(A(1:3,2:3), v)
    print *, 'w_right = beta * A(1:3,2:3) * v = [', w_right(1), ', ', w_right(2), ', ', w_right(3), ']'

    do j = 2, 3
        do i = 1, 3
            A(i,j) = A(i,j) - w_right(i) * v(j-1)
        end do
    end do

    print *, 'Después de actualización derecha:'
    do i = 1, 3
        print '(3F12.6)', A(i,:)
    end do
    print *, ''

    ! Simetrizar la matriz
    do i = 1, 3
        do j = i+1, 3
            A(j,i) = A(i,j)
        end do
    end do

    print *, 'Matriz después de simetrizar:'
    do i = 1, 3
        print '(3F12.6)', A(i,:)
    end do
    print *, ''

    ! Forzar ceros en las posiciones (1,3) y (3,1)
    A(1,3) = 0.0_dp
    A(3,1) = 0.0_dp

    print *, 'Matriz tridiagonal final:'
    do i = 1, 3
        print '(3F12.6)', A(i,:)
    end do

end program householder_tridiagonal

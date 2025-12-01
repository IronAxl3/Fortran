program sor_sistema_a
    implicit none
    
    real(8) :: A(3,3), b(3), x(3), x_new(3)
    real(8) :: omega, sum
    integer :: i, j, iter, n, max_iter
    
    n = 3
    omega = 1.1d0
    max_iter = 2
    
    ! Matriz A del sistema a
    A(1,:) = [3.0d0, -1.0d0, 1.0d0]
    A(2,:) = [3.0d0, 6.0d0, 2.0d0]
    A(3,:) = [3.0d0, 3.0d0, 7.0d0]
    
    ! Vector b
    b = [1.0d0, 0.0d0, 4.0d0]
    
    ! Vector inicial x⁽⁰⁾ = 0
    x = [0.0d0, 0.0d0, 0.0d0]
    
    print *, 'MÉTODO SOR (ω = 1.1) - SISTEMA a'
    print *, '================================'
    print *, 'Sistema:'
    print *, '3x1 - x2 + x3 = 1'
    print *, '3x1 + 6x2 + 2x3 = 0'
    print *, '3x1 + 3x2 + 7x3 = 4'
    print *, ''
    print *, 'Vector inicial x⁽⁰⁾ = [0, 0, 0]'
    print *, 'Parámetro ω =', omega
    print *, ''
    
    ! Primera iteración
    print *, 'ITERACIÓN 1:'
    print *, '------------'
    x_new = x  ! Copiar valores iniciales
    
    ! Actualizar x1
    sum = 0.0d0
    do j = 1, n
        if (j /= 1) then
            sum = sum + A(1,j) * x_new(j)
        end if
    end do
    x_new(1) = (1.0d0 - omega) * x(1) + (omega / A(1,1)) * (b(1) - sum)
    print *, 'x1 = (1-ω)*x1_old + (ω/A11)*(b1 - A12*x2 - A13*x3)'
    print *, '   = (1-', omega, ')*', x(1), ' + (', omega, '/', A(1,1), ')*(', b(1), ' - (', A(1,2), ')*', x_new(2), &
             ' - (', A(1,3), ')*', x_new(3), ')'
    print *, '   =', x_new(1)
    print *, ''
    
    ! Actualizar x2
    sum = 0.0d0
    do j = 1, n
        if (j /= 2) then
            sum = sum + A(2,j) * x_new(j)
        end if
    end do
    x_new(2) = (1.0d0 - omega) * x(2) + (omega / A(2,2)) * (b(2) - sum)
    print *, 'x2 = (1-ω)*x2_old + (ω/A22)*(b2 - A21*x1 - A23*x3)'
    print *, '   = (1-', omega, ')*', x(2), ' + (', omega, '/', A(2,2), ')*(', b(2), ' - (', A(2,1), ')*', x_new(1), &
             ' - (', A(2,3), ')*', x_new(3), ')'
    print *, '   =', x_new(2)
    print *, ''
    
    ! Actualizar x3
    sum = 0.0d0
    do j = 1, n
        if (j /= 3) then
            sum = sum + A(3,j) * x_new(j)
        end if
    end do
    x_new(3) = (1.0d0 - omega) * x(3) + (omega / A(3,3)) * (b(3) - sum)
    print *, 'x3 = (1-ω)*x3_old + (ω/A33)*(b3 - A31*x1 - A32*x2)'
    print *, '   = (1-', omega, ')*', x(3), ' + (', omega, '/', A(3,3), ')*(', b(3), ' - (', A(3,1), ')*', x_new(1), &
             ' - (', A(3,2), ')*', x_new(2), ')'
    print *, '   =', x_new(3)
    print *, ''
    
    print *, 'Resultado iteración 1:'
    print *, 'x = [', x_new(1), ', ', x_new(2), ', ', x_new(3), ']'
    print *, ''
    
    ! Actualizar x para la siguiente iteración
    x = x_new
    
    ! Segunda iteración
    print *, 'ITERACIÓN 2:'
    print *, '------------'
    
    ! Actualizar x1
    sum = 0.0d0
    do j = 1, n
        if (j /= 1) then
            sum = sum + A(1,j) * x_new(j)
        end if
    end do
    x_new(1) = (1.0d0 - omega) * x(1) + (omega / A(1,1)) * (b(1) - sum)
    print *, 'x1 = (1-ω)*x1_old + (ω/A11)*(b1 - A12*x2 - A13*x3)'
    print *, '   = (1-', omega, ')*', x(1), ' + (', omega, '/', A(1,1), ')*(', b(1), ' - (', A(1,2), ')*', x_new(2), &
             ' - (', A(1,3), ')*', x_new(3), ')'
    print *, '   =', x_new(1)
    print *, ''
    
    ! Actualizar x2
    sum = 0.0d0
    do j = 1, n
        if (j /= 2) then
            sum = sum + A(2,j) * x_new(j)
        end if
    end do
    x_new(2) = (1.0d0 - omega) * x(2) + (omega / A(2,2)) * (b(2) - sum)
    print *, 'x2 = (1-ω)*x2_old + (ω/A22)*(b2 - A21*x1 - A23*x3)'
    print *, '   = (1-', omega, ')*', x(2), ' + (', omega, '/', A(2,2), ')*(', b(2), ' - (', A(2,1), ')*', x_new(1), &
             ' - (', A(2,3), ')*', x_new(3), ')'
    print *, '   =', x_new(2)
    print *, ''
    
    ! Actualizar x3
    sum = 0.0d0
    do j = 1, n
        if (j /= 3) then
            sum = sum + A(3,j) * x_new(j)
        end if
    end do
    x_new(3) = (1.0d0 - omega) * x(3) + (omega / A(3,3)) * (b(3) - sum)
    print *, 'x3 = (1-ω)*x3_old + (ω/A33)*(b3 - A31*x1 - A32*x2)'
    print *, '   = (1-', omega, ')*', x(3), ' + (', omega, '/', A(3,3), ')*(', b(3), ' - (', A(3,1), ')*', x_new(1), &
             ' - (', A(3,2), ')*', x_new(2), ')'
    print *, '   =', x_new(3)
    print *, ''
    
    print *, 'Resultado iteración 2:'
    print *, 'x = [', x_new(1), ', ', x_new(2), ', ', x_new(3), ']'
    print *, ''
    
    ! Resumen final
    print *, 'RESUMEN - PRIMERAS DOS ITERACIONES SOR:'
    print *, 'Iteración 1: [', x(1), ', ', x(2), ', ', x(3), ']'
    print *, 'Iteración 2: [', x_new(1), ', ', x_new(2), ', ', x_new(3), ']'
    
end program sor_sistema_a
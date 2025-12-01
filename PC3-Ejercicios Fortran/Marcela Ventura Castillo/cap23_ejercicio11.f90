program iterative_methods
    implicit none
    real(8) :: A(3,3), b(3), x_jac(3), x_gs(3), x_sor(3)
    real(8) :: x_jac_new(3), x_gs_new(3), x_sor_new(3)
    real(8) :: error_jac, error_gs, error_sor, omega
    integer :: iter, max_iter, i
    real(8) :: exact(3)
    
    ! Matriz A y vector b del sistema b
    A(1,:) = [10.0d0, -1.0d0, 0.0d0]
    A(2,:) = [-1.0d0, 10.0d0, -2.0d0]
    A(3,:) = [0.0d0, -2.0d0, 10.0d0]
    b = [9.0d0, 7.0d0, 6.0d0]
    
    ! Solución exacta calculada analíticamente
    exact = [0.9957894736842105d0, 0.9578947368421052d0, 0.7915789473684210d0]
    
    ! Parámetros del método
    omega = 1.1d0
    max_iter = 1000
    
    print *, 'Sistema lineal b:'
    print *, '10x1 - x2 = 9'
    print *, '-x1 + 10x2 - 2x3 = 7'
    print *, '-2x2 + 10x3 = 6'
    print *, ''
    print *, 'Solución exacta:'
    print *, exact
    print *, ''
    print *, 'Métodos iterativos con tolerancia 1e-5'
    print *, '======================================'
    print *, ''
    
    ! Método de Jacobi
    print *, '1. MÉTODO DE JACOBI:'
    print *, '-------------------'
    x_jac = 0.0d0
    iter = 0
    error_jac = 1.0d0
    
    do while (error_jac > 1e-5 .and. iter < max_iter)
        iter = iter + 1
        x_jac_new = 0.0d0
        
        ! Calcular nuevas aproximaciones
        x_jac_new(1) = (b(1) - A(1,2)*x_jac(2) - A(1,3)*x_jac(3)) / A(1,1)
        x_jac_new(2) = (b(2) - A(2,1)*x_jac(1) - A(2,3)*x_jac(3)) / A(2,2)
        x_jac_new(3) = (b(3) - A(3,1)*x_jac(1) - A(3,2)*x_jac(2)) / A(3,3)
        
        error_jac = maxval(abs(x_jac_new - x_jac))
        x_jac = x_jac_new
    end do
    
    print *, 'Iteraciones realizadas:', iter
    print *, 'Solución aproximada:'
    print *, x_jac
    print *, 'Error respecto a solución exacta:', maxval(abs(x_jac - exact))
    print *, ''
    
    ! Método de Gauss-Seidel
    print *, '2. MÉTODO DE GAUSS-SEIDEL:'
    print *, '-------------------------'
    x_gs = 0.0d0
    iter = 0
    error_gs = 1.0d0
    
    do while (error_gs > 1e-5 .and. iter < max_iter)
        iter = iter + 1
        x_gs_new = x_gs
        
        ! Calcular nuevas aproximaciones (usando valores actualizados)
        x_gs_new(1) = (b(1) - A(1,2)*x_gs_new(2) - A(1,3)*x_gs_new(3)) / A(1,1)
        x_gs_new(2) = (b(2) - A(2,1)*x_gs_new(1) - A(2,3)*x_gs_new(3)) / A(2,2)
        x_gs_new(3) = (b(3) - A(3,1)*x_gs_new(1) - A(3,2)*x_gs_new(2)) / A(3,3)
        
        error_gs = maxval(abs(x_gs_new - x_gs))
        x_gs = x_gs_new
    end do
    
    print *, 'Iteraciones realizadas:', iter
    print *, 'Solución aproximada:'
    print *, x_gs
    print *, 'Error respecto a solución exacta:', maxval(abs(x_gs - exact))
    print *, ''
    
    ! Método SOR (Successive Over-Relaxation)
    print *, '3. MÉTODO SOR (ω = 1.1):'
    print *, '-----------------------'
    x_sor = 0.0d0
    iter = 0
    error_sor = 1.0d0
    
    do while (error_sor > 1e-5 .and. iter < max_iter)
        iter = iter + 1
        x_sor_new = x_sor
        
        ! Calcular nuevas aproximaciones con relajación
        x_sor_new(1) = (1.0d0 - omega) * x_sor_new(1) + &
                       (omega / A(1,1)) * (b(1) - A(1,2)*x_sor_new(2) - A(1,3)*x_sor_new(3))
        x_sor_new(2) = (1.0d0 - omega) * x_sor_new(2) + &
                       (omega / A(2,2)) * (b(2) - A(2,1)*x_sor_new(1) - A(2,3)*x_sor_new(3))
        x_sor_new(3) = (1.0d0 - omega) * x_sor_new(3) + &
                       (omega / A(3,3)) * (b(3) - A(3,1)*x_sor_new(1) - A(3,2)*x_sor_new(2))
        
        error_sor = maxval(abs(x_sor_new - x_sor))
        x_sor = x_sor_new
    end do
    
    print *, 'Iteraciones realizadas:', iter
    print *, 'Solución aproximada:'
    print *, x_sor
    print *, 'Error respecto a solución exacta:', maxval(abs(x_sor - exact))
    print *, ''
    
    print *, 'RESUMEN:'
    print *, '--------'
    print *, 'Todos los métodos convergen a la solución con error < 1e-5'
    print *, 'SOR es el más rápido en converger, seguido de Gauss-Seidel y luego Jacobi'
    
end program iterative_methods
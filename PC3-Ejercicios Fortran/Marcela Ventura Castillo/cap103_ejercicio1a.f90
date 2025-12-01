program broyden_method
    implicit none
    integer, parameter :: n = 2
    real(8) :: x(n), x_new(n), F(n), F_new(n), B(n,n), s(n), y(n)
    real(8) :: tol, error, denom
    integer :: k, max_iter, i, j
    
    ! Inicialización de variables
    x = [0.0d0, 0.0d0]  ! Suposición inicial
    tol = 1.0d-6
    max_iter = 100
    
    ! Aproximación inicial del Jacobiano (usando el Jacobiano real en x)
    call jacobian(x, B)
    
    print *, 'Método de Broyden para el sistema no lineal (Parte a)'
    print *, 'Sistema asumido:'
    print *, 'F1(x) = 4x1^2 - 20x1 + x2^2 + 8 = 0'
    print *, 'F2(x) = x1*x2^2 + x1 - 5x2 + 8 = 0'
    print *, ''
    print *, 'Aproximación inicial: x = ', x
    print *, 'Jacobiano inicial B:'
    do i = 1, n
        print *, B(i,:)
    end do
    print *, ''
    
    ! Evaluar F en x inicial
    call func(x, F)
    
    print *, 'Iteración 0:'
    print *, 'x = ', x
    print *, 'F(x) = ', F
    error = sqrt(dot_product(F, F))
    print *, 'Error = ', error
    print *, ''
    
    ! Iteraciones de Broyden
    do k = 1, max_iter
        ! Resolver B s = -F para s
        s = -F
        call solve_linear(B, s, n)  ! s ahora contiene la solución
        
        ! Actualizar x
        x_new = x + s
        
        ! Evaluar F en nuevo x
        call func(x_new, F_new)
        
        ! Verificar convergencia
        error = sqrt(dot_product(F_new, F_new))
        print *, 'Iteración ', k
        print *, 'x = ', x_new
        print *, 'F(x) = ', F_new
        print *, 'Error = ', error
        print *, ''
        
        if (error < tol) then
            print *, 'Convergido después de ', k, ' iteraciones.'
            print *, 'Solución final: x = ', x_new
            exit
        end if
        
        ! Actualizar la aproximación del Jacobiano
        y = F_new - F
        denom = dot_product(s, s)
        if (abs(denom) > 1.0d-12) then
            do i = 1, n
                do j = 1, n
                    B(i,j) = B(i,j) + (y(i) - dot_product(B(i,:), s)) * s(j) / denom
                end do
            end do
        end if
        
        ! Actualizar para la siguiente iteración
        x = x_new
        F = F_new
    end do
    
    if (k > max_iter) then
        print *, 'No convergió dentro de ', max_iter, ' iteraciones.'
    end if

contains

    subroutine func(x, F)
        real(8), intent(in) :: x(n)
        real(8), intent(out) :: F(n)
        F(1) = 4.0d0 * x(1)**2 - 20.0d0 * x(1) + x(2)**2 + 8.0d0
        F(2) = x(1) * x(2)**2 + x(1) - 5.0d0 * x(2) + 8.0d0
    end subroutine func

    subroutine jacobian(x, J)
        real(8), intent(in) :: x(n)
        real(8), intent(out) :: J(n,n)
        J(1,1) = 8.0d0 * x(1) - 20.0d0
        J(1,2) = 2.0d0 * x(2)
        J(2,1) = x(2)**2 + 1.0d0
        J(2,2) = 2.0d0 * x(1) * x(2) - 5.0d0
    end subroutine jacobian

    subroutine solve_linear(A, b, n)
        integer, intent(in) :: n
        real(8), intent(inout) :: A(n,n)
        real(8), intent(inout) :: b(n)
        integer :: i, j, k, pivot_row
        real(8) :: factor, temp(n), max_val
        
        ! Eliminación gaussiana con pivoteo parcial
        do k = 1, n-1
            ! Pivoteo parcial
            pivot_row = k
            max_val = abs(A(k,k))
            do i = k+1, n
                if (abs(A(i,k)) > max_val) then
                    max_val = abs(A(i,k))
                    pivot_row = i
                end if
            end do
            
            if (pivot_row /= k) then
                temp = A(k,:)
                A(k,:) = A(pivot_row,:)
                A(pivot_row,:) = temp
                temp(1) = b(k)
                b(k) = b(pivot_row)
                b(pivot_row) = temp(1)
            end if
            
            ! Eliminación
            do i = k+1, n
                factor = A(i,k) / A(k,k)
                do j = k+1, n
                    A(i,j) = A(i,j) - factor * A(k,j)
                end do
                b(i) = b(i) - factor * b(k)
            end do
        end do
        
        ! Sustitución hacia atrás
        do i = n, 1, -1
            do j = i+1, n
                b(i) = b(i) - A(i,j) * b(j)
            end do
            b(i) = b(i) / A(i,i)
        end do
    end subroutine solve_linear

end program broyden_method
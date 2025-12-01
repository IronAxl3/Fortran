program adams_bashforth_detailed
    implicit none
    
    integer, parameter :: n = 5
    real(8) :: t(0:n), y_exact(0:n), y_ab2(0:n), y_ab3(0:n), y_ab4(0:n)
    real(8) :: f(0:n), h
    integer :: i
    
    h = 0.2d0
    
    ! Inicializar vector tiempo
    do i = 0, n
        t(i) = i * h
    end do
    
    ! Calcular solución exacta
    print *, 'VALORES INICIALES EXACTOS:'
    print *, 't    | y_exacto'
    print *, '----------------'
    do i = 0, n
        y_exact(i) = exact_solution(t(i))
        print '(F4.1, A, F12.8)', t(i), ' | ', y_exact(i)
    end do
    print *, ''
    
    ! Usar valores exactos como iniciales
    y_ab2 = y_exact
    y_ab3 = y_exact
    y_ab4 = y_exact
    
    ! Calcular f(t,y) para todos los puntos
    do i = 0, n
        f(i) = t(i) * exp(3.0d0 * t(i)) - 2.0d0 * y_exact(i)
    end do
    
    print *, 'MÉTODO ADAMS-BASHFORTH DE 2 PASOS:'
    print *, 'y_{n+1} = y_n + (h/2)*(3*f_n - f_{n-1})'
    print *, '----------------------------------------'
    do i = 1, n-1
        y_ab2(i+1) = y_ab2(i) + (h/2.0d0) * (3.0d0 * f(i) - f(i-1))
        print '(A, I1, A, F10.7)', 'y_ab2(', i+1, ') = ', y_ab2(i+1)
    end do
    print *, ''
    
    print *, 'MÉTODO ADAMS-BASHFORTH DE 3 PASOS:'
    print *, 'y_{n+1} = y_n + (h/12)*(23*f_n - 16*f_{n-1} + 5*f_{n-2})'
    print *, '----------------------------------------------------------'
    do i = 2, n-1
        y_ab3(i+1) = y_ab3(i) + (h/12.0d0) * (23.0d0 * f(i) - 16.0d0 * f(i-1) + 5.0d0 * f(i-2))
        print '(A, I1, A, F10.7)', 'y_ab3(', i+1, ') = ', y_ab3(i+1)
    end do
    print *, ''
    
    print *, 'MÉTODO ADAMS-BASHFORTH DE 4 PASOS:'
    print *, 'y_{n+1} = y_n + (h/24)*(55*f_n - 59*f_{n-1} + 37*f_{n-2} - 9*f_{n-3})'
    print *, '----------------------------------------------------------------------'
    do i = 3, n-1
        y_ab4(i+1) = y_ab4(i) + (h/24.0d0) * (55.0d0 * f(i) - 59.0d0 * f(i-1) + 37.0d0 * f(i-2) - 9.0d0 * f(i-3))
        print '(A, I1, A, F10.7)', 'y_ab4(', i+1, ') = ', y_ab4(i+1)
    end do
    print *, ''
    
    ! Tabla comparativa final
    print *, 'TABLA COMPARATIVA FINAL:'
    print *, 't    | Exacto      | AB-2        | AB-3        | AB-4'
    print *, '--------------------------------------------------------'
    do i = 0, n
        print '(F4.1, A, F10.6, A, F10.6, A, F10.6, A, F10.6)', &
              t(i), ' | ', y_exact(i), ' | ', y_ab2(i), ' | ', y_ab3(i), ' | ', y_ab4(i)
    end do
    
    print *, ''
    print *, 'ERRORES ABSOLUTOS:'
    print *, 't    | Error AB-2  | Error AB-3  | Error AB-4'
    print *, '---------------------------------------------'
    do i = 0, n
        if (i >= 2) then
            print '(F4.1, A, E12.4, A, E12.4, A, E12.4)', &
                  t(i), ' | ', abs(y_exact(i)-y_ab2(i)), ' | ', &
                  abs(y_exact(i)-y_ab3(i)), ' | ', abs(y_exact(i)-y_ab4(i))
        else if (i == 1) then
            print '(F4.1, A, E12.4, A, A12, A, A12)', &
                  t(i), ' | ', abs(y_exact(i)-y_ab2(i)), ' | ', '---', ' | ', '---'
        else
            print '(F4.1, A, A12, A, A12, A, A12)', &
                  t(i), ' | ', '---', ' | ', '---', ' | ', '---'
        end if
    end do
    
contains
    
    function exact_solution(t_val) result(y)
        real(8), intent(in) :: t_val
        real(8) :: y
        y = (1.0d0/5.0d0) * t_val * exp(3.0d0 * t_val) - &
            (1.0d0/25.0d0) * exp(3.0d0 * t_val) + &
            (1.0d0/25.0d0) * exp(-2.0d0 * t_val)
    end function exact_solution

end program adams_bashforth_detailed
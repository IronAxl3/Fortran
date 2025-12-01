! ==============================================================================
! EJERCICIO 3 - SECCIÓN 4.1
!
! Enunciado: Los datos del Ejercicio 1 se tomaron de las siguientes funciones.
! Calcule los errores reales y encuentre cotas de error usando las fórmulas.
!
! Fórmulas:
!   Aprox (Adelante): (f(x+h) - f(x)) / h
!   Aprox (Atrás):    (f(x) - f(x-h)) / h
!   Cota de Error:    (h/2) * max|f''(c)| en el intervalo correspondiente.
! ==============================================================================

program ejercicio3_cap41
    implicit none
    integer, parameter :: dp = selected_real_kind(15, 307)
    
    real(dp) :: h, x, num_deriv, exact_deriv, error_real, max_d2f, error_bound
    real(dp) :: f_val_x, f_val_xh_fwd, f_val_xh_bwd

    print *, "============================================================"
    print *, " Solucion Ejercicio 3 - Seccion 4.1 (Errores y Cotas)"
    print *, "============================================================"
    print *, ""

    ! =========================================================================
    ! PARTE A: f(x) = sin(x)
    ! h = 0.1
    ! =========================================================================
    h = 0.1_dp
    print *, "--- PARTE A: f(x) = sin(x), h = 0.1 ---"
    print *, "  x   | Metodo   | Aprox f' | Exacta f'| Err Real | Cota Err"
    print *, "------------------------------------------------------------"

    ! --- x = 0.5 (Solo Adelante: usa 0.5 y 0.6) ---
    x = 0.5_dp
    f_val_x = sin(x)
    f_val_xh_fwd = sin(x + h)
    
    ! Calculo
    num_deriv = (f_val_xh_fwd - f_val_x) / h
    exact_deriv = cos(x)
    error_real = abs(num_deriv - exact_deriv)
    
    ! Cota: max|f''(c)| = max|-sin(c)| en [0.5, 0.6]. 
    ! Como sin(x) crece en este intervalo, el maximo esta en 0.6
    max_d2f = abs(sin(x + h)) 
    error_bound = (h / 2.0_dp) * max_d2f
    
    write(*, '(F5.2, " | Adelante | ", F8.5, " | ", F8.5, " | ", F8.5, " | ", F8.5)') &
        x, num_deriv, exact_deriv, error_real, error_bound

    ! --- x = 0.6 (Atrás con 0.5 y Adelante con 0.7) ---
    x = 0.6_dp
    f_val_x = sin(x)
    f_val_xh_bwd = sin(x - h)
    f_val_xh_fwd = sin(x + h)
    exact_deriv = cos(x)

    ! Atrás
    num_deriv = (f_val_x - f_val_xh_bwd) / h
    error_real = abs(num_deriv - exact_deriv)
    ! Cota en [0.5, 0.6], max en 0.6
    max_d2f = abs(sin(x))
    error_bound = (h / 2.0_dp) * max_d2f
    write(*, '(F5.2, " | Atras    | ", F8.5, " | ", F8.5, " | ", F8.5, " | ", F8.5)') &
        x, num_deriv, exact_deriv, error_real, error_bound

    ! Adelante
    num_deriv = (f_val_xh_fwd - f_val_x) / h
    error_real = abs(num_deriv - exact_deriv)
    ! Cota en [0.6, 0.7], max en 0.7
    max_d2f = abs(sin(x + h))
    error_bound = (h / 2.0_dp) * max_d2f
    write(*, '(5x,   " | Adelante | ", F8.5, " | ", F8.5, " | ", F8.5, " | ", F8.5)') &
        num_deriv, exact_deriv, error_real, error_bound

    ! --- x = 0.7 (Solo Atrás: usa 0.6 y 0.7) ---
    x = 0.7_dp
    f_val_x = sin(x)
    f_val_xh_bwd = sin(x - h)
    
    num_deriv = (f_val_x - f_val_xh_bwd) / h
    exact_deriv = cos(x)
    error_real = abs(num_deriv - exact_deriv)
    
    ! Cota en [0.6, 0.7], max en 0.7
    max_d2f = abs(sin(x))
    error_bound = (h / 2.0_dp) * max_d2f
    
    write(*, '(F5.2, " | Atras    | ", F8.5, " | ", F8.5, " | ", F8.5, " | ", F8.5)') &
        x, num_deriv, exact_deriv, error_real, error_bound

    print *, ""
    print *, ""

    ! =========================================================================
    ! PARTE B: f(x) = e^x - 2x^2 + 3x - 1
    ! f'(x) = e^x - 4x + 3
    ! f''(x) = e^x - 4
    ! h = 0.2
    ! =========================================================================
    h = 0.2_dp
    print *, "--- PARTE B: f(x) = e^x - 2x^2 + 3x - 1, h = 0.2 ---"
    print *, "  x   | Metodo   | Aprox f' | Exacta f'| Err Real | Cota Err"
    print *, "------------------------------------------------------------"

    ! --- x = 0.0 (Adelante: usa 0.0 y 0.2) ---
    x = 0.0_dp
    f_val_x = func_b(x)
    f_val_xh_fwd = func_b(x + h)
    
    num_deriv = (f_val_xh_fwd - f_val_x) / h
    exact_deriv = deriv_b(x)
    error_real = abs(num_deriv - exact_deriv)
    
    ! Cota: max|e^c - 4| en [0.0, 0.2]. 
    ! e^x es creciente. e^0 = 1 -> |1-4|=3. e^0.2 ~= 1.22 -> |1.22-4|=2.78.
    ! El maximo absoluto de |f''| ocurre en x=0.0
    max_d2f = abs(exp(0.0_dp) - 4.0_dp)
    error_bound = (h / 2.0_dp) * max_d2f
    
    write(*, '(F5.2, " | Adelante | ", F8.5, " | ", F8.5, " | ", F8.5, " | ", F8.5)') &
        x, num_deriv, exact_deriv, error_real, error_bound

    ! --- x = 0.2 (Atrás y Adelante) ---
    x = 0.2_dp
    f_val_x = func_b(x)
    f_val_xh_bwd = func_b(x - h)
    f_val_xh_fwd = func_b(x + h)
    exact_deriv = deriv_b(x)

    ! Atrás (usa 0.0 y 0.2)
    num_deriv = (f_val_x - f_val_xh_bwd) / h
    error_real = abs(num_deriv - exact_deriv)
    ! Cota en [0.0, 0.2], max |f''| en 0.0
    max_d2f = abs(exp(0.0_dp) - 4.0_dp)
    error_bound = (h / 2.0_dp) * max_d2f
    write(*, '(F5.2, " | Atras    | ", F8.5, " | ", F8.5, " | ", F8.5, " | ", F8.5)') &
        x, num_deriv, exact_deriv, error_real, error_bound

    ! Adelante (usa 0.2 y 0.4)
    num_deriv = (f_val_xh_fwd - f_val_x) / h
    error_real = abs(num_deriv - exact_deriv)
    ! Cota en [0.2, 0.4]. f'' = e^x - 4. 
    ! En 0.2: |e^0.2 - 4| ~ 2.77. En 0.4: |e^0.4 - 4| ~ 2.50. Max en 0.2.
    max_d2f = abs(exp(x) - 4.0_dp)
    error_bound = (h / 2.0_dp) * max_d2f
    write(*, '(5x,   " | Adelante | ", F8.5, " | ", F8.5, " | ", F8.5, " | ", F8.5)') &
        num_deriv, exact_deriv, error_real, error_bound

    ! --- x = 0.4 (Solo Atrás: usa 0.2 y 0.4) ---
    x = 0.4_dp
    f_val_x = func_b(x)
    f_val_xh_bwd = func_b(x - h)
    
    num_deriv = (f_val_x - f_val_xh_bwd) / h
    exact_deriv = deriv_b(x)
    error_real = abs(num_deriv - exact_deriv)
    
    ! Cota en [0.2, 0.4], max en 0.2
    max_d2f = abs(exp(0.2_dp) - 4.0_dp)
    error_bound = (h / 2.0_dp) * max_d2f
    
    write(*, '(F5.2, " | Atras    | ", F8.5, " | ", F8.5, " | ", F8.5, " | ", F8.5)') &
        x, num_deriv, exact_deriv, error_real, error_bound

    print *, "============================================================"

contains

    ! Función para Parte B: f(x) = e^x - 2x^2 + 3x - 1
    function func_b(val) result(res)
        real(dp), intent(in) :: val
        real(dp) :: res
        res = exp(val) - 2.0_dp * val**2 + 3.0_dp * val - 1.0_dp
    end function func_b

    ! Derivada exacta para Parte B: f'(x) = e^x - 4x + 3
    function deriv_b(val) result(res)
        real(dp), intent(in) :: val
        real(dp) :: res
        res = exp(val) - 4.0_dp * val + 3.0_dp
    end function deriv_b

end program ejercicio3_cap41
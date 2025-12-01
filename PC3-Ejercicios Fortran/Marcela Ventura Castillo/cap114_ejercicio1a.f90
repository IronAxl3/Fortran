program diferencias_finitas_simple
    implicit none
    
    real(8) :: h, x0, x1, x2, y0, y1, y2, y1_exact
    real(8) :: F, dF_dy1, y1_new, tol, error
    integer :: iter, max_iter
    
    ! Parámetros
    h = 0.5d0
    x0 = 1.0d0
    x1 = 1.5d0
    x2 = 2.0d0
    y0 = 0.0d0          ! y(1) = 0
    y2 = log(2.0d0)     ! y(2) = ln(2)
    tol = 1.0d-12
    max_iter = 50
    
    ! Valor inicial para y1
    y1 = (y0 + y2) / 2.0d0
    
    print *, 'MÉTODO DE DIFERENCIAS FINITAS NO LINEAL (h=0.5)'
    print *, '=============================================='
    print *, 'Ecuación: y'''' = -(y'')² - y + ln(x)'
    print *, 'Puntos: x0=1.0, x1=1.5, x2=2.0'
    print *, 'Condiciones: y(1)=0, y(2)=ln(2)'
    print *, ''
    
    ! Método de Newton para una variable
    do iter = 1, max_iter
        ! Calcular F(y1) y dF/dy1
        F = funcion_F(y0, y1, y2, x1, h)
        dF_dy1 = derivada_F(y0, y1, y2, x1, h)
        
        ! Actualizar y1
        y1_new = y1 - F / dF_dy1
        
        error = abs(y1_new - y1)
        y1 = y1_new
        
        print *, 'Iteración', iter, ': y1 =', y1, ', Error =', error
        
        if (error < tol) then
            print *, 'Convergencia alcanzada después de', iter, 'iteraciones'
            exit
        end if
    end do
    
    y1_exact = log(1.5d0)
    
    print *, ''
    print *, 'RESULTADO FINAL:'
    print *, 'Aproximado: y(1.5) =', y1
    print *, 'Exacto:     y(1.5) =', y1_exact
    print *, 'Error:             =', abs(y1 - y1_exact)

contains
    
    function funcion_F(y0, y1, y2, x1, h) result(F)
        real(8), intent(in) :: y0, y1, y2, x1, h
        real(8) :: F, y_pp, y_p
        
        ! Aproximaciones de derivadas
        y_pp = (y0 - 2.0d0 * y1 + y2) / (h**2)
        y_p = (y2 - y0) / (2.0d0 * h)
        
        ! Ecuación discretizada
        F = y_pp + y_p**2 + y1 - log(x1)
    end function funcion_F
    
    function derivada_F(y0, y1, y2, x1, h) result(dF)
        real(8), intent(in) :: y0, y1, y2, x1, h
        real(8) :: dF, eps, F_plus, F_minus
        
        eps = 1.0d-8
        F_plus = funcion_F(y0, y1 + eps, y2, x1, h)
        F_minus = funcion_F(y0, y1 - eps, y2, x1, h)
        
        dF = (F_plus - F_minus) / (2.0d0 * eps)
    end function derivada_F

end program diferencias_finitas_simple
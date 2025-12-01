PROGRAM EulerModificado
    !-----------------------------------------------------------------------
    ! Ejercicio 1.a: Método de Euler Modificado
    ! Ecuación: y' = t*e^(3t) - 2y
    ! Intervalo: 0 <= t <= 1
    ! Condición inicial: y(0) = 0
    ! Paso (h): 0.5
    !-----------------------------------------------------------------------
    IMPLICIT NONE
    
    ! Definición de precisión doble para mayor exactitud
    INTEGER, PARAMETER :: dp = SELECTED_REAL_KIND(15, 307)
    
    REAL(dp) :: t, y, h, t_fin
    REAL(dp) :: y_pred, k1, k2, y_real, error_abs
    INTEGER :: i, n_pasos

    ! --- Parámetros del problema ---
    t = 0.0_dp          ! Tiempo inicial
    y = 0.0_dp          ! Valor inicial y(0)
    h = 0.5_dp          ! Tamaño del paso
    t_fin = 1.0_dp      ! Tiempo final

    ! Calcular número de pasos
    n_pasos = NINT((t_fin - t) / h)

   ! Encabezado de la tabla
    PRINT *, "Resolucion del Problema 1.a - Metodo Euler Modificado"
    PRINT *, "======================================================================"
    PRINT *, "Referencia Analitica:"
    PRINT *, "   y(t) = (1/5)t*e^(3t) - (1/25)e^(3t) + (1/25)e^(-2t)"
    PRINT *, "======================================================================"
    PRINT *, "   t    |   y (Aprox)    |    y (Real)    |   |Error Abs|"
    PRINT *, "----------------------------------------------------------------------"
    ! Imprimir condición inicial (t=0)
    y_real = solucion_exacta(t)
    PRINT '(F6.2, 3(3X, F12.6))', t, y, y_real, ABS(y - y_real)

    ! --- Bucle principal del método ---
    DO i = 1, n_pasos
        ! 1. Calcular la pendiente en el punto actual (k1)
        k1 = f(t, y)
        
        ! 2. Predicción (Euler estándar) para estimar y al final del paso
        y_pred = y + h * k1
        
        ! 3. Calcular la pendiente en el punto predicho (k2)
        !    Nota: el tiempo avanza a t + h
        k2 = f(t + h, y_pred)
        
        ! 4. Corrección (Euler Modificado / Heun)
        !    Promedio de las pendientes k1 y k2
        y = y + (h / 2.0_dp) * (k1 + k2)
        
        ! 5. Avanzar el tiempo
        t = t + h
        
        ! 6. Calcular solución real y error para comparar
        y_real = solucion_exacta(t)
        error_abs = ABS(y - y_real)
        
        ! Imprimir resultados del paso
        PRINT '(F6.2, 3(3X, F12.6))', t, y, y_real, error_abs
    END DO
    
    PRINT *, "----------------------------------------------------------------------"

CONTAINS

    ! --- Función f(t, y) que define la EDO: y' = te^(3t) - 2y ---
    FUNCTION f(t_val, y_val) RESULT(res)
        REAL(dp), INTENT(IN) :: t_val, y_val
        REAL(dp) :: res
        
        res = t_val * EXP(3.0_dp * t_val) - 2.0_dp * y_val
    END FUNCTION f

    ! --- Solución analítica exacta dada en el problema ---
    ! y(t) = (1/5)te^(3t) - (1/25)e^(3t) + (1/25)e^(-2t)
    FUNCTION solucion_exacta(t_val) RESULT(res)
        REAL(dp), INTENT(IN) :: t_val
        REAL(dp) :: res
        
        res = (1.0_dp/5.0_dp) * t_val * EXP(3.0_dp * t_val) &
            - (1.0_dp/25.0_dp) * EXP(3.0_dp * t_val) &
            + (1.0_dp/25.0_dp) * EXP(-2.0_dp * t_val)
    END FUNCTION solucion_exacta

END PROGRAM EulerModificado
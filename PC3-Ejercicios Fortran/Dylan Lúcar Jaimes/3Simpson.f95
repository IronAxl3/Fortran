PROGRAM Simpson_Compuesto_1a
    IMPLICIT NONE
    INTEGER, PARAMETER :: dp = SELECTED_REAL_KIND(15, 307)
    INTEGER :: n, i
    REAL(dp) :: a, b, h, x, suma, resultado
    REAL(dp) :: valor_real, error_abs

    a = 1.0_dp
    b = 2.0_dp
    n = 4

    h = (b - a) / REAL(n, dp)

    suma = f(a) + f(b)

    DO i = 1, n - 1
        x = a + i * h
        IF (MOD(i, 2) == 0) THEN
            suma = suma + 2.0_dp * f(x)
        ELSE
            suma = suma + 4.0_dp * f(x)
        END IF
    END DO

    resultado = (h / 3.0_dp) * suma

    valor_real = ( (b**2/2.0_dp)*LOG(b) - (b**2/4.0_dp) ) - &
                 ( (a**2/2.0_dp)*LOG(a) - (a**2/4.0_dp) )

    error_abs = ABS(resultado - valor_real)

    PRINT *, "Ejercicio 1.a (Metodo Simpson Compuesto)"
    PRINT *, "========================================"
    PRINT '(A, F6.2)', " Limite inferior (a): ", a
    PRINT '(A, F6.2)', " Limite superior (b): ", b
    PRINT '(A, I4)',   " Subintervalos (n):   ", n
    PRINT '(A, F8.4)', " Paso (h):            ", h
    PRINT *
    PRINT '(A, F12.8)', " Resultado Simpson:   ", resultado
    PRINT '(A, F12.8)', " Valor Analitico:     ", valor_real
    PRINT '(A, E12.4)', " Error Absoluto:      ", error_abs
    PRINT *, "========================================"

CONTAINS

    FUNCTION f(x_val) RESULT(y)
        REAL(dp), INTENT(IN) :: x_val
        REAL(dp) :: y
        y = x_val * LOG(x_val)
    END FUNCTION f

END PROGRAM Simpson_Compuesto_1a
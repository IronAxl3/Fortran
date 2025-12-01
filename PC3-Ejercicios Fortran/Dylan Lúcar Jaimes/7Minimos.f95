PROGRAM Minimos_Cuadrados_1a
    IMPLICIT NONE
    INTEGER, PARAMETER :: dp = SELECTED_REAL_KIND(15, 307)
    REAL(dp) :: a, b
    REAL(dp) :: s0, s1, s2
    REAL(dp) :: f_int, xf_int
    REAL(dp) :: det, a0, a1

    a = 0.0_dp
    b = 1.0_dp

    s0 = b - a
    s1 = (b**2 - a**2) / 2.0_dp
    s2 = (b**3 - a**3) / 3.0_dp

    f_int = ((b**3)/3.0_dp + 3.0_dp*(b**2)/2.0_dp + 2.0_dp*b) - &
            ((a**3)/3.0_dp + 3.0_dp*(a**2)/2.0_dp + 2.0_dp*a)

    xf_int = ((b**4)/4.0_dp + (b**3) + (b**2)) - &
             ((a**4)/4.0_dp + (a**3) + (a**2))

    det = s0 * s2 - s1 * s1

    IF (ABS(det) < 1.0E-10) THEN
        PRINT *, "Error: El sistema es singular."
    ELSE
        a0 = (f_int * s2 - xf_int * s1) / det
        a1 = (s0 * xf_int - s1 * f_int) / det

        PRINT *, "Ejercicio 1.a - Minimos Cuadrados Continuos"
        PRINT *, "==========================================="
        PRINT *, "Funcion: f(x) = x^2 + 3x + 2"
        PRINT *, "Intervalo: [", a, ",", b, "]"
        PRINT *
        PRINT '(A, F12.6)', "Coeficiente a0: ", a0
        PRINT '(A, F12.6)', "Coeficiente a1: ", a1
        PRINT *
        PRINT '(A, F8.4, A, F8.4, A)', "Polinomio: P(x) = ", a1, "x + ", a0
    END IF

END PROGRAM Minimos_Cuadrados_1a
PROGRAM Spline_Natural_Problema_3a
    IMPLICIT NONE
    INTEGER, PARAMETER :: dp = SELECTED_REAL_KIND(15, 307)
    INTEGER :: n, i
    REAL(dp), ALLOCATABLE :: x(:), a(:), b(:), c(:), d(:), h(:)
    REAL(dp), ALLOCATABLE :: alpha(:), l(:), mu(:), z(:)

    n = 1 

    ALLOCATE(x(0:n), a(0:n), b(0:n-1), c(0:n), d(0:n-1), h(0:n-1))
    ALLOCATE(alpha(1:n-1), l(0:n), mu(0:n-1), z(0:n))

    x(0) = 8.3_dp
    a(0) = 17.56492_dp
    x(1) = 8.6_dp
    a(1) = 18.50515_dp

    DO i = 0, n - 1
        h(i) = x(i+1) - x(i)
    END DO

    DO i = 1, n - 1
        alpha(i) = 3.0_dp * (a(i+1) * h(i-1) - a(i) * (x(i+1) - x(i-1)) + a(i-1) * h(i)) / (h(i) * h(i-1))
    END DO

    l(0) = 1.0_dp
    mu(0) = 0.0_dp
    z(0) = 0.0_dp

    DO i = 1, n - 1
        l(i) = 2.0_dp * (x(i+1) - x(i-1)) - h(i-1) * mu(i-1)
        mu(i) = h(i) / l(i)
        z(i) = (alpha(i) - h(i-1) * z(i-1)) / l(i)
    END DO

    l(n) = 1.0_dp
    z(n) = 0.0_dp
    c(n) = 0.0_dp

    DO i = n - 1, 0, -1
        c(i) = z(i) - mu(i) * c(i+1)
        b(i) = (a(i+1) - a(i)) / h(i) - h(i) * (c(i+1) + 2.0_dp * c(i)) / 3.0_dp
        d(i) = (c(i+1) - c(i)) / (3.0_dp * h(i))
    END DO

    PRINT *, "Solucion del Problema 3.a (Spline Cubico Natural)"
    PRINT *, "-------------------------------------------------"
    DO i = 0, n - 1
        PRINT '(A, F5.2, A, F5.2, A)', "Intervalo [", x(i), ", ", x(i+1), "]:"
        PRINT '(A, F12.6, A, F12.6, A, F5.2, A)', "S(x) = ", a(i), " + ", b(i), "(x - ", x(i), ")"
        PRINT '(A, F12.6, A, F5.2, A)', "       + ", c(i), "(x - ", x(i), ")^2"
        PRINT '(A, F12.6, A, F5.2, A)', "       + ", d(i), "(x - ", x(i), ")^3"
        PRINT *
        PRINT *, "Coeficientes:"
        PRINT *, "a = ", a(i)
        PRINT *, "b = ", b(i)
        PRINT *, "c = ", c(i)
        PRINT *, "d = ", d(i)
    END DO

END PROGRAM Spline_Natural_Problema_3a
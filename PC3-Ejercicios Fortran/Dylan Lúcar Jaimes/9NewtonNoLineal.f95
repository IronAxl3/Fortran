PROGRAM Newton_Sistemas_1a
    IMPLICIT NONE
    INTEGER, PARAMETER :: dp = SELECTED_REAL_KIND(15, 307)
    INTEGER :: k
    REAL(dp) :: x(2), F(2), J(2,2), y(2), det

    x = 0.0_dp

    PRINT *, "Ejercicio 1.a - Newton para Sistemas"
    PRINT *, "===================================="
    PRINT '(A, 2F12.6)', "x(0) = ", x

    DO k = 1, 2
        F(1) = 4.0_dp * x(1)**2 - 20.0_dp * x(1) + 0.25_dp * x(2)**2 + 8.0_dp
        F(2) = 0.5_dp * x(1) * x(2)**2 + 2.0_dp * x(1) - 5.0_dp * x(2) + 8.0_dp

        J(1,1) = 8.0_dp * x(1) - 20.0_dp
        J(1,2) = 0.5_dp * x(2)
        J(2,1) = 0.5_dp * x(2)**2 + 2.0_dp
        J(2,2) = x(1) * x(2) - 5.0_dp

        det = J(1,1) * J(2,2) - J(1,2) * J(2,1)

        IF (ABS(det) < 1.0E-12) STOP "Jacobiano singular"

        y(1) = ( (-F(1)) * J(2,2) - J(1,2) * (-F(2)) ) / det
        y(2) = ( J(1,1) * (-F(2)) - (-F(1)) * J(2,1) ) / det

        x = x + y

        PRINT '(A, I1, A, 2F12.6)', "x(", k, ") = ", x
    END DO

END PROGRAM Newton_Sistemas_1a
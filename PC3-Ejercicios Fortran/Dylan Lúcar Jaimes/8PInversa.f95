PROGRAM PotenciaInversa_1a
    IMPLICIT NONE
    INTEGER, PARAMETER :: dp = SELECTED_REAL_KIND(15, 307)
    INTEGER :: i, k, p, n
    REAL(dp) :: mu, max_val
    REAL(dp), DIMENSION(3,3) :: A, A_sys
    REAL(dp), DIMENSION(3) :: x, y, b

    n = 3

    A(1,1) = 2.0_dp; A(1,2) = 1.0_dp; A(1,3) = 1.0_dp
    A(2,1) = 1.0_dp; A(2,2) = 2.0_dp; A(2,3) = 1.0_dp
    A(3,1) = 1.0_dp; A(3,2) = 1.0_dp; A(3,3) = 2.0_dp

    x(1) = 1.0_dp
    x(2) = -1.0_dp
    x(3) = 2.0_dp

    p = 1
    max_val = ABS(x(1))
    DO i = 2, n
        IF (ABS(x(i)) > max_val) THEN
            max_val = ABS(x(i))
            p = i
        END IF
    END DO

    x = x / x(p)

    PRINT *, "Metodo de Potencia Inversa - Ejercicio 1.a"
    PRINT *, "Vector Inicial normalizado:"
    PRINT '(3F12.6)', x

    DO k = 1, 3
        b = x
        A_sys = A 
        
        CALL gaussian_elimination(n, A_sys, b, y)

        mu = y(p)

        p = 1
        max_val = ABS(y(1))
        DO i = 2, n
            IF (ABS(y(i)) > max_val) THEN
                max_val = ABS(y(i))
                p = i
            END IF
        END DO

        x = y / y(p)

        PRINT *, "----------------------------------------"
        PRINT '(A, I2)', "Iteracion: ", k
        PRINT '(A, F12.6)', "Eigenvalor aprox (de A^-1): ", mu
        PRINT '(A, F12.6)', "Eigenvalor aprox (de A):    ", 1.0_dp / mu
        PRINT '(A)', "Eigenvector aprox:"
        PRINT '(3F12.6)', x
    END DO

CONTAINS

    SUBROUTINE gaussian_elimination(n, Mat, rhs, sol)
        INTEGER, INTENT(IN) :: n
        REAL(dp), DIMENSION(n,n), INTENT(INOUT) :: Mat
        REAL(dp), DIMENSION(n), INTENT(INOUT) :: rhs
        REAL(dp), DIMENSION(n), INTENT(OUT) :: sol
        INTEGER :: i, j, k_g
        REAL(dp) :: factor, temp

        DO k_g = 1, n-1
            DO i = k_g+1, n
                factor = Mat(i,k_g) / Mat(k_g,k_g)
                rhs(i) = rhs(i) - factor * rhs(k_g)
                DO j = k_g, n
                    Mat(i,j) = Mat(i,j) - factor * Mat(k_g,j)
                END DO
            END DO
        END DO

        sol(n) = rhs(n) / Mat(n,n)
        DO i = n-1, 1, -1
            temp = rhs(i)
            DO j = i+1, n
                temp = temp - Mat(i,j) * sol(j)
            END DO
            sol(i) = temp / Mat(i,i)
        END DO
    END SUBROUTINE gaussian_elimination

END PROGRAM PotenciaInversa_1a
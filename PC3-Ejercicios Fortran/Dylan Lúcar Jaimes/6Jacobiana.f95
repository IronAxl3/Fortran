PROGRAM Jacobi_1a
    IMPLICIT NONE
    INTEGER, PARAMETER :: dp = SELECTED_REAL_KIND(15, 307)
    INTEGER :: i, j, k, n
    REAL(dp), DIMENSION(3,3) :: A
    REAL(dp), DIMENSION(3) :: b, x_old, x_new
    REAL(dp) :: sigma

    n = 3
    
    A(1,1) = 3.0_dp; A(1,2) = -1.0_dp; A(1,3) = 1.0_dp
    A(2,1) = 3.0_dp; A(2,2) = 6.0_dp;  A(2,3) = 2.0_dp
    A(3,1) = 3.0_dp; A(3,2) = 3.0_dp;  A(3,3) = 7.0_dp
    
    b(1) = 1.0_dp; b(2) = 0.0_dp; b(3) = 4.0_dp
    
    x_old = 0.0_dp
    
    PRINT *, "Ejercicio 1.a (Metodo de Jacobi)"
    PRINT *, "================================"
    PRINT '(A, 3F12.7)', "Iteracion 0: ", x_old

    DO k = 1, 2
        DO i = 1, n
            sigma = 0.0_dp
            DO j = 1, n
                IF (j /= i) THEN
                    sigma = sigma + A(i,j) * x_old(j)
                END IF
            END DO
            x_new(i) = (b(i) - sigma) / A(i,i)
        END DO
        
        PRINT '(A, I1, A, 3F12.7)', "Iteracion ", k, ": ", x_new
        
        x_old = x_new
    END DO
    
END PROGRAM Jacobi_1a
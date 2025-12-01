PROGRAM Calor_Diferencias_Regresivas
    IMPLICIT NONE
    INTEGER, PARAMETER :: dp = SELECTED_REAL_KIND(15, 307)
    INTEGER :: m, N, i, j
    REAL(dp) :: L, T_max, h, k, lambda, pi
    REAL(dp) :: t_actual, x_val, u_exacta, error_abs
    REAL(dp), ALLOCATABLE :: x(:), w(:), a_diag(:), b_diag(:), c_diag(:), rhs(:), sol(:)
    REAL(dp), ALLOCATABLE :: alpha(:), beta(:), z(:)

    ! --- Definicion del Ejercicio 1 (Cap 12.2) ---
    L = 2.0_dp          ! Longitud espacial (0 < x < 2)
    T_max = 0.1_dp      ! Tiempo maximo (0 < t < 0.1)
    m = 4               ! Intervalos espaciales
    N = 2               ! Pasos de tiempo
    pi = 4.0_dp * ATAN(1.0_dp)

    ! --- Calculo de parametros del metodo ---
    h = L / REAL(m, dp)
    k = T_max / REAL(N, dp)
    lambda = k / (h**2)

    ! --- Asignacion de memoria ---
    ALLOCATE(x(0:m), w(0:m))
    ! Vectores para el sistema tridiagonal (dimension interna m-1)
    ALLOCATE(a_diag(m-1), b_diag(m-1), c_diag(m-1), rhs(m-1), sol(m-1))
    ! Vectores auxiliares para algoritmo de Crout/Thomas
    ALLOCATE(alpha(m-1), beta(m-1), z(m-1))

    ! --- Inicializacion ---
    ! Puntos de la malla y condicion inicial u(x,0) = sin(pi*x/2)
    DO i = 0, m
        x(i) = REAL(i, dp) * h
        w(i) = SIN((pi * x(i)) / 2.0_dp)
    END DO

    ! --- Salida de encabezado ---
    PRINT *, "======================================================================"
    PRINT *, "       SOLUCION NUMERICA ECUACION DE CALOR (DIFERENCIAS REGRESIVAS)   "
    PRINT *, "======================================================================"
    PRINT *, "Parametros:"
    PRINT '(A, I4)',   "  m (intervalos x) = ", m
    PRINT '(A, I4)',   "  N (pasos tiempo) = ", N
    PRINT '(A, F8.4)', "  h (delta x)      = ", h
    PRINT '(A, F8.4)', "  k (delta t)      = ", k
    PRINT '(A, F8.4)', "  Lambda           = ", lambda
    PRINT *, "----------------------------------------------------------------------"
    PRINT *, "Iteracion Temporal |   x    |  Aprox (w)   |   Real (u)   |   Error   "
    PRINT *, "----------------------------------------------------------------------"

    ! Imprimir estado inicial (t=0)
    t_actual = 0.0_dp
    DO i = 1, m-1
        u_exacta = EXP(-(pi**2/4.0_dp)*t_actual) * SIN((pi*x(i))/2.0_dp)
        PRINT '(I5, A, F6.2, 3(3X, F10.6))', 0, " (t=0.00)", x(i), w(i), u_exacta, ABS(w(i)-u_exacta)
    END DO
    PRINT * ! --- Bucle de Tiempo ---
    DO j = 1, N
        t_actual = REAL(j, dp) * k

        ! 1. Construir el sistema tridiagonal Ax = b para los puntos interiores
        ! La ecuacion es: -lambda*w(i-1) + (1+2*lambda)*w(i) - lambda*w(i+1) = w_prev(i)
        
        DO i = 1, m-1
            ! Diagonal principal
            b_diag(i) = 1.0_dp + 2.0_dp * lambda
            ! Diagonales superior e inferior
            a_diag(i) = -lambda
            c_diag(i) = -lambda
            ! Lado derecho (valores del paso de tiempo anterior)
            rhs(i) = w(i)
        END DO

        ! Ajuste por condiciones de frontera (w(0)=0 y w(m)=0)
        ! En este caso son 0, asi que no suman nada al lado derecho, 
        ! pero formalmente se sumaria lambda*w(0) al primero y lambda*w(m) al ultimo.

        ! 2. Resolver sistema tridiagonal (Algoritmo de Crout/Thomas)
        ! Paso Forward
        alpha(1) = b_diag(1)
        z(1) = rhs(1) / alpha(1)
        
        DO i = 2, m-1
            beta(i) = a_diag(i) / alpha(i-1)
            alpha(i) = b_diag(i) - beta(i) * c_diag(i-1)
            z(i) = (rhs(i) - a_diag(i) * z(i-1)) / alpha(i)
        END DO
        
        ! Paso Backward (Sustitucion hacia atras)
        sol(m-1) = z(m-1)
        DO i = m-2, 1, -1
            sol(i) = z(i) - (c_diag(i) * sol(i+1)) / alpha(i)
        END DO

        ! 3. Actualizar vector w con la solucion
        DO i = 1, m-1
            w(i) = sol(i)
        END DO

        ! 4. Reportar resultados del paso
        DO i = 1, m-1
            ! Solucion analitica: u(x,t) = e^(-(pi^2/4)t) * sin(pi*x/2)
            u_exacta = EXP(-(pi**2/4.0_dp)*t_actual) * SIN((pi*x(i))/2.0_dp)
            error_abs = ABS(w(i) - u_exacta)
            
            PRINT '(I5, A, F4.2, A, 1X, F6.2, 3(3X, F10.6))', &
                  j, " (t=", t_actual, ")", x(i), w(i), u_exacta, error_abs
        END DO
        PRINT * ! Linea en blanco entre pasos de tiempo
    END DO

    PRINT *, "======================================================================"
    PRINT *, "Analisis de Resultados:"
    PRINT *, "El metodo de diferencias regresivas es incondicionalmente estable."
    PRINT *, "Con los parametros dados (m=4, N=2), el error se mantiene bajo,"
    PRINT *, "pero disminuiria si redujeramos el paso h y k."
    PRINT *, "======================================================================"

    ! Limpieza
    DEALLOCATE(x, w, a_diag, b_diag, c_diag, rhs, sol, alpha, beta, z)

END PROGRAM Calor_Diferencias_Regresivas
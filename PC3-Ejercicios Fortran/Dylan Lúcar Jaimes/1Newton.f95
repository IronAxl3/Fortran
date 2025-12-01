PROGRAM Newton_Item_A
    IMPLICIT NONE

    ! Declaración de variables
    INTEGER :: iter, max_iter
    REAL :: x0, x1, error, tol, fx, dfx

    ! --- PARÁMETROS DE CONFIGURACIÓN ---
    tol = 1.0E-4

    max_iter = 100
    
    x0 = 2.0

    
    PRINT *, "Resolucion del Problema 5.a por Metodo de Newton"
    PRINT *, "Funcion: f(x) = x^3 - 2x^2 - 5"
    PRINT *, "Intervalo: [1, 4], Tolerancia:", tol
    PRINT *, "---------------------------------------------------------"
    PRINT *, "Iter      x_actual          f(x)             Error"
    PRINT *, "---------------------------------------------------------"

    ! --- BUCLE PRINCIPAL DE NEWTON-RAPHSON ---
    DO iter = 1, max_iter
        
      
        fx = f(x0)
        dfx = df(x0)


        IF (ABS(dfx) < 1.0E-6) THEN
            PRINT *, "Error: Derivada cercana a cero. El metodo falla."
            EXIT
        END IF


        x1 = x0 - (fx / dfx)

 
        error = ABS(x1 - x0)

  
        PRINT '(I3, 4X, F12.8, 4X, F12.6, 4X, E12.4)', iter, x0, fx, error

      
        IF (error < tol) THEN
            PRINT *, "---------------------------------------------------------"
            PRINT *, "CONVERGENCIA ALCANZADA."
            PRINT '(A, F12.8)', "Raiz aproximada: ", x1
            PRINT *, "Iteraciones totales: ", iter
            EXIT
        END IF

        
        x0 = x1

       
        IF (iter == max_iter) THEN
            PRINT *, "No se alcanzo convergencia tras ", max_iter, " iteraciones."
        END IF
    END DO

CONTAINS

    
    FUNCTION f(x)
        REAL, INTENT(IN) :: x
        REAL :: f
        f = x**3 - 2.0*x**2 - 5.0
    END FUNCTION f

  
    FUNCTION df(x)
        REAL, INTENT(IN) :: x
        REAL :: df
        df = 3.0*x**2 - 4.0*x
    END FUNCTION df

END PROGRAM Newton_Item_A
MODULE PrecisionAritmetica
    IMPLICIT NONE
    ! Definimos la precisión (doble) para las variables internas,
    ! aunque luego simularemos el corte a 3 dígitos.
    INTEGER, PARAMETER :: dp = SELECTED_REAL_KIND(15, 307)

CONTAINS

    !----------------------------------------------------------------------
    ! Función para simular aritmética de corte a k dígitos (k=3)
    ! Entradas: valor (número a cortar)
    ! Salida: número truncado a 3 dígitos significativos
    !----------------------------------------------------------------------
    FUNCTION chop(valor) RESULT(res)
        REAL(dp), INTENT(IN) :: valor
        REAL(dp) :: res
        REAL(dp) :: escala
        INTEGER :: exponente, digitos

        digitos = 3 ! Ejercicio pide 3 dígitos

        IF (valor == 0.0_dp) THEN
            res = 0.0_dp
            RETURN
        END IF

        ! Calcular el exponente base 10 para normalizar
        exponente = FLOOR(LOG10(ABS(valor)))
        
        ! Factor de escala para mover el punto decimal
        escala = 10.0_dp**(digitos - 1 - exponente)

        ! Truncar (AINT trunca hacia cero, simulando el 'corte')
        res = AINT(valor * escala) / escala
    END FUNCTION chop

END MODULE PrecisionAritmetica

PROGRAM Ejercicio9a
    USE PrecisionAritmetica
    IMPLICIT NONE

    ! Declaración de variables
    REAL(dp) :: A(2,2), b(2), x(2)
    REAL(dp) :: m, term_temp
    REAL(dp) :: x_real(2)
    
    ! Inicialización del sistema según la imagen 9.a
    ! Ecuación 1: 0.03x1 + 58.9x2 = 59.2
    ! Ecuación 2: 5.31x1 - 6.10x2 = 47.0
    
    A(1,1) = 0.03_dp
    A(1,2) = 58.9_dp
    b(1)   = 59.2_dp

    A(2,1) = 5.31_dp
    A(2,2) = -6.10_dp
    b(2)   = 47.0_dp

    ! Solución real dada en el problema
    x_real = (/ 10.0_dp, 1.0_dp /)

    PRINT *, "--- Ejercicio 9.a: Eliminacion Gaussiana (Corte 3 digitos) ---"
    PRINT *, "Sistema Original:"
    PRINT '(F10.2, " x1 + ", F10.2, " x2 = ", F10.2)', A(1,1), A(1,2), b(1)
    PRINT '(F10.2, " x1 + ", F10.2, " x2 = ", F10.2)', A(2,1), A(2,2), b(2)
    PRINT *, "----------------------------------------------------------"

    ! --- PASO 1: ELIMINACIÓN HACIA ADELANTE ---
    ! Objetivo: Hacer cero el elemento A(2,1)
    ! Multiplicador m = A(2,1) / A(1,1)
    
    ! Importante: Cada operación aritmética debe pasar por 'chop'
    m = chop(A(2,1) / A(1,1))
    PRINT *, "Multiplicador m21 (cortado): ", m

    ! Actualizar Fila 2: E2 = E2 - m * E1
    ! A(2,1) se asume 0, calculamos A(2,2)
    
    ! Operacion: m * A(1,2)
    term_temp = chop(m * A(1,2))
    ! Operacion: A(2,2) - term_temp
    A(2,2) = chop(A(2,2) - term_temp)

    ! Actualizar vector b(2)
    ! Operacion: m * b(1)
    term_temp = chop(m * b(1))
    ! Operacion: b(2) - term_temp
    b(2) = chop(b(2) - term_temp)

    ! --- PASO 2: SUSTITUCIÓN HACIA ATRÁS ---
    
    ! Calcular x2 = b(2) / A(2,2)
    x(2) = chop(b(2) / A(2,2))

    ! Calcular x1 = (b(1) - A(1,2)*x2) / A(1,1)
    ! 1. Multiplicacion
    term_temp = chop(A(1,2) * x(2))
    ! 2. Resta
    term_temp = chop(b(1) - term_temp)
    ! 3. Division
    x(1) = chop(term_temp / A(1,1))

    ! --- RESULTADOS ---
    PRINT *, " "
    PRINT *, "Resultados con aritmetica de corte (3 digitos):"
    PRINT '(A, F10.3)', "  x1 (Aprox) = ", x(1)
    PRINT '(A, F10.3)', "  x2 (Aprox) = ", x(2)
    
    PRINT *, " "
    PRINT *, "Solucion Real:"
    PRINT '(A, F10.3)', "  x1 (Real)  = ", x_real(1)
    PRINT '(A, F10.3)', "  x2 (Real)  = ", x_real(2)

    PRINT *, " "
    PRINT *, "Errores Absolutos:"
    PRINT '(A, F10.3)', "  Error x1   = ", ABS(x_real(1) - x(1))
    PRINT '(A, F10.3)', "  Error x2   = ", ABS(x_real(2) - x(2))
    
    PRINT *, " "
    PRINT *, "Nota: El error grande se debe al pivote pequeno (0.03)"
    PRINT *, "      sin intercambio de filas."

END PROGRAM Ejercicio9a
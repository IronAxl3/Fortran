! Aproximación lineal por mínimos cuadrados de f(x)=x^2+3x+2 en [0,1]
program MMC_8_2a
  implicit none
write
  ! Declaración de variables
  real :: a, b, Emin
  real :: M(2,2), rhs(2), det


  ! Productos internos calculados analíticamente
  M(1,1) = 1.0            ! <1,1>
  M(1,2) = 0.5            ! <1,x>
  M(2,1) = M(1,2)         ! <x,1>
  M(2,2) = 1.0/3.0        ! <x,x>

  rhs(1) = 23.0/6.0       ! <f,1>
  rhs(2) = 9.0/4.0        ! <f,x>

  det = M(1,1)*M(2,2) - M(1,2)*M(2,1)
  b = (rhs(1)*M(2,2) - M(1,2)*rhs(2))/det
  a = (M(1,1)*rhs(2) - M(2,1)*rhs(1))/det

  ! error cuadrático mínimo 
  Emin = 1.0/180.0

  ! Salida de resultados
  (*,'(A)') '----------------------------------------'
  write(*,'(A)') 'Aproximación lineal por mínimos cuadrados'
  write(*,'(A)') 'para f(x)=x^2+3x+2 en [0,1]'
  write(*,'(A)') '----------------------------------------'
  write(*,'(A,F10.6)') 'a = ', a
  write(*,'(A,F10.6)') 'b = ', b
  write(*,'(A,F10.6)') 'Error cuadrático integral Emin = ', Emin
  write(*,'(A)') '----------------------------------------'
  write(*,'(A)') 'Polinomio óptimo: p(x) = ax + b'
  write(*,'(A,F6.4,A,F6.4)') 'p(x) = ', a, ' x + ', b
  write(*,'(A)') '----------------------------------------'

end program MMC_8_2a
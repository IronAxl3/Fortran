! Ajuste por mínimos cuadrados continuos
!  f(x) = x^3  en [0,2]  -->  p(x) = a x + b
!----------------------------------------------------------
program ajuste_mincuad
  implicit none
  real :: a, b, E, det
  real :: A11, A12, A21, A22, rhs1, rhs2
  real, external :: int_pol, int_f1, int_fx

  ! ----- Productos internos (integrales analíticas) -----
  A11 = int_pol(0.0, 2.0, 0, 0)   ! <1,1>
  A12 = int_pol(0.0, 2.0, 1, 0)   ! <x,1>
  A22 = int_pol(0.0, 2.0, 1, 1)   ! <x,x>
  A21 = A12                       ! simetría

  rhs1 = int_f1(0.0, 2.0)         ! <x^3,1>
  rhs2 = int_fx(0.0, 2.0)         ! <x^3,x>

  ! ----- Resolución del sistema 2×2 -----
  det = A11*A22 - A12*A21
  b = (A22*rhs1 - A12*rhs2) / det
  a = (A11*rhs2 - A21*rhs1) / det

  ! ----- Error cuadrático E = ∫₀² (x³ − a x − b)² dx -----
  E = int_pol(0.0, 2.0, 3, 3) + a**2*int_pol(0.0, 2.0, 1, 1) &
      + b**2*int_pol(0.0, 2.0, 0, 0) - 2.0*a*int_pol(0.0, 2.0, 3, 1) &
      - 2.0*b*int_pol(0.0, 2.0, 3, 0) + 2.0*a*b*int_pol(0.0, 2.0, 1, 0)

  ! ----- Resultados -----
  print '(A)', 'Polinomio de minimos cuadrados en [0,2]'
  print '(A,F12.8,A,F12.8)', '  a = ', a, '   b = ', b
  print '(A,F12.8)', 'Error cuadratico E = ', E
end program ajuste_mincuad

!----------------------------------------------------------
! ∫_{x0}^{x1} x^{p+q} dx
!----------------------------------------------------------
real function int_pol(x0, x1, p, q)
  implicit none
  real, intent(in) :: x0, x1
  integer, intent(in) :: p, q
  integer :: n
  n = p + q
  int_pol = (x1**(n+1) - x0**(n+1)) / real(n+1)
end function int_pol

!----------------------------------------------------------
! ∫_{x0}^{x1} x³ dx
!----------------------------------------------------------
real function int_f1(x0, x1)
  implicit none
  real, intent(in) :: x0, x1
  int_f1 = 0.25*(x1**4 - x0**4)
end function int_f1

!----------------------------------------------------------
! ∫_{x0}^{x1} x⁴ dx
!----------------------------------------------------------
real function int_fx(x0, x1)
  implicit none
  real, intent(in) :: x0, x1
  int_fx = 0.2*(x1**5 - x0**5)
end function int_fx
program richardson
  implicit none
  real :: h1, h2, D1, D2, x, D_mejor
  
  x = 1.0
  h1 = 0.1
  h2 = 0.05

  D1 = (f(x + h1) - f(x - h1)) / (2 * h1)
  D2 = (f(x + h2) - f(x - h2)) / (2 * h2)

  D_mejor = (4 * D2 - D1) / 3  ! Richardson para h1=2h2
  print *, "Derivada mejorada:", D_mejor

contains
  real function f(x)
    real, intent(in) :: x
    f = x**2
  end function f
end program richardson
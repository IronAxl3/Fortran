program derivada_numerica
  implicit none
  real :: x, h, df
  
  x = 1.0
  h = 0.01
  df = (f(x + h) - f(x - h)) / (2 * h)
  print *, "Derivada aproximada:", df
  print *, "Derivada exacta:", 2*x  ! Para f(x)=x², f'(x)=2x

contains
  real function f(x)
    real, intent(in) :: x
    f = x**2
  end function f
end program derivada_numerica
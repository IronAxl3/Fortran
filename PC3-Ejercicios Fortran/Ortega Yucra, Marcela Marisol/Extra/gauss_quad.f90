program gauss_quad
  implicit none
  real :: x(3) = [-0.774596669, 0.0, 0.774596669]
  real :: w(3) = [0.555555556, 0.888888889, 0.555555556]
  real :: a, b, integral
  integer :: i

  a = 0.0; b = 1.0
  integral = 0.0

  do i = 1, 3
    integral = integral + w(i) * f(0.5*(b-a)*x(i) + 0.5*(a+b))
  end do
  integral = integral * 0.5*(b-a)

  print *, "Integral (Gauss):", integral
  print *, "Valor exacto:    ", 1.0/3.0

contains
  real function f(x)
    real, intent(in) :: x
    f = x**2
  end function f
end program gauss_quad
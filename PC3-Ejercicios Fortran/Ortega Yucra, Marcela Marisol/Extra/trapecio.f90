program trapecio
  implicit none
  real :: a, b, h, integral
  integer :: i, n

  a = 0.0; b = 1.0; n = 100
  h = (b - a) / n
  integral = (f(a) + f(b)) / 2.0

  do i = 1, n-1
    integral = integral + f(a + i * h)
  end do
  integral = integral * h

  print *, "Integral (Trapecio):", integral
  print *, "Valor exacto:      ", 1.0/3.0  ! ∫x²dx de 0 a 1 = 1/3

contains
  real function f(x)
    real, intent(in) :: x
    f = x**2
  end function f
end program trapecio
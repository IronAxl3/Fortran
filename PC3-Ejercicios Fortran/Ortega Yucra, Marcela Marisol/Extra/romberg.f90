program romberg
  implicit none
  integer, parameter :: k = 4
  real :: R(k, k), a, b, h
  integer :: i, j, m, n

  a = 0.0; b = 1.0
  R(1,1) = (b - a) * (f(a) + f(b)) / 2.0

  do i = 2, k
    h = (b - a) / 2**(i-1)
    n = 2**(i-2)
    R(i,1) = 0.5 * R(i-1,1) + h * sum([(f(a + (2*j-1)*h), j=1,n)])
    
    do m = 2, i
      R(i,m) = R(i,m-1) + (R(i,m-1) - R(i-1,m-1)) / (4**(m-1) - 1)
    end do
  end do

  print *, "Integral (Romberg):", R(k,k)
  print *, "Valor exacto:      ", 1.0/3.0

contains
  real function f(x)
    real, intent(in) :: x
    f = x**2
  end function f
end program romberg
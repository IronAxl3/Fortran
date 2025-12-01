program chebyshev
  implicit none
  integer :: n
  real :: x, T0, T1, Tn

  x = 0.5
  T0 = 1.0
  T1 = x
  print *, "T0(x) =", T0
  print *, "T1(x) =", T1

  do n = 2, 4
    Tn = 2 * x * T1 - T0
    print *, "T", n, "(x) =", Tn
    T0 = T1
    T1 = Tn
  end do
end program chebyshev
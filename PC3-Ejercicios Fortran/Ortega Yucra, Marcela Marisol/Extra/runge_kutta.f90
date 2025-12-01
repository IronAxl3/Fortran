program runge_kutta
  implicit none
  real :: t0, y0, h, tf, t, y, k1, k2, k3, k4
  integer :: n, i
  
  t0 = 0.0; y0 = 1.0; h = 0.1; tf = 1.0
  n = int((tf - t0) / h)
  t = t0; y = y0
  
  print *, "t", "y"
  print *, t, y
  
  do i = 1, n
    k1 = h * f(t, y)
    k2 = h * f(t + h/2, y + k1/2)
    k3 = h * f(t + h/2, y + k2/2)
    k4 = h * f(t + h, y + k3)
    
    y = y + (k1 + 2*k2 + 2*k3 + k4) / 6
    t = t + h
    print *, t, y
  end do

contains
  real function f(t, y)
    real, intent(in) :: t, y
    f = t + y  ! dy/dt = t + y
  end function f
end program runge_kutta
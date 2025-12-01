program predictor_corrector
  implicit none
  real :: t0, y0, h, tf, t, y, yp, yc
  integer :: n, i
  
  t0 = 0.0; y0 = 1.0; h = 0.1; tf = 1.0
  n = int((tf - t0) / h)
  t = t0; y = y0
  
  print *, "t", "y"
  print *, t, y
  
  do i = 1, n
    ! Predictor (Euler)
    yp = y + h * f(t, y)
    
    ! Corrector (Euler Mejorado)
    yc = y + h * (f(t, y) + f(t + h, yp)) / 2
    
    y = yc
    t = t + h
    print *, t, y
  end do

contains
  real function f(t, y)
    real, intent(in) :: t, y
    f = t + y
  end function f
end program predictor_corrector
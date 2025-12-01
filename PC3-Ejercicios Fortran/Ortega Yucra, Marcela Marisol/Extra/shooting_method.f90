program shooting_method
  implicit none
  real :: ya, yb, xa, xb, h, m1, m2, y1, y2, error, tol
  integer :: iter, max_iter
  
  ! Problema: y'' = y, y(0) = 0, y(1) = e ≈ 2.71828
  xa = 0.0; xb = 1.0; ya = 0.0; yb = exp(1.0)
  h = 0.1; tol = 1e-5; max_iter = 100
  
  ! Pendientes iniciales
  m1 = 1.0; m2 = 2.0
  
  print *, "=== MÉTODO DEL DISPARO ==="
  print *, "Ecuación: y'' = y"
  print *, "Condiciones: y(0) = 0, y(1) = e"
  print *, "Tolerancia:", tol
  print *, ""
  
  do iter = 1, max_iter
    y1 = solve_ode(m1)
    y2 = solve_ode(m2)
    
    error = abs(y1 - yb)
    print *, "Iteración:", iter, "| y'(0) =", m1, "| y(1) =", y1, "| Error =", error
    
    if (error < tol) then
      print *, ""
      print *, "¡CONVERGENCIA ALCANZADA!"
      exit
    end if
    
    ! Interpolación para nueva pendiente
    if (abs(y2 - y1) > 1e-10) then
      m1 = m1 + (m2 - m1) * (yb - y1) / (y2 - y1)
    else
      m1 = m1 + 0.1
    end if
  end do
  
  print *, "Pendiente encontrada: y'(0) =", m1
  print *, "Solución en x = 1: y(1) =", y1
  print *, "Valor exacto:        y(1) =", exp(1.0)
  print *, "Error final:", error

contains
  real function solve_ode(m)
    real, intent(in) :: m
    real :: x, y, z  ! z = dy/dx
    integer :: i, n
    
    x = xa; y = ya; z = m
    n = int((xb - xa) / h)
    
    do i = 1, n
      ! Método de Euler para el sistema:
      ! y' = z
      ! z' = y
      y = y + h * z
      z = z + h * f(y)  ! y'' = y
      x = x + h
    end do
    
    solve_ode = y
  end function solve_ode
  
  real function f(y)
    real, intent(in) :: y
    f = y  ! y'' = y
  end function f
end program shooting_method
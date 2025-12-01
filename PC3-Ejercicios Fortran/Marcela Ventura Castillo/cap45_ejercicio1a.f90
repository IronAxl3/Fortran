program romberg_a
    implicit none
    real(8) :: a, b, h, R(3,3)
    integer :: i, n

    a = 1.0d0
    b = 1.5d0

    ! Cálculo de R_{1,1}
    h = b - a
    R(1,1) = (h/2.0d0) * (f(a) + f(b))

    ! Cálculo de R_{2,1}
    h = h / 2.0d0
    R(2,1) = (h/2.0d0) * (f(a) + 2.0d0*f(a+h) + f(b))

    ! Cálculo de R_{3,1}
    h = h / 2.0d0
    n = 4
    R(3,1) = f(a) + f(b)
    do i = 1, n-1
        R(3,1) = R(3,1) + 2.0d0*f(a + i*h)
    end do
    R(3,1) = (h/2.0d0) * R(3,1)

    ! Extrapolación
    R(2,2) = R(2,1) + (R(2,1) - R(1,1)) / 3.0d0
    R(3,2) = R(3,1) + (R(3,1) - R(2,1)) / 3.0d0
    R(3,3) = R(3,2) + (R(3,2) - R(2,2)) / 15.0d0

    print *, 'R(3,3) = ', R(3,3)

contains

    ! ===== FUNCION f(x) =====
    real(8) function f(x)
        real(8), intent(in) :: x
        f = x**2 * log(x)
    end function f

end program romberg_a

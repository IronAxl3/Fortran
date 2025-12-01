program regresion_lineal
    implicit none
    integer, parameter :: n = 5
    real :: x(n) = [1, 2, 3, 4, 5], y(n) = [2, 3, 5, 7, 11]
    real :: sumx, sumy, sumxy, sumx2, m, b, den
    integer :: i

    sumx = 0; sumy = 0; sumxy = 0; sumx2 = 0

    do i = 1, n
        sumx = sumx + x(i)
        sumy = sumy + y(i)
        sumxy = sumxy + x(i)*y(i)
        sumx2 = sumx2 + x(i)**2
    end do

    den = n*sumx2 - sumx**2
    m = (n*sumxy - sumx*sumy) / den
    b = (sumy*sumx2 - sumx*sumxy) / den

    print *, 'Pendiente (m):', m
    print *, 'Intercepto (b):', b
end program regresion_lineal
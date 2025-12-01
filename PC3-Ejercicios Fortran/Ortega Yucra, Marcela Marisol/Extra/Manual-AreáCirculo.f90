program calcular_area
  ! Calculo del area de un circulo de radio dado
  implicit none
  real :: radio       ! radio del circulo
  real :: area        ! area del circulo
  real, parameter :: PI = 3.141593  ! numero pi

  ! Entrada de datos
  write(*,*) 'Ingrese radio del circulo'
  read(*,*) radio

  ! Calcular area
  area = PI * radio**2

  ! Imprimir resultado
  write(*,*) 'Area = ', area

end program calcular_area
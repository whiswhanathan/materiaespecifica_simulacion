program salida_archivo
use funciones
implicit none

real, parameter               ::  pi = 4.0*atan(1.0)

integer, parameter            ::  num_puntos = 1000
integer, parameter            ::  num_char = 80 

integer                       ::  i, k,k_fac, signo
integer                       ::  n = 30
integer                       ::  unidad_1 = 175

real                          ::  a = - pi
real                          ::  b = pi
real                          ::  delta_x,x_temp,x_temp_2
real, dimension(num_puntos)   ::  x, f_cosx,f_J0,f_J1,f_J0_2

character(num_char)           ::  archivo_salida,archivo_2, archivo_3
character(num_char)           ::  formato_1 = '(a,i0.2,a)'


delta_x = (b-a)/real(num_puntos) ! Cálculo del delta_x

do i = 1, num_puntos
   x(i) = a + i * delta_x        ! Cálculo de la escala
end do

f_cosx = cos(x)                  ! Operación vectorial
f_J0_2 = bessel_j0(x)

f_J0 = bessel_0(n,num_puntos,x)



write(archivo_salida,'(a)') 'archivo_1.dat'
write(*,*) trim(archivo_salida)


open(unit=unidad_1, file=trim(archivo_salida))
do i = 1, num_puntos
   write(unidad_1, *) x(i), f_cosx(i), f_J0(i), f_J0_2(i)
end do
close(unidad_1)

end program salida_archivo
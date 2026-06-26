program graficas
use funciones
implicit none
real, parameter      :: pi = 4.0 * atan(1.0)

integer, parameter   :: numero_puntos = 1000
integer              :: n = 50
integer              :: unidad_1=175
integer, parameter   :: num_char = 80
integer              :: i, k, k_fac, signo
real                 :: a = - pi
real                 :: b = pi
real                 :: delta_x, x_temp, x_temp_2
real, dimension(numero_puntos)   :: x, f_cosx, f_J0, f_J1, f_J0_2

character(num_char)  :: archivo_salida, archivo_2, archivo_3, formato = '(a,i0.2,a)'

delta_x = (b-a)/real(numero_puntos) !calculo delta_x,

do i = 1, numero_puntos
    x(i) = a + i * delta_x
end do

f_cosx = cos(x)
f_J0_2 = bessel_j0(x)
f_J0 = 0.0
f_J0=bessel_0(n, numero_puntos, x)

f_J1 = 0.0
f_J1 = bessel_1(n, numero_puntos, x)

write(archivo_salida,'(a)') 'archivo_1.dat'
write(*,*) factorial(10)
write(*,*) trim(archivo_salida)
write(*,*) f_J0
open(unit=unidad_1, file='archivo_salida.dat', status='unknown', action='readwrite')
do i = 1, numero_puntos
    write(unidad_1,*) x(i), f_cosx(i), f_J0(i), f_J0_2(i), f_J1(i), f_J1_2(i), f_J0(i)-f_J1(i), 
end do
close(unidad_1)


end program graficas
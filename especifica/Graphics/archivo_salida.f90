program graficas
implicit none
real, parameter      :: pi = 4.0 * atan(1.0)

integer, parameter   :: numero_puntos = 1000
integer              :: n = 30
integer              :: unidad_1=175
integer, parameter   :: num_char = 80
integer              :: i, k, k_fac, signo
real                 :: a = - pi
real                 :: b = pi
real                 :: delta_x, x_temp
real, dimension(numero_puntos)   :: x, f_cosx, f_J0, f_J1

character(num_char)  :: archivo_salida, archivo_2, archivo_3, formato = '(a,i0.2,a)'

delta_x = (b-a)/real(numero_puntos) !calculo delta_x,

do i = 1, numero_puntos
    x(i) = a + i * delta_x
end do

f_cosx = cos(x)                      !operacion vectoriala
k_fac = 1
f_J0 =  0.0
signo = -1
x_temp = x(1) * 0.5

f_J0(1) = 1.0
do k = 1,n
 k_fac = k_fac*(k + 1)
 signo = signo*signo
 x_temp = x_temp * x_temp
   f_J0(1) = f_J0(1) + real(signo)*x_temp / (real(k_fac) * real(k_fac))

end do


write(archivo_salida,'(a)') 'archivo_1.dat'
write(*,*) trim(archivo_salida)

open(unit=unidad_1, file='archivo_salida.dat', status='unknown', action='readwrite')
do i = 1, numero_puntos
    write(unidad_1,*) x(i), f_cosx(i)
end do
close(unidad_1)


end program graficas
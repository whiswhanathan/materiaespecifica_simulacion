program salida_archivo

integer              :: n = 7
integer              :: unidad_1=175
integer, parameter   :: num_char = 80
character(num_char)  :: archivo_salida,archivo_2, formato = '(a,i0.2,a)'

write(archivo_salida,*) 'archivo_1.dat'

write(*,*) trim(archivo_salida)

write(archivo_2,'(a,i0.2,a)') 'archivo_',n,'.dat'
write(archivo_2,formato) 'archivo_',n,'.dat'
write(*,*) trim(archivo_2)

open(unit=unidad_1, file='archivo_salida.dat', status='unknown', action='readwrite')

write(unidad_1,*) 'hola'
close(unidad_1)


end program salida_archivo
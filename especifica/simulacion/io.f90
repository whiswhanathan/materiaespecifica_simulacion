module entrada_salida
use parametros, only:dp
implicit none

contains

subroutine informacion(num_particulas, num_intentos, pasos_termal, &
    & phi, delta_t, lado_caja, radio_corte, masa, temperatura, epsilon, &
    & semilla_1, semilla_2, semilla_3, diametro)
implicit none
integer, intent(in)     :: num_particulas, num_intentos, pasos_termal
integer, intent(in)     :: semilla_1, semilla_2, semilla_3
real(dp), intent(in)    :: phi, delta_t, lado_caja, radio_corte, masa, temperatura, epsilon, diametro
integer, parameter      :: num_hora = 8
integer, parameter      :: num_char = 10
integer, dimension(num_hora)    :: hora

write(*,*) 'programa para una simulacion de un liquido Lennard-Jones'
write(*,*)

write(*,*) 'Número de particulas:            ', num_particulas
write(*,*) 'Número de intentos:              ', num_intentos
write(*,*) 'Número de pasos de termalizacion:', pasos_termal
write(*,*) 'Semilla_1:                       ', semilla_1
write(*,*) 'Semilla_2:                       ', semilla_2
write(*,*) 'Semilla_3:                       ', semilla_3
write(*,*) 'Fracción de llenado:             ', phi
write(*,*) 'Tamaño del paso:                 ', delta_t
write(*,*) 'Lado de la caja:                 ', lado_caja
write(*,*) 'Radio de corte:                  ', radio_corte
write(*,*) 'Masa:                            ', masa
write(*,*) 'Temperatura:                     ', temperatura
write(*,*) 'Epsilon:                         ', epsilon
write(*,*) 'Diametro:                        ', diametro
call date_and_time(values = hora)
!usar '(1x,a,5(i0.2,1x,a,1x),i4)'
write(*,*) 'Hora de inicializacion:       ', &
& hora(5),'h', hora(6),'m', hora(7),'s del', hora(3),'|', hora(2),'|', hora(1),'|'
end subroutine informacion



end module entrada_salida
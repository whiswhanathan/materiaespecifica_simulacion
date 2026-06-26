module parametros
implicit none

integer, parameter                  ::  dp = kind(1.0D0)
integer, parameter                  ::  num_char = 100
real(dp), parameter                 ::  pi = 4.0*atan(1.0_dp)


integer, parameter                  ::  num_particulas = 100
integer, parameter                  ::  num_intentos   = 10000
integer, parameter                  ::  pasos_termal   = 50000
integer, parameter                  ::  pasos_medicion = 100000
integer, parameter                  ::  radio_corte_gr_int = 6
integer, parameter                  ::  nr = 1000

real(dp), parameter                 ::  phi = 0.10
real(dp), parameter                 ::  delta_t = 0.0001
real(dp), parameter                 ::  delta_r_max_in = 0.1
real(dp), parameter                 ::  lado_caja = 10.0_dp
real(dp), parameter                 ::  radio_corte = 4.0_dp
real(dp), parameter                 ::  masa =1.0_dp
real(dp), parameter                 ::  temperatura = 1.0_dp
real(dp), parameter                 ::  epsilon = 1.0_dp

character(num_char)                 ::  archivo_energia = 'energia.dat'
character(num_char)                 ::  archivo_energia_termal = 'energia_termalizacion.dat'
character(num_char)                 ::  archivo_gr = 'gr.dat'

integer                             ::  semilla_1 = -1839201
integer                             ::  semilla_2 = -231
integer                             ::  semilla_3 = 12300



end module parametros
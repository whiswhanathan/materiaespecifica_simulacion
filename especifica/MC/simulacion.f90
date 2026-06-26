program simulacion
use parametros
use Ecuyer_random
use inicializacion
use entrada_salida
use fuerza_paso
use estadistica
implicit none

!Parámetros
integer                             ::  delta_j, lado_int, num_t
real(dp)                            ::  delta_x, delta_y, diametro, energia, virial, radio_corte_gr
real(dp), allocatable, dimension(:) ::  cfg_x, cfg_y, vel_x, vel_y, fuerza_x,fuerza_y,gr

real(dp), allocatable, dimension(:,:)::  pos_x,pos_y

!Variables del programa
integer                             ::  i_p,i,j
logical                             ::  empalme
real(dp)                            ::  delta_r_max

!Inicialización de variables
lado_int = int(sqrt(real(num_particulas)))

diametro = 2.0_dp * sqrt(phi/pi)

radio_corte_gr = radio_corte_gr_int * diametro

num_t = int(0.1* pasos_medicion)

call init_seeds(semilla_1, semilla_2, semilla_3)

delta_r_max = delta_r_max_in * diametro

allocate(cfg_x(num_particulas))
allocate(cfg_y(num_particulas))
allocate(vel_x(num_particulas))
allocate(vel_y(num_particulas))
allocate(fuerza_x(num_particulas))
allocate(fuerza_y(num_particulas))
allocate(gr(nr))

allocate(pos_x(num_particulas,num_t))
allocate(pos_y(num_particulas, num_t))


! Información de la simulación

call informacion(num_particulas,num_intentos, pasos_termal,phi,delta_t,&
   &lado_caja,radio_corte,masa,temperatura,epsilon,semilla_1,semilla_2,semilla_3,diametro)

! Colocamos las partículas en la caja

call caja_particulas(cfg_x,cfg_y, num_particulas, num_intentos,diametro, lado_caja)

call inicio_velocidades(vel_x,vel_y, num_particulas,masa,temperatura)

call avance_termalizacion(energia, virial, cfg_x,cfg_y,vel_x,vel_y,fuerza_x,fuerza_y, num_particulas,pasos_termal,num_t,delta_t,&
   &masa,lado_caja, radio_corte, delta_r_max, epsilon,diametro,archivo_energia_termal)

call avance(energia, virial, cfg_x,cfg_y,vel_x,vel_y,fuerza_x,fuerza_y,pos_x,pos_y, num_particulas,pasos_medicion,num_t,delta_t,&
   &masa,lado_caja, radio_corte, delta_r_max, epsilon,diametro,archivo_energia)

call calculo_gr(gr,num_particulas,nr,num_t,lado_caja,radio_corte_gr,pos_x,pos_y,archivo_gr)



deallocate(cfg_x)
deallocate(cfg_y)

deallocate(vel_x)
deallocate(vel_y)

deallocate(fuerza_x)
deallocate(fuerza_y)

deallocate(pos_x)
deallocate(pos_y)

end program simulacion
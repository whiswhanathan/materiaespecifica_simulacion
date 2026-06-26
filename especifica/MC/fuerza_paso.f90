module fuerza_paso
use parametros, only: dp, num_char
use Ecuyer_random
implicit none


contains

subroutine fuerza(energia,virial,fuerza_x,fuerza_y,num_particulas,lado_caja, radio_corte, epsilon,sigma, cfg_x,cfg_y)
implicit none


real(dp), intent(out)                              ::  energia, virial
real(dp), dimension(num_particulas), intent(out)   ::  fuerza_x,fuerza_y


integer, intent(in)                                ::  num_particulas

real(dp), intent(in)                               ::  lado_caja, radio_corte, epsilon, sigma
real(dp), dimension(num_particulas), intent(in)    ::  cfg_x,cfg_y

integer                                            ::  i,j
real(dp)                                           ::  x_i,y_i, lado_inv
real(dp)                                           ::  delta_x,delta_y,r_ij_2,rc_2,sigma_2,sigma_r_2,r_2_inv,temp_u,temp_f,temp

lado_inv = 1.0_dp/lado_caja
rc_2 = radio_corte * radio_corte
sigma_2 = sigma * sigma

fuerza_x = 0.0_dp
fuerza_y = 0.0_dp
energia = 0.0_dp
virial = 0.0_dp

do i=1,num_particulas
   x_i = cfg_x(i)
   y_i = cfg_y(i)
   do j=i+1, num_particulas
      delta_x = x_i - cfg_x(j)
      delta_y = y_i - cfg_y(j)

      delta_x = delta_x - lado_caja * nint(delta_x*lado_inv) 
      delta_y = delta_y - lado_caja * nint(delta_y*lado_inv)

      r_ij_2 = delta_x* delta_x + delta_y *delta_y

      if (r_ij_2 .lt. rc_2) then
         r_2_inv = 1.0_dp/r_ij_2
         sigma_r_2 = sigma_2*r_2_inv
         sigma_r_2 = sigma_r_2 * sigma_r_2 * sigma_r_2
         temp_u = sigma_r_2 *(sigma_r_2 -1.0_dp)
         energia = energia + temp_u

         temp_f = sigma_r_2 *(2.0_dp*sigma_r_2 -1.0_dp)

         virial = virial + temp_f

         temp = temp_f * delta_x * r_2_inv
         fuerza_x(i) = fuerza_x(i)+temp
         fuerza_x(j) = fuerza_x(j)-temp

         temp = temp_f * delta_y * r_2_inv
         fuerza_y(i) = fuerza_y(i)+temp
         fuerza_y(j) = fuerza_y(j)-temp
      end if

   end do
end do

fuerza_x = fuerza_x * 24.0_dp * epsilon
fuerza_y = fuerza_y * 24.0_dp * epsilon

energia = energia * 4.0_dp * epsilon

virial = virial * 4.0_dp * epsilon


end subroutine fuerza

subroutine energia_MC(energia,virial,particula_i,num_particulas,lado_caja, radio_corte, epsilon,sigma, cfg_x,cfg_y)
implicit none


real(dp), intent(out)                              ::  energia, virial

integer, intent(in)                                ::  particula_i, num_particulas

real(dp), intent(in)                               ::  lado_caja, radio_corte, epsilon, sigma
real(dp), dimension(num_particulas), intent(in)    ::  cfg_x,cfg_y
integer                                            ::  i,j
real(dp)                                           ::  x_i,y_i, lado_inv
real(dp)                                           ::  delta_x,delta_y,r_ij_2,rc_2,sigma_2,sigma_r_2,r_2_inv,temp_u,temp,temp_f


lado_inv = 1.0_dp/lado_caja
rc_2 = radio_corte * radio_corte
sigma_2 = sigma * sigma

energia = 0.0_dp
virial = 0.0_dp

i = particula_i

x_i = cfg_x(i)
y_i = cfg_y(i)


do j=1, i-1
   delta_x = x_i - cfg_x(j)
   delta_y = y_i - cfg_y(j)

   delta_x = delta_x - lado_caja * nint(delta_x*lado_inv) 
   delta_y = delta_y - lado_caja * nint(delta_y*lado_inv)

   r_ij_2 = delta_x* delta_x + delta_y *delta_y

   if (r_ij_2 .lt. rc_2) then
      r_2_inv = 1.0_dp/r_ij_2
      sigma_r_2 = sigma_2*r_2_inv
      sigma_r_2 = sigma_r_2 * sigma_r_2 * sigma_r_2
      temp_u = sigma_r_2 *(sigma_r_2 -1.0_dp)
      energia = energia + temp_u

      temp_f = sigma_r_2 *(2.0_dp*sigma_r_2 -1.0_dp)

      virial = virial + temp_f
   end if

end do

do j=i+1, num_particulas
   delta_x = x_i - cfg_x(j)
   delta_y = y_i - cfg_y(j)

   delta_x = delta_x - lado_caja * nint(delta_x*lado_inv) 
   delta_y = delta_y - lado_caja * nint(delta_y*lado_inv)

   r_ij_2 = delta_x* delta_x + delta_y *delta_y

   if (r_ij_2 .lt. rc_2) then
      r_2_inv = 1.0_dp/r_ij_2
      sigma_r_2 = sigma_2*r_2_inv
      sigma_r_2 = sigma_r_2 * sigma_r_2 * sigma_r_2
      temp_u = sigma_r_2 *(sigma_r_2 -1.0_dp)
      energia = energia + temp_u

      temp_f = sigma_r_2 *(2.0_dp*sigma_r_2 -1.0_dp)

      virial = virial + temp_f
   end if

end do

energia = energia * 4.0_dp * epsilon

virial = virial * 4.0_dp * epsilon

end subroutine energia_MC

subroutine paso(energia, virial, cfg_x,cfg_y,vel_x,vel_y,fuerza_x,fuerza_y, num_particulas,delta_t,masa,lado_caja, radio_corte, &
   &epsilon,sigma)
implicit none


real(dp), intent(out)                           :: energia, virial
real(dp), dimension(num_particulas), intent(inout)    :: cfg_x,cfg_y,vel_x,vel_y,fuerza_x,fuerza_y

integer, intent(in)                             ::  num_particulas
real(dp), intent(in)                         ::  delta_t, masa,lado_caja, radio_corte, epsilon,sigma

real(dp)                                  ::  masa_inv

real(dp), dimension(num_particulas)                :: a_0_x, a_0_y

masa_inv = 1.0_dp /masa



a_0_x = fuerza_x* masa_inv
a_0_y = fuerza_y* masa_inv

cfg_x = cfg_x + delta_t * vel_x + 0.5_dp * a_0_x*delta_t* delta_t

cfg_y = cfg_y + delta_t * vel_y + 0.5_dp * a_0_y*delta_t* delta_t

call fuerza(energia,virial,fuerza_x,fuerza_y,num_particulas,lado_caja, radio_corte, epsilon,sigma, cfg_x,cfg_y)

vel_x = vel_x + 0.5_dp * delta_t * (a_0_x + fuerza_x*masa_inv)
vel_y = vel_y + 0.5_dp * delta_t * (a_0_y + fuerza_y*masa_inv)

end subroutine paso

subroutine paso_mc(energia, virial, cfg_x,cfg_y,vel_x,vel_y,fuerza_x,fuerza_y, num_particulas,delta_t,masa,lado_caja, radio_corte, &
   & delta_r_max,epsilon,sigma)
implicit none


real(dp), intent(out)                           :: energia, virial
real(dp), dimension(num_particulas), intent(inout)    :: cfg_x,cfg_y,vel_x,vel_y,fuerza_x,fuerza_y

integer, intent(in)                             ::  num_particulas
real(dp), intent(in)                         ::  delta_t, masa,lado_caja, radio_corte, delta_r_max, epsilon,sigma

integer                                         :: i_azar

real(dp)                                  ::  masa_inv, x_i_temp, y_i_temp, energia_0, energia_1, delta_energia, exp_temp

real(dp), dimension(num_particulas)                :: a_0_x, a_0_y

masa_inv = 1.0_dp /masa

i_azar = nint(taus88()* (num_particulas-1)) +1

x_i_temp = cfg_x(i_azar)
y_i_temp = cfg_y(i_azar)

call energia_MC(energia_0,virial,i_azar,num_particulas,lado_caja, radio_corte, epsilon,sigma, cfg_x,cfg_y)

cfg_x(i_azar) = cfg_x(i_azar) + 2.0_dp*(taus88()-0.5_dp) * delta_r_max
cfg_y(i_azar) = cfg_y(i_azar) + 2.0_dp*(taus88()-0.5_dp) * delta_r_max

call energia_MC(energia_1,virial,i_azar,num_particulas,lado_caja, radio_corte, epsilon,sigma, cfg_x,cfg_y)

delta_energia = energia_0 - energia_1

exp_temp = exp(-delta_energia)

if (taus88().gt.exp_temp) then

cfg_x(i_azar) = x_i_temp
cfg_y(i_azar) = y_i_temp

endif

energia = energia_1


end subroutine paso_mc


subroutine avance_termalizacion(energia, virial, cfg_x,cfg_y,vel_x,vel_y,fuerza_x,fuerza_y, num_particulas,num_pasos,num_t,delta_t,&
   &masa,lado_caja, radio_corte, delta_r_max,epsilon,sigma,archivo_energia)

implicit none


real(dp), intent(out)                              :: energia, virial
real(dp), dimension(num_particulas), intent(inout) :: cfg_x,cfg_y,vel_x,vel_y,fuerza_x,fuerza_y



integer, intent(in)                                ::  num_particulas,num_pasos,num_t
real(dp), intent(in)                               ::  delta_t, masa,lado_caja, radio_corte, delta_r_max, epsilon,sigma

character(num_char), intent(in)                    ::  archivo_energia 

integer, parameter                                 ::  num_hora = 8
integer, parameter                                 ::  delta_conf=10
integer, parameter                                 ::  unidad_ene = 765

integer                                            ::  i,j,pasos_10

integer, dimension(num_hora)                       ::  hora

real(dp)                                           ::  inv_num_part

real(dp), dimension(num_t)                         ::  vector_energia,vector_virial

inv_num_part = 1.0_dp/num_particulas

pasos_10 = int(num_pasos*0.1)
call date_and_time(values = hora)
j=1

vector_energia = 0.0_dp
vector_virial = 0.0_dp
open(unit=unidad_ene, file=archivo_energia, status="replace")
close(unidad_ene)

write(*,'( 1x,a,5(i0.2,1x,a,1x),i4 )') 'Hora de inicio de la termal:', hora(5),'h', hora(6), 'm', hora(7), 's del',&
                                  & hora(3),'/',hora(2),'/',hora(1)

!call fuerza(energia,virial,fuerza_x,fuerza_y,num_particulas,lado_caja, radio_corte, epsilon,sigma, cfg_x,cfg_y)

do i=1,num_pasos
   call paso_mc(energia, virial, cfg_x,cfg_y,vel_x,vel_y,fuerza_x,fuerza_y, num_particulas,delta_t,masa,lado_caja, radio_corte, &
   & delta_r_max,epsilon,sigma)

   if (mod(i,pasos_10).eq.0) then
      call date_and_time(values = hora)
      write(*,*) i, energia* inv_num_part,virial*inv_num_part, &
      &hora(5),'h', hora(6), 'm', hora(7), 's del',hora(3),'/',hora(2),'/',hora(1)


   end if

   if (mod(i,delta_conf).eq.0) then
      vector_energia(j) = energia * inv_num_part
      vector_virial (j) = virial * inv_num_part
      open(unit=unidad_ene, file=archivo_energia, access='append', status='unknown')
      write(unidad_ene,*) j, vector_energia(j), vector_virial(j)
      close(unidad_ene)
      j=j+1
   end if

end do


end subroutine avance_termalizacion

subroutine avance(energia, virial, cfg_x,cfg_y,vel_x,vel_y,fuerza_x,fuerza_y,pos_x,pos_y, num_particulas,num_pasos,num_t,delta_t,&
   &masa,lado_caja, radio_corte, delta_r_max, epsilon,sigma,archivo_energia)

implicit none


real(dp), intent(out)                              :: energia, virial
real(dp), dimension(num_particulas), intent(inout) :: cfg_x,cfg_y,vel_x,vel_y,fuerza_x,fuerza_y

real(dp), dimension(num_particulas,num_t), intent(inout) :: pos_x,pos_y


integer, intent(in)                                ::  num_particulas,num_pasos,num_t
real(dp), intent(in)                               ::  delta_t, masa,lado_caja, radio_corte, delta_r_max, epsilon,sigma

character(num_char), intent(in)                    ::  archivo_energia 

integer, parameter                                 ::  num_hora = 8
integer, parameter                                 ::  delta_conf=10
integer, parameter                                 ::  unidad_ene = 765

integer                                            ::  i,j,pasos_10

integer, dimension(num_hora)                       ::  hora

real(dp)                                           ::  inv_num_part

real(dp), dimension(num_t)                         ::  vector_energia,vector_virial

inv_num_part = 1.0_dp/num_particulas

pasos_10 = int(num_pasos*0.1)
call date_and_time(values = hora)
j=1

vector_energia = 0.0_dp
vector_virial = 0.0_dp
open(unit=unidad_ene, file=archivo_energia, status="replace")
close(unidad_ene)

write(*,'( 1x,a,5(i0.2,1x,a,1x),i4 )') 'Hora de inicio de promedios:', hora(5),'h', hora(6), 'm', hora(7), 's del',&
                                  & hora(3),'/',hora(2),'/',hora(1)

!call fuerza(energia,virial,fuerza_x,fuerza_y,num_particulas,lado_caja, radio_corte, epsilon,sigma, cfg_x,cfg_y)

do i=1,num_pasos
   call paso_mc(energia, virial, cfg_x,cfg_y,vel_x,vel_y,fuerza_x,fuerza_y, num_particulas,delta_t,masa,lado_caja, radio_corte, &
   & delta_r_max,epsilon,sigma)

   if (mod(i,pasos_10).eq.0) then
      call date_and_time(values = hora)
      write(*,*) i, energia* inv_num_part,virial*inv_num_part, &
      &hora(5),'h', hora(6), 'm', hora(7), 's del',hora(3),'/',hora(2),'/',hora(1)


   end if

   if (mod(i,delta_conf).eq.0) then
      pos_x(:,j) = cfg_x
      pos_y(:,j) = cfg_y
      vector_energia(j) = energia * inv_num_part
      vector_virial (j) = virial * inv_num_part
      open(unit=unidad_ene, file=archivo_energia, access='append', status='unknown')
      write(unidad_ene,*) j, vector_energia(j), vector_virial(j)
      close(unidad_ene)
      j=j+1
   end if

end do


end subroutine avance


end module fuerza_paso
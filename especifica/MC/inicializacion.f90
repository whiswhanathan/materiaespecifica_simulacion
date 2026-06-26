module inicializacion
use parametros
use Ecuyer_random
implicit none


contains

subroutine caja_particulas(cfg_x,cfg_y, num_particulas, num_intentos,diametro, lado_caja)

real(dp), dimension(num_particulas), intent(out)   ::  cfg_x,cfg_y

integer, intent(in)                                ::  num_particulas, num_intentos

real(dp), intent(in)                               ::  diametro, lado_caja

integer                                            ::  i,i_p

logical                                            ::  empalme


!delta_x = 1.0
!delta_y = 1.0
!delta_j = 10

! Inicialización cristalina v 1
!do i_p=1, num_particulas
!   i = floor(real(i_p-1)*0.1)
!   j = mod(i_p-1,10)
!   cfg_x(i_p) = i * delta_x
!   cfg_y(i_p) = j * delta_y
!end do

! Inicialización cristalina v 2
! do i = 1, lado_int
!    do j=1, lado_int
!       i_p = (j-1)*delta_j + i
!       cfg_x(i_p) = real(j-1,dp)
!       cfg_y(i_p) = real(i-1,dp)
!    end do
! end do



! Inicialización aleatoria v 1
do i_p=1, num_particulas
   cfg_x(i_p) = lado_caja * (taus88() - 0.5_dp)
   cfg_y(i_p) = lado_caja * (taus88() - 0.5_dp)
end do

!Verificar empalme

call empalmes(empalme,num_particulas, diametro,lado_caja, cfg_x,cfg_y)

write(*,*) '¿Hay empalmes?', empalme

if (empalme) then
   write(*,*) 'Quitando empalmes'
   call remover_empalmes(cfg_x,cfg_y,num_particulas, num_intentos,diametro,lado_caja)
   call empalmes(empalme,num_particulas, diametro,lado_caja, cfg_x,cfg_y)

   write(*,*) '¿Hay empalmes otra vez?', empalme

end if

! do i_p = 1, 10
!    i = int(taus88()*100)
!    write(*,*) 'Partícula', i, 'x:', cfg_x(i), 'y:', cfg_y(i)
! end do

end subroutine



subroutine empalmes(empalme,num_particulas, diametro,lado_caja, cfg_x,cfg_y)
implicit none

logical, intent(out)                            ::  empalme

integer, intent(in)                             ::  num_particulas
real(dp), intent(in)                            ::  lado_caja,diametro

real(dp), dimension(num_particulas), intent(in) ::  cfg_x,cfg_y

integer                                         ::  i, j

real(dp)                                        ::  x_i, y_i, diametro_2
real(dp)                                        ::  delta_x, delta_y,r_ij_2,lado_inv

diametro_2 = diametro * diametro
empalme = .False.
lado_inv = 1.0_dp /lado_caja

ciclo_i: do i = 1, num_particulas
   x_i = cfg_x(i)
   y_i = cfg_y(i)
   do j = i+1, num_particulas
      delta_x = x_i - cfg_x(j)
      delta_y = y_i - cfg_y(j)
      !Condición periódica de la frontera
      delta_x = delta_x - lado_caja * nint(delta_x*lado_inv) 
      delta_y = delta_y - lado_caja * nint(delta_y*lado_inv)
      r_ij_2 = delta_x*delta_x + delta_y* delta_y
      if (r_ij_2 .lt. diametro_2) then
         empalme = .True.
         exit ciclo_i
      end if
   end do
end do ciclo_i


end subroutine empalmes

subroutine remover_empalmes(cfg_x,cfg_y,num_particulas, num_intentos,diametro,lado_caja)
implicit none

integer, intent(in)                                ::  num_particulas, num_intentos
real(dp), intent(in)                               ::  diametro,lado_caja

real(dp), dimension(num_particulas), intent(inout) ::  cfg_x,cfg_y

integer                                            ::  i, j,k,l

real(dp)                                           ::  x_i, y_i, diametro_2
real(dp)                                           ::  delta_x, delta_y,r_ij_2, lado_inv

logical                                            ::  empalme

diametro_2 = diametro * diametro
empalme = .False.
lado_inv = 1.0_dp /lado_caja

ciclo_i: do i = 1, num_particulas
   x_i = cfg_x(i)
   y_i = cfg_y(i)
   do j = i+1, num_particulas
      delta_x = x_i - cfg_x(j)
      delta_y = y_i - cfg_y(j)
      !Condición periódica de la frontera
      delta_x = delta_x - lado_caja * nint(delta_x*lado_inv) 
      delta_y = delta_y - lado_caja * nint(delta_y*lado_inv)

      r_ij_2 = delta_x*delta_x + delta_y* delta_y
      if (r_ij_2 .lt. diametro_2) then
         ciclo_k: do k=1, num_intentos
            cfg_x(j) = lado_caja * (taus88() - 0.5_dp)
            cfg_y(j) = lado_caja * (taus88() - 0.5_dp)
            empalme = .False.
            do l=i, 1, -1
               delta_x = cfg_x(l) - cfg_x(j)
               delta_y = cfg_y(l) - cfg_y(j)
            !Condición periódica de la frontera
               delta_x = delta_x - lado_caja * nint(delta_x*lado_inv) 
               delta_y = delta_y - lado_caja * nint(delta_y*lado_inv)

               r_ij_2 = delta_x*delta_x + delta_y* delta_y
               if (r_ij_2 .lt. diametro_2) then
                  empalme = .True.
                  exit
               end if
            end do
            if (.not.empalme) exit ciclo_k
         end do ciclo_k
         
         
      end if
   end do
end do ciclo_i


end subroutine remover_empalmes


subroutine inicio_velocidades(vel_x,vel_y, num_particulas,masa,temperatura)
implicit none
real(dp), dimension(num_particulas), intent(out)   :: vel_x,vel_y

integer, intent(in)                                ::  num_particulas

real(dp), intent(in)                               ::  masa,temperatura

real(dp)                                           ::  escalamiento,temp

integer                                            ::  i_p

! Inicialización aleatoria v 1
do i_p=1, num_particulas
   vel_x(i_p) = taus88() - 0.5_dp
   vel_y(i_p) = taus88() - 0.5_dp
end do

!Velocidad del centro de masa
temp = sum(vel_x)/num_particulas
vel_x = vel_x - temp

temp = sum(vel_y)/num_particulas
vel_y = vel_y - temp



temp = calculo_temperatura(vel_x,vel_y,num_particulas,masa)

write(*,*) 'Temperatura inicial:', temp

escalamiento = sqrt(temperatura/temp)

vel_x = vel_x * escalamiento
vel_y = vel_y * escalamiento

temp = calculo_temperatura(vel_x,vel_y,num_particulas,masa)

write(*,*)
write(*,*) 'Temperatura escalada:', temp,escalamiento
write(*,*) 'Velocidad x CM:      ', sum(vel_x)/num_particulas
write(*,*) 'Velocidad y CM:      ', sum(vel_y)/num_particulas
write(*,*)

end subroutine inicio_velocidades

function calculo_temperatura(vel_x,vel_y,num_particulas,masa)
implicit none

real(dp), dimension(num_particulas), intent(in)    :: vel_x,vel_y

integer, intent(in)                                ::  num_particulas
real(dp), intent(in)                               ::  masa

integer, parameter                                 ::  dim = 2

real(dp)                                           ::  punto,calculo_temperatura


punto = dot_product(vel_x,vel_x) + dot_product(vel_y,vel_y)
punto = 0.5_dp * masa * punto

calculo_temperatura = 2.0_dp*punto /(num_particulas * dim)

end function calculo_temperatura



end module inicializacion
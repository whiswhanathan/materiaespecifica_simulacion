module estadistica
use parametros, only: dp, pi, num_char
implicit none

contains


subroutine calculo_gr(gr,num_particulas,nr,num_t,lado_caja,radio_corte_gr,pos_x,pos_y,archivo_gr)
implicit none

real(dp), dimension(nr), intent(out)                     ::  gr

integer, intent(in)                                      ::  num_particulas, nr,num_t

real(dp), intent(in)                                     ::  lado_caja, radio_corte_gr
real(dp), dimension(num_particulas,num_t), intent(in)    ::  pos_x,pos_y
character(num_char), intent(in)                          ::  archivo_gr

integer, parameter                                       ::  unidad_gr = 1233

integer                                                  ::  i,j,k,delta_int
real(dp)                                                 ::  x_i,y_i, lado_inv, factor
real(dp)                                                 ::  delta_x,delta_y,r_ij_2,rc_2,sigma_r_2,r_2_inv,temp_u,temp_f,temp
real(dp)                                                 ::  delta_r,r_ij,delta_r_inv,da,r_temp

lado_inv = 1.0_dp/lado_caja
rc_2 = radio_corte_gr * radio_corte_gr


delta_r = radio_corte_gr/nr
delta_r_inv = 1.0_dp/delta_r

gr = 0.0_dp

do k=1, num_t
   do i=1,num_particulas
      x_i = pos_x(i,k)
      y_i = pos_y(i,k)
      do j=i+1, num_particulas
         delta_x = x_i - pos_x(j,k)
         delta_y = y_i - pos_y(j,k)

         delta_x = delta_x - lado_caja * nint(delta_x*lado_inv) 
         delta_y = delta_y - lado_caja * nint(delta_y*lado_inv)

         r_ij_2 = delta_x* delta_x + delta_y *delta_y

         if (r_ij_2 .lt. rc_2) then
            r_ij = sqrt(r_ij_2)
            delta_int = nint(r_ij*delta_r_inv)+ 1
            gr(delta_int) = gr(delta_int) +2.0_dp
         end if

      end do
   end do
end do

do i = 1, nr
   r_temp = i * delta_r
   da = 2.0_dp * pi * r_temp * delta_r
   factor = da * num_particulas* num_t
   gr(i) = gr(i)/factor
end do

open(unit=unidad_gr, file=archivo_gr, status='unknown')

do i = 1, nr 
   write(unidad_gr,*) i * delta_r , gr(i)
end do


close(unidad_gr)

end subroutine calculo_gr

end module estadistica
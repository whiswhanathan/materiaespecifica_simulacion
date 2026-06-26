module funciones
implicit none

contains

function bessel_0(n,num_puntos,x)
implicit none

integer, intent(in)                       ::  n, num_puntos
real, dimension(num_puntos), intent(in)   ::  x

integer                                   ::  i,k, k_fac, signo

real                                      ::  x_temp, x_temp_2
real, dimension(num_puntos)               ::  f_J0, bessel_0


do i = 1, num_puntos
   k_fac = 1
   signo = -1

   x_temp = x(i) * 0.5
   x_temp_2 = x_temp * x_temp
   x_temp = x_temp_2

   f_J0(i) = f_J0(i) +1.0



   do k = 1,n
      k_fac = k_fac* (k)
            
      
      f_J0(i) = f_J0(i) + real(signo)* x_temp/( real(k_fac)* real(k_fac)) 
      
      x_temp = x_temp * x_temp_2
      signo = signo * signo
   end do 

end do


bessel_0 = f_J0


end function bessel_0

end module funciones
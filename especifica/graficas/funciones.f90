module funciones
implicit none

contains

function bessel_0(n, numero_puntos, x)
implicit none

integer, intent(in)                             :: n, numero_puntos
real, dimension(numero_puntos), intent(in)   :: x

integer                                         :: i, k, k_fac, signo
real                                            :: x_temp, x_temp_2, sumando
real, dimension(numero_puntos)               :: f_J0, bessel_0
do i=1, numero_puntos
    k_fac = 1
    signo = -1
    x_temp = x(i) * 0.5
    x_temp_2 = x_temp * x_temp
    x_temp = x_temp_2
    sumando = 1.0
    f_J0(i) = f_J0(i) + 1
        do k = 1,n
         sumando = sumando * signo * x_temp_2 / (k*k)
         k_fac = k_fac*k
         f_J0(i) = f_J0(i) + real(signo)*x_temp / (real(k_fac) * real(k_fac))
         !x_temp = x_temp * x_temp_2
         !signo = signo * signo
        end do
end do

bessel_0 = f_J0
end function bessel_0

function bessel_1(n, numero_puntos, x)
implicit none

integer, intent(in)                             :: n, numero_puntos
real, dimension(numero_puntos), intent(in)   :: x

integer                                         :: i, k, k_fac, signo
real                                            :: x_temp, x_temp_2
real, dimension(numero_puntos)                  :: f_J1, bessel_1
f_J1 = 0.0
do i=1, numero_puntos
    k_fac = 1
    signo = -1
    x_temp = x(i) * 0.5
    x_temp_2 = x_temp * x_temp
    sumando = x_temp
    f_J1(i) = f_J1(i) + x_temp
    do k = 1,n
        sumando = sumando * real(signo) * x_temp_2 / real(k) * real(k+1)
        k_fac = (k_fac) * (k)
        f_J1(i) = f_J1(i) + real(signo)*x_temp/(real(k_fac)*real(k_fac*(k+1)))
        x_temp = x_temp * x_temp_2
        signo = signo * signo 
    end do
end do

bessel_1 = f_J1
end function bessel_1

recursive function factorial(n) result(fac)
implicit none

integer, intent(in)                                      ::n
integer                                                  ::fac

if (n .eq. 0) then
    fac = 1
else
    fac = n * factorial(n-1)
end if

end function

function bessel_1fac(n, numero_puntos, x)
implicit none

integer, intent(in)                             :: n, numero_puntos
real, dimension(numero_puntos), intent(in)   :: x

integer                                         :: i, k, signo
real                                            :: x_temp, x_temp_2
real, dimension(numero_puntos)               :: f_J1fac, bessel_1fac
do i=1, numero_puntos
    signo = -1
    x_temp = x(i) * 0.5
end do

bessel_1fac = f_J1fac
end function bessel_1fac

end module funciones
program suma
implicit none

integer		::  i, n
real		::  s

n = 100
s = 0.0
do i = 2, n
s = s + i*i
end do

write(*,*)s 
end program suma

program vectores
implicit none

integer		::  i, n, j
real		::  s, p
real, allocatable, dimension(:) ::  v, r
real, allocatable, dimension(:,:) ::  m


n = 100

allocate(v(n))
allocate(m(n,n))
allocate(r(n))


v = 0.0
m = 0.0

r = 0.0
s = 0.0

do i = 1, n
	m(i,i) = 1.0
end do

do i = 1, n
	s = s + i*i
	v(i) = s
end do

!do i = 1, n, 10
!	write(*,*) "componente",i, "resultado",v(i), m(i,i)
!end do

do i = 1, n
	p = 0.0
	do j = 1, n
		p = p + m(i,j)*v(j)
	end do
	r(i) = p
	write(*,*) "componente",i, "resultado",r(i)
end do


deallocate(v)
deallocate(m)
deallocate(r)
end program vectores

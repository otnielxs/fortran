module hamiltonian_module
        implicit none 
contains
        subroutine build_d2(n,h,D2)

                integer, intent(in) :: n
                real(8), intent(in) :: h
                real(8), intent(out) :: D2(n,n)

                integer :: i

                D2 = 0.0d0

                do i = 1,n

                        D2(i,i) = -2.0d0

                        if (i > 1) then
                                D2(i,i-1) = 1.0d0
                        end if

                        if (i < n) then
                                D2(i,i+1) = 1.0d0
                        end if
                end do

                D2 = D2/(h*h)
         end subroutine build_d2
end module hamiltonian_module 

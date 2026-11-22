program main
        use constants
        use hamiltonian_module

        implicit none

        integer :: n
        real(8) :: h
        real(8), allocatable :: D2(:,:)

        n = 100

        h = pi/(n+1)

        allocate(D2(n,n))

        call build_d2(n,h,D2)

        print*, "Elemen pertama"

        print*, D2(1,1)

        print*, D2(1,2)

        deallocate(D2)
end program main

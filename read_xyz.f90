program read_xyz

    use atom_module

    implicit none

    integer :: natoms
    integer :: i

    character(len=100) :: comment

    type(atom), allocatable :: atoms(:)

    open(unit=10,file="MoS2.xyz",status="old")

    read(10,*) natoms

    read(10,'(A)') comment

    allocate(atoms(natoms))

    do i = 1,natoms

        read(10,*) &
        atoms(i)%symbol, &
        atoms(i)%x, &
        atoms(i)%y, &
        atoms(i)%z

    end do

    close(10)

    print *
    print *, "Comment:"
    print *, trim(comment)

    print *
    print *, "Number of atoms =", natoms

    print *
    print *, "Atomic coordinates"
    do i = 1,natoms

        call print_atom(atoms(i))

    end do

    print *, "Distance between atom 1 and 2 =", distance(atoms(1),atoms(2))
    deallocate(atoms)

end program read_xyz

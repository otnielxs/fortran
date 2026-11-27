program atom_type

    implicit none

    type :: atom

        character(len=2) :: symbol

        real(8) :: x
        real(8) :: y
        real(8) :: z

    end type atom

    type(atom) :: Mo

    Mo%symbol = "Mo"

    Mo%x = 0.0d0
    Mo%y = 0.0d0
    Mo%z = 3.1d0

    print *, Mo%symbol
    print *, Mo%x
    print *, Mo%y
    print *, Mo%z

end program atom_type

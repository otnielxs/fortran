program main

    use atom_module

    implicit none

    type(atom) :: Mo

    Mo%symbol = "Mo"

    Mo%x = 0.0d0
    Mo%y = 0.0d0
    Mo%z = 3.1d0

    call print_atom(Mo)

end program main

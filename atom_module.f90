module atom_module

    implicit none

    type :: atom

        character(len=2) :: symbol

        real(8) :: x
        real(8) :: y
        real(8) :: z

    end type atom

contains

    subroutine print_atom(a)

        type(atom), intent(in) :: a

        print *, a%symbol, a%x, a%y, a%z

    end subroutine print_atom

real(8) function distance(a,b)

    type(atom), intent(in) :: a
    type(atom), intent(in) :: b

    distance = sqrt( &
        (a%x-b%x)**2 + &
        (a%y-b%y)**2 + &
        (a%z-b%z)**2 )

end function distance
end module atom_module

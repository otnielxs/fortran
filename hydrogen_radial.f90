program hydrogen_radial

    implicit none

    integer, parameter :: n = 2700 ! result is -13.665964367785332, find between 2700 to 3000

    integer :: i
    integer :: info
    integer :: lwork

    real(8) :: rmin
    real(8) :: rmax

    real(8) :: h
    real(8) :: norm

    real(8), allocatable :: r(:)

    real(8), allocatable :: D2(:,:)
    real(8), allocatable :: Ham(:,:)

    real(8), allocatable :: eig(:)
    real(8), allocatable :: work(:)

    external dsyev

    rmin = 0.01d0
    rmax = 30.0d0

    h = (rmax-rmin)/(n-1)

    allocate(r(n))
    allocate(D2(n,n))
    allocate(Ham(n,n))
    allocate(eig(n))
    allocate(work(3*n))

    !
    ! radial grid
    !

    do i=1,n

        r(i)=rmin+(i-1)*h

    end do

    !
    ! second derivative matrix
    !

    D2=0.0d0

    do i=1,n

        D2(i,i)=-2.0d0

        if(i>1) then
            D2(i,i-1)=1.0d0
        end if

        if(i<n) then
            D2(i,i+1)=1.0d0
        end if

    end do

    D2=D2/(h*h)

    !
    ! Hamiltonian
    !

    Ham=-0.5d0*D2

    do i=1,n

        Ham(i,i)=Ham(i,i)-1.0d0/r(i)

    end do

    !
    ! diagonalization
    !

    lwork=3*n

    call dsyev( &
        'V', &
        'U', &
        n, &
        Ham, &
        n, &
        eig, &
        work, &
        lwork, &
        info )

    if(info /= 0) then

        print *, "LAPACK error =", info
        stop

    end if

    print *
    print *, "Lowest Eigenvalues (Hartree)"
    print *

    do i=1,5

        print '(I3,2X,F14.8)', i, eig(i)

    end do

    print *
    print *, "Ground State Energy"
    print *, eig(1), " Hartree"

    print *, eig(1)*27.2114d0, " eV"

    !
    ! normalize ground state
    !

    norm = sqrt(sum(Ham(:,1)**2)*h)

    Ham(:,1)=Ham(:,1)/norm

    open(unit=10,file="hydrogen_ground.dat",status="replace")

    do i=1,n

        write(10,*) r(i), Ham(i,1)

    end do

    close(10)

    print *
    print *, "Saved: hydrogen_ground.dat"

end program hydrogen_radial

program double_well

    implicit none

    integer, parameter :: n = 300

    integer :: i
    integer :: j

    integer :: info
    integer :: lwork

    real(8) :: xmin
    real(8) :: xmax

    real(8) :: h
    real(8) :: norm

    real(8), allocatable :: D2(:,:)
    real(8), allocatable :: Ham(:,:)

    real(8), allocatable :: eig(:)
    real(8), allocatable :: work(:)

    real(8), allocatable :: x(:)

    external dsyev

    xmin = -20.0d0
    xmax =  20.0d0

    h = (xmax-xmin)/(n-1)

    allocate(D2(n,n))
    allocate(Ham(n,n))
    allocate(eig(n))
    allocate(work(3*n))
    allocate(x(n))

    !
    ! Grid
    !

    do i = 1,n
        x(i) = xmin + (i-1)*h
    end do

    !
    ! Second derivative matrix
    !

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

    !
    ! Hamiltonian
    !

    Ham = -0.5d0*D2

    !
    ! Double-well potential
    !

    do i = 1,n

        Ham(i,i) = Ham(i,i) + potential(x(i))

    end do

    !
    ! Diagonalization
    !

    lwork = 3*n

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

    if (info /= 0) then
        print *, "LAPACK error =", info
        stop
    end if

    print *
    print *, "Lowest 10 Eigenvalues"
    print *

    do i = 1,10
        print '(I3,2X,F14.8)', i, eig(i)
    end do

    !
    ! Normalize first three eigenvectors
    !

    do j = 1,3

        norm = sqrt(sum(Ham(:,j)**2)*h)

        Ham(:,j) = Ham(:,j)/norm

    end do

    !
    ! Save wavefunctions
    !

    open(unit=10,file="coloumb_like.dat",status="replace")

    write(10,'(A)') '# x psi0 psi1 psi2'

    do i = 1,n

        write(10,*) &
        x(i), &
        Ham(i,1), &
        Ham(i,2), &
        Ham(i,3)

    end do

    close(10)

    !
    ! Save potential
    !

    open(unit=20,file="coloumb_like_potential.dat",status="replace")

    do i = 1,n

        write(20,*) x(i), potential(x(i))

    end do

    close(20)

    print *
    print *, "Files generated:"
    print *, "coloumb_like.dat"
    print *, "coloumb_like_potential.dat"

contains

    real(8) function potential(x)

        implicit none

        real(8), intent(in) :: x

        real(8), parameter :: eps = 0.1d0

        potential = -1.0d0/sqrt(x*x + eps)

    end function potential

end program double_well

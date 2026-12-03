program harmonic_oscillator_qm

    implicit none

    integer, parameter :: n = 800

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

    xmin = -8.0d0
    xmax =  8.0d0

    h = (xmax-xmin)/(n-1)

    allocate(D2(n,n))
    allocate(Ham(n,n))
    allocate(eig(n))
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
    ! V(x) = 0.5*x^2
    !

    do i = 1,n

        Ham(i,i) = Ham(i,i) + 0.5d0*x(i)**2

    end do

    !
    ! LAPACK
    !

    lwork = 3*n

    allocate(work(lwork))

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
    print *, "First five eigenvalues"
    print *

    do i = 1,5

        print '(I3,2X,F12.6)', i-1, eig(i)

    end do

    print *
    print *, "Exact values"
    print *

    do i = 0,4

        print '(I3,2X,F12.6)', i, dble(i)+0.5d0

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

    open(unit=10,file="ho_wavefunctions.dat",status="replace")

    write(10,'(A)') '# x psi0 psi1 psi2'

    do i = 1,n

        write(10,*) &
        x(i), &
        Ham(i,1), &
        Ham(i,2), &
        Ham(i,3)

    end do

    close(10)

    print *
    print *, "Wavefunctions saved:"
    print *, "ho_wavefunctions.dat"

end program harmonic_oscillator_qm

program mini_scf

    implicit none

    integer :: iter

    real(8) :: rho
    real(8) :: rho_new

    real(8) :: V

    real(8) :: error

    real(8) :: tol

    rho = 1.0d0

    tol = 1.0d-6

    print *
    print *, "Mini SCF"
    print *

    do iter = 1,100

        V = sqrt(rho)

        rho_new = 1.0d0/(1.0d0 + V)

        error = abs(rho_new-rho)

        print '(I3,3F15.8)', &
        iter, rho, rho_new, error

        if (error < tol) exit

        rho = rho_new  !or mixing like rho = 0.7d0*rho + 0.3d0*rho_new

    end do

    print *
    print *, "Converged density =", rho_new
    print *, "Iterations         =", iter

end program mini_scf

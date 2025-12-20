MODULE System_of_equations
    implicit none
    contains 
    function LU_factorization(coef_mat, RHS) result(sol_vect)
        double precision, dimension(:,:), allocatable :: coef_mat, RHS, sol_vect, L, U
        integer :: m, n, i, j, k
        double precision :: sum 

        ! ---------------------------------------------------------------
        ! Variable declaration
        ! m, n - variables for matrix dimensions
        ! i, j, k - iterative variable
        ! coef_mat -  coefficient matrix for system of equations
        ! RHS - RHS vector for system of equations
        ! sol_vect - result of LU factorization
        ! sum - dummy variable used for summations
        ! ---------------------------------------------------------------

        m = SIZE(coef_mat, DIM=1) 
        n = SIZE(coef_mat, DIM=2)

        allocate(L(1:m, 1:n))
        allocate(U(1:m, 1:n))

        do i = 1, m 
            do j = 1, n 
                L(i,j) = 0.0 
                U(i,j) = 0.0 
                if (i == j) then 
                    L(i,j) = 1.0 
                end if
                if (i == 1) then 
                    U(i,j) = coef_mat(i,j)
                end if
                if (j == 1) then 
                    L(i,j) = coef_mat(i,j) / U(j,j)
                end if 
            end do
        end do

        do i = 2, m
            do j = 1, i-1
                sum = 0.0 
                do k = 1, j-1
                    sum = sum + L(i,k) * U(k,j)
                end do
                L(i,j) = (coef_mat(i,j) - sum) / U(j,j)
            end do

            do j = 1, m 
                if (i <= j) then 
                    sum = 0.0 
                    do k = 1, i-1
                        sum = sum + L(i,k) * U(k,j) 
                    end do
                    U(i,j) = coef_mat(i,j) - sum
                end if
            end do
        end do

        print *, "U "
        do i = 1, m 
            print *, U(i, :)
        end do

        print *, "  "

        print *, "L "
        do i = 1, m 
            print *, L(i, :)
        end do

        allocate(sol_vect(1:m, 1:1))
    end function
end MODULE System_of_equations
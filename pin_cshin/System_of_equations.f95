MODULE System_of_equations
    implicit none
    contains 
    function LU_factorization(coef_mat, RHS) result(sol_vect)
        double precision, dimension(:,:), allocatable :: coef_mat, RHS, sol_vect, L, U, y
        integer :: m, n, i, j, k
        double precision :: sum 

        ! ---------------------------------------------------------------
        ! Variable declaration
        ! m, n - variables for matrix dimensions
        ! i, j, k - iterative variable
        ! coef_mat -  coefficient matrix for system of equations
        ! RHS - RHS vector for system of equations
        ! y - intermidiate solution vector
        ! sol_vect - result of LU factorization
        ! sum - dummy variable used for summations
        ! ---------------------------------------------------------------

        m = SIZE(coef_mat, DIM=1) 
        n = SIZE(coef_mat, DIM=2)

        allocate(L(1:m, 1:n))
        allocate(U(1:m, 1:n))

        ! Doolittle Algorithm for LU decomposition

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

        allocate(y(1:m, 1:1))
        allocate(sol_vect(1:m, 1:1))

        ! forward substitution
        do i = 1, m 
            if (i==1) then 
                y(1,1) = RHS(1,1) / L(1,1)
            end if

            if (i > 1) then 
                sum = 0.0 
                do j = 1, i-1
                    sum = sum + L(i,j) * y(j,1)
                end do
                y(i,1) = (RHS(i,1) - sum) / L(i,i)
            end if
        end do

        ! backward substitution
        do i = m, 1, -1 
            if (i < m) then 
                sum = 0.0 
                do j = i+1, m 
                    sum = sum + U(i,j) * sol_vect(j,1)
                end do
                sol_vect(i,1) = (y(i,1) - sum) / U(i,i) 
            end if

            if (i==m) then 
                sol_vect(m,1) = y(i,1) / U(i,i)
            end if
        end do

    end function
end MODULE System_of_equations
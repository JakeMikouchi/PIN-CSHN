MODULE System_of_equations
    USE :: matrix_ops
    implicit none
    contains 
    subroutine read_SOE(supportfile_name, correctness, m, n, coef_mat, RHS)
        integer :: m, n, stat, i, j
        double precision, dimension(:,:), allocatable, intent(out) :: coef_mat, RHS
        character(len=100), intent(in) :: supportfile_name
        character(len=100) :: inline
        logical, intent(out)  :: correctness

        ! ---------------------------------------------------------------
        ! Variable declaration
        ! supportfile_name - holds the name of additional files needed for the calculation
        ! m, n - variables for matrix dimensions
        ! coef_mat -  coefficient matrix for system of equations
        ! RHS - RHS vector for system of equations
        ! inline - string variable used to hold lines when reading input file
        ! correctness - logical used to determine if input file is formatted correctly
        ! stat - interger variable used to describe if the code was successful in reading a file
        ! i, j - iterative variable
        ! ---------------------------------------------------------------

        open(1, file=supportfile_name, status='old')
        correctness = .true.

        read(1, '(A)', iostat=stat) inline
        if (stat == 0) then
            read(inline, *) m, n
        end if
        if (m < 2 .or. n < 2) then
            print *, "matrix columns and rows must be of size 2 or greater "
            correctness = .false.
        end if
        
        read(1, '(A)', iostat=stat) inline

        allocate(coef_mat(1:m, 1:n))

        do i = 1, m
            read(1, '(A)', iostat=stat) inline
            if (stat == 0) then
                read(inline, *) (coef_mat(i, j), j = 1, n)
            end if
        end do

        allocate(RHS(1:m, 1:1))

        read(1, '(A)', iostat=stat) inline

        do i = 1, m 
            read(1, '(A)', iostat=stat) inline
            if (stat == 0) then
                read(inline, *) RHS(i, 1)
            end if
        end do     

    end subroutine

    function LUP_factorization(coef_mat, RHS) result(sol_vect)
        double precision, dimension(:,:), allocatable :: coef_mat, RHS, sol_vect, L, U, y, P
        integer :: m, n, i, j, k, o
        double precision :: sum, coef_mat_max

        ! ---------------------------------------------------------------
        ! Variable declaration
        ! m, n - variables for matrix dimensions
        ! i, j, k, o - iterative variable
        ! coef_mat -  coefficient matrix for system of equations
        ! RHS - RHS vector for system of equations
        ! y - intermidiate solution vector
        ! sol_vect - result of LU factorization
        ! sum - dummy variable used for summations
        ! coef_mat_max - maximum value in a column of the coef_mat
        ! P - pivoting matrix
        ! ---------------------------------------------------------------

        m = SIZE(coef_mat, DIM=1) 
        n = SIZE(coef_mat, DIM=2)

        ! construct pivoting matrix

        allocate(P(1:m, 1:n))

        do i = 1, m 
            do j = 1, n
                if (i==j) then
                    P(i,j) = 1.0 
                end if
                if (i/=j) then 
                    P(i,j) = 0.0
                end if
            end do
        end do

        do j = 1, m 
            coef_mat_max = 0.0 
            do i = j, m 
                if (ABS(coef_mat(i,j)) > coef_mat_max) then 
                    coef_mat_max = coef_mat(i,j)
                    k = i
                end if
            end do

            do o = j, m 
                sum = P(j,o)
                P(j,o) = P(k,o)
                P(k,o) = sum               
            end do
        end do

        coef_mat = matrix_mult(P, coef_mat)
        RHS = matrix_mult(P, RHS)

        ! Doolittle Algorithm for LU decomposition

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
module matrix_ops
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


    function matrix_mult(A, B) result(C)
        integer :: m, n, x, y, i, j, k
        double precision, intent(in), dimension(:,:) :: A, B 
        double precision, dimension(:,:), allocatable :: C
        double precision :: sum
        ! ---------------------------------------------------------------
        ! Variable declaration
        ! m, n, x, y - variables for matrix dimensions
        ! i, j, k - iterative variable
        ! sum - variable used for summations
        ! C - result of matrix multiplication
        ! ---------------------------------------------------------------

        m = SIZE(A, DIM=1) 
        n = SIZE(A, DIM=2)
        x = SIZE(B, DIM=1)
        y = SIZE(B, DIM=2)

        if (n /= x) then
            print *, "cannot multiply matrices of dimensions ", m, " x ", n, " and ", x, " x ", y
            stop 1
        end if
        
        allocate(C(1:m, 1:y))

        do i = 1, m 
            do j = 1, y  
                sum = 0.0 
                do k = 1,n
                    sum = sum + A(i, k) * B(k, j)
                end do
                C(i,j) = sum
            end do
        end do

    end function 
end module matrix_ops
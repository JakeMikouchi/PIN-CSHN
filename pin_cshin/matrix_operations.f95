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

    
end module matrix_ops
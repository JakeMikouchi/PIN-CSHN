module matrix_ops
    implicit none
    contains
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
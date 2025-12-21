module output_writer
    implicit none
    
    contains
    subroutine SOE_out(calc_type, coef_mat, RHS, sol_vect)
        double precision, dimension(:,:) :: coef_mat, RHS, sol_vect
        integer :: calc_type, i , m , n, io, stat
        logical :: file_exists
        ! ---------------------------------------------------------------
        ! Variable declaration
        ! calc_type - informs calc_type on which calculation to perform 
        ! m, n - variables for matrix dimensions
        ! i - iterative variable
        ! coef_mat -  coefficient matrix for system of equations
        ! RHS - RHS vector for system of equations
        ! sol_vect - result of LU factorization
        ! file_exists - logical used to describe if an output file by the name that is given already exists
        ! stat - interger variable used to describe if the code was successful in reading a file
        ! io - integer used when deleting old output files
        ! ---------------------------------------------------------------

        m = SIZE(coef_mat, DIM=1) 
        n = SIZE(coef_mat, DIM=2)

        ! delete old output files
        inquire(file="PIN_CSHN.out", exist=file_exists)
        if (file_exists) then
            open(file="PIN_CSHN.out", newunit=io, iostat=stat)
            if (stat == 0) close(io, status="delete")
        end if

        ! Write to output file
        open(2, file="PIN_CSHN.out", status="new")
        write(2, *) "PIN CSHN calculation complete!     "
        write(2, *) "+++++++++++++++++++++++++++++++++++++"
        write(2, *)
        if (calc_type == 1) then
            write(2, *) "Solution type:  ", "LUP factorization"
            write(2, *) "   "
        else if (calc_type == 2) then
            write(2, *) "Solution type:  ", "Point jacobi  "
            write(2, *) "   "
        else if (calc_type == 3) then
            write(2, *) "Solution type:  ", "Gauss - Seidel "
            write(2, *) "   "
        else if (calc_type == 4) then
            !write(2, *) "Solution type:  ", "Successive over - relaxation with weight:", SOR_weight
            write(2, *) "   "
        end if

        write(2, *) "Inquiry:  "
        write(2, *) "   "
        do i = 1, m 
            write(2, *) "|", coef_mat(i,:), "| x_i", "|   =   |", RHS(i,1), "|"
        end do
        write(2, *) "   "
        write(2, "(a19, i2, a4, i2)") " Coefficient Matrix dimesions:  ", m, " x ", n
        write(2, *) "   "
        write(2, *) "   "
        write(2, *) "Solution x = ", "[", sol_vect, "]"
        write(2, *) "   "

        close(2)
    end subroutine
    
end module output_writer
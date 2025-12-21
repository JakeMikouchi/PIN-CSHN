program control_room
    USE :: input_parser
    USE :: System_of_equations
    USE :: matrix_ops
    USE :: output_writer
    implicit none
    character(len=100) :: infile_name, outfile_name, supportfile_name
    logical :: correctness
    integer :: calc_type
    integer :: m, n 
    double precision, dimension(:,:), allocatable :: coef_mat, RHS, sol_vect
        

    ! ---------------------------------------------------------------
    ! Variable declaration
    ! infile_name, outfile_name - holds the name of the input and output files
    ! supportfile_name - holds the name of additional files needed for the calculation
    ! correctness - logical used to determine if input file is formatted correctly
    ! calc_type - informs calc_type on which calculation to perform 
    ! m, n - variables for matrix dimensions
    ! coef_mat -  coefficient matrix for system of equations
    ! RHS - RHS vector for system of equations
    ! sol_vect -  solution vector for system of equations
    ! ---------------------------------------------------------------

    print *, "Enter input file name: "
    read *, infile_name

    call read_input_file(infile_name, outfile_name, supportfile_name, correctness, calc_type)

    if (.not. correctness) then 
        print *, "code exited due to input errors"
        stop 1
    end if 


    if (calc_type == 1) then 
        call read_SOE(supportfile_name, correctness, m, n, coef_mat, RHS)

        if (.not. correctness) then 
            print *, "code exited due to input errors"
            stop 1
        end if 
    end if

    if (calc_type == 1) then 
        sol_vect = LUP_factorization(coef_mat, RHS)
    end if

    if (calc_type == 1) then 
        call SOE_out(calc_type, coef_mat, RHS, sol_vect)
    end if

    
end program control_room
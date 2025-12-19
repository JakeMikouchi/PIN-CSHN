program control_room
    USE :: input_parser
    implicit none
    character(len=100) :: infile_name, outfile_name, supportfile_name
    logical :: correctness
    integer :: calc_type

    ! ---------------------------------------------------------------
    ! Variable declaration
    ! infile_name, outfile_name - holds the name of the input and output files
    ! supportfile_name - holds the name of additional files needed for the calculation
    ! correctness - logical used to determine if input file is formatted correctly
    ! calc_type - informs calc_type on which calculation to perform 
    ! ---------------------------------------------------------------

    print *, "Enter input file name: "
    read *, infile_name

    call read_input_file(infile_name, outfile_name, supportfile_name, correctness, calc_type)

    if (.not. correctness) then 
        print *, "code exited due to input errors"
        stop 1
    end if 

    print *, supportfile_name
end program control_room
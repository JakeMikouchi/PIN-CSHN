MODULE input_parser
    implicit none
    contains 
    subroutine read_input_file(infile_name, outfile_name, supportfile_name, correctness, calc_type)
        character(len=100), intent(in) :: infile_name
        character(len=100), intent(out) :: outfile_name, supportfile_name
        character(len=100) :: inline
        logical, intent(out) :: correctness
        integer :: stat
        integer, intent(out) ::  calc_type

        ! ---------------------------------------------------------------
        ! Variable declaration
        ! outfile_name - holds the name of theoutput files
        ! inline - string variable used to hold lines when reading input file
        ! correctness - logical used to determine if input file is formatted correctly
        ! stat - interger variable used to describe if the code was successful in reading a file
        ! ---------------------------------------------------------------

        open(1, file=infile_name, status='old')
        correctness = .true.

        read(1, '(A)', iostat=stat) inline
        if (stat == 0) then
            read(inline, *) outfile_name
        end if 


        read(1, '(A)', iostat=stat) inline
        if (stat == 0) then
            read(inline, *) calc_type
        end if 

        read(1, '(A)', iostat=stat) inline
        if (stat == 0) then
            read(inline, *) supportfile_name
        end if 


        !  check correctness 
        if (calc_type <= 0 .or. calc_type > 1) then 
            print *, "invalid calculation type"
            correctness = .false.
        end if 
    
    end subroutine 
end MODULE
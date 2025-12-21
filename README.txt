Jake Mikouchi 
12/19/2025

"Practice In Nuclear based Computational Strategies, Heuristics, and Numerics" or PIN CSHN (pronounced pin cushion) 
is a personal project to practice coding numerical algorithms and to develope a better understanding of computational 
methods commonly used in the realm of nuclear engineering. There is no utimate goal of this project and its main 
purpose is to help me lean new things about numerical methods.

How to compile:
gfortran -c .\input_parser.f95
gfortran -c .\matrix_operations.f95
gfortran -c .\System_of_equations.f95
gfortran -c .\output_writer.f95

gfortran -o PIN_CSHN .\control_room.f95 .\input_parser.o .\matrix_operations.o .\System_of_equations.o .\output_writer.o

The capabilities of PIN CSHN are as follows:
1. solving system of equations using LUP factorization 


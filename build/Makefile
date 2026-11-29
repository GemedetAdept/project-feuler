build := gfortran
filename := proj_feuler
src := ../$(filename).f90\
		../mod_solve.f90\
		../utils/mod_math_utils.f90\
		../utils/mod_array_utils.f90\
		../utils/mod_string_utils.f90
debug_flags := -Og\
			-Wall\
			-Wextra\
			-Wconversion\
			-fcheck=all\
			-g\
			-fbacktrace\
			-pedantic\
			-o
prod_flags := -O3\
			-fimplicit-none\
			-g\
			-o

prod:
	$(build) $(prod_flags) $(filename) ${src}
	cls
	./$(filename)

debug:
	$(build) $(debug_flags) $(filename) ${src}
	./$(filename)
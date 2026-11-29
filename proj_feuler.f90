! ┌────────────────────────────────────────┐ ┌──────────────────────┐
! │Project Feuler - github.com/GemedetAdept│ │Solved:     0002/1020 │
! ├────────────────────────────────────────┤ │Last Solve: 2026-11-27│
! │Fortran 90 programs written to solve    │ ╘══════════════════════╛
! │the problems on Project Euler, found    │                         
! │here: projecteuler.net                  │                         
! ╘════════════════════════════════════════╛                         

PROGRAM proj_feuler
    USE solve
    USE math_utils
    USE array_utils
    IMPLICIT NONE
    INTEGER :: n, i
    INTEGER, ALLOCATABLE :: factors(:)

    WRITE(*,"(/,A26,/)") "Project Feuler - 0002/1020"
    CALL solve_0001()
    CALL solve_0002()
    
    n = 127
    factors = get_prime_factors(n)
    WRITE(*,"(I0)") (factors(i), i=1,SIZE(factors))
END PROGRAM proj_feuler
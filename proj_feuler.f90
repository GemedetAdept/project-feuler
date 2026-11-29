! ┌────────────────────────────────────────┐ ┌──────────────────────┐
! │Project Feuler - github.com/GemedetAdept│ │Solved:     0003/1020 │
! ├────────────────────────────────────────┤ │Last Solve: 2026-11-29│
! │Fortran 90 programs written to solve    │ ╘══════════════════════╛
! │the problems on Project Euler, found    │                         
! │here: projecteuler.net                  │                         
! ╘════════════════════════════════════════╛                         

PROGRAM proj_feuler
    USE solve
    USE math_utils
    USE array_utils
    IMPLICIT NONE
    INTEGER :: n
    CHARACTER(LEN=:), ALLOCATABLE :: n_char

    WRITE(*,"(/,A26,/)") "Project Feuler - 0003/1020"
    CALL solve_0001()
    CALL solve_0002()
    CALL solve_0003()

    ALLOCATE(CHARACTER(LEN=5) :: n_char)

    n = 69420
    n_char = CHAR(n)
    WRITE(*,*) CHAR(n)

    WRITE(*,"(A5, A5, I0, A7)") n_char, " has ", LEN(n_char), " digits"
END PROGRAM proj_feuler
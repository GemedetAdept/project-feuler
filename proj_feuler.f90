! ┌────────────────────────────────────────┐ ┌──────────────────────┐
! │Project Feuler - github.com/GemedetAdept│ │Solved:     0004/1020 │
! ├────────────────────────────────────────┤ │Last Solve: 2026-12-01│
! │Fortran 90 programs written to solve    │ ╘══════════════════════╛
! │the problems on Project Euler, found    │                         
! │here: projecteuler.net                  │                         
! ╘════════════════════════════════════════╛                         

PROGRAM proj_feuler
    USE solve
    USE math_utils
    USE array_utils
    USE string_utils
    USE io_utils
    USE time_utils
    IMPLICIT NONE

    INTEGER, DIMENSION(8) :: clock
    CALL DATE_AND_TIME(VALUES=clock)

    WRITE(*,"(/,A32,/)") "== Project Feuler - 0004/1020 =="
    CALL solve_0001()
    CALL solve_0002()
    CALL solve_0003()
    CALL solve_0004()

    ! NOTE: The I32 prime factors function has been updated for this problem, but the other versions need updating too
    CALL solve_0005()

    ! CALL dev()
CONTAINS
SUBROUTINE dev()
IMPLICIT NONE
END SUBROUTINE dev
    
END PROGRAM proj_feuler
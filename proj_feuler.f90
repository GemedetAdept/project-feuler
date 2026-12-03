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

    CALL dev()
CONTAINS
SUBROUTINE dev()
IMPLICIT NONE
    INTEGER, PARAMETER :: I32 = selected_int_kind(32)
    INTEGER(KIND=I32) :: i, n
    INTEGER(KIND=I32), ALLOCATABLE :: factors(:)
    LOGICAL :: output

    n = 2079
    factors = fill_range(7, 16)

    DO i=720720, 0, -1
    output = check_has_factors(i, factors)

    IF (output .EQV. .TRUE.) WRITE(*,*) i, output
    END DO
END SUBROUTINE dev
    
END PROGRAM proj_feuler
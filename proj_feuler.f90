! ┌────────────────────────────────────────┐ ┌──────────────────────┐
! │Project Feuler - github.com/GemedetAdept│ │Solved:     0010/1024 │
! ├────────────────────────────────────────┤ │Last Solve: 2026-12-25│
! │Fortran 90 programs written to solve    │ ╘══════════════════════╛
! │the problems on Project Euler, found    │                         
! │here: projecteuler.net                  │                         
! ╘════════════════════════════════════════╛                         

PROGRAM proj_feuler
    USE test
    USE solve
    USE math_utils
    USE array_utils
    USE string_utils
    USE io_utils
    USE time_utils
    IMPLICIT NONE

    INTEGER, PARAMETER :: I128 = selected_int_kind(32)
    INTEGER(KIND=I128) :: out
    INTEGER, DIMENSION(8) :: clock
    CALL DATE_AND_TIME(VALUES=clock)

    WRITE(*,"(/,A32,/)") "== Project Feuler - 0010/1024 =="
    CALL solve_0001(out)
    CALL solve_0002(out)
    CALL solve_0003(out)
    CALL solve_0004(out)
    CALL solve_0005(out)
    CALL solve_0006(out)
    CALL solve_0007(out)
    CALL solve_0008(out)
    CALL solve_0009(out)
    CALL solve_0010(out)
    CALL solve_0011()

    CALL dev()
CONTAINS
SUBROUTINE dev()
IMPLICIT NONE

END SUBROUTINE dev
END PROGRAM proj_feuler
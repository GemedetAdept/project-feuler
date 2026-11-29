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
    USE string_utils
    IMPLICIT NONE
    INTEGER, PARAMETER :: I32 = selected_int_kind(32)
    INTEGER(KIND=I32) :: n_i32

    WRITE(*,"(/,A26,/)") "Project Feuler - 0003/1020"
    CALL solve_0001()
    CALL solve_0002()
    CALL solve_0003()

END PROGRAM proj_feuler
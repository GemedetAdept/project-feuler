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
    USE io_utils
    IMPLICIT NONE

    WRITE(*,"(/,A26,/)") "Project Feuler - 0003/1020"
    CALL solve_0001()
    CALL solve_0002()
    CALL solve_0003()
    ! CALL solve_0004()

    CALL dev()
CONTAINS

SUBROUTINE dev()
IMPLICIT NONE

WRITE(*,*) is_palindromic_i(13534)

END SUBROUTINE dev
    
END PROGRAM proj_feuler
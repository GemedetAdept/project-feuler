! ┌────────────────────────────────────────┐ ┌──────────────────────┐
! │Project Feuler - github.com/GemedetAdept│ │Solved:     0007/1024 │
! ├────────────────────────────────────────┤ │Last Solve: 2026-12-24│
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

! NOTE: The I32 prime factors function has been updated for problem #0005, but the other versions need updating too
    WRITE(*,"(/,A32,/)") "== Project Feuler - 0004/1020 =="
    CALL solve_0001()
    CALL solve_0002()
    CALL solve_0003()
    CALL solve_0004()
    ! CALL solve_0005()
    CALL solve_0006()
    CALL solve_0007()
    CALL solve_0008()

    CALL dev()
CONTAINS
SUBROUTINE dev()
IMPLICIT NONE
    ! INTEGER, PARAMETER :: I32 = selected_int_kind(32)
    ! INTEGER(KIND=I32) :: i, min, max

    ! This ratio approaches and reaches 0.75 for some reason
    ! WRITE(*,"(I0, A3, I0, A3, F0.3)") sum2, " / ", sum1, " = ", (REAL(sum2)/REAL(sum1))
END SUBROUTINE dev
END PROGRAM proj_feuler
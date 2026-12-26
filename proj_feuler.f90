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

! Note: The check() subroutines are part of the test module which is not included in the repo because it contains problem solutions

    WRITE(*,"(/,A32,/)") "== Project Feuler - 0010/1024 =="
    CALL solve_0001(out)
        CALL check(out, 1)
    CALL solve_0002(out)
        CALL check(out, 2)
    CALL solve_0003(out)
        CALL check(out, 3)
    CALL solve_0004(out)
        CALL check(out, 4)
    CALL solve_0005(out)
        CALL check(out, 5)
    CALL solve_0006(out)
        CALL check(out, 6)
    CALL solve_0007(out)
        CALL check(out, 7)
    CALL solve_0008(out)
        CALL check(out, 8)
    CALL solve_0009(out)
        CALL check(out, 9)
    CALL solve_0010(out)
        CALL check(out, 10)

    CALL dev()
CONTAINS
SUBROUTINE dev()
IMPLICIT NONE
    ! INTEGER, PARAMETER :: I32 = selected_int_kind(8)
    ! INTEGER, PARAMETER :: I128 = selected_int_kind(32)

    ! Prints out current datetime, non-ISO 8601
    ! WRITE(*,*) FDATE()

    ! INTEGER(KIND=I32) :: out_i
    ! INTEGER(KIND=I128) :: out_i128
END SUBROUTINE dev
END PROGRAM proj_feuler
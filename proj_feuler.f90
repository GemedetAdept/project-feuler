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

! NOTE: The I128 prime factors function has been updated for problem #0005, but the other versions need updating too
    WRITE(*,"(/,A32,/)") "== Project Feuler - 0007/1024 =="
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
    INTEGER, PARAMETER :: I32 = selected_int_kind(8)
    INTEGER, PARAMETER :: I128 = selected_int_kind(32)
    INTEGER(KIND=I32) :: out_i
    INTEGER(KIND=I128) :: out_i128
    CHARACTER(LEN=:), ALLOCATABLE :: in_i
    CHARACTER(LEN=:), ALLOCATABLE :: in_i128

    in_i = "2147483647" ! (2^31)-1
    in_i128 = "170141183460469231731687303715884105727" ! (2^127)-1

    out_i = str_to_i32(in_i, 0)
    out_i128 = str_to_i128(in_i128, 0_i128)

    WRITE(*,*) int_to_str(out_i)
    WRITE(*,*) int_to_str(out_i128)
    WRITE(*,"(I10)") out_i
    WRITE(*,"(I39)") out_i128
END SUBROUTINE dev
END PROGRAM proj_feuler
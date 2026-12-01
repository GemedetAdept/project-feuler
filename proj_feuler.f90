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
    CALL solve_0004()

    CALL dev()
CONTAINS
SUBROUTINE dev()
IMPLICIT NONE
    INTEGER, ALLOCATABLE :: arr(:,:)
    CHARACTER(LEN=:), ALLOCATABLE :: filename
    INTEGER :: i=1, j=1

    ALLOCATE(arr(10,10))

    DO WHILE (i .LE. 10)
        DO WHILE (j .LE. 10)
            arr(i,j) = i*j
            WRITE(*, FMT='(I0.3, A1)', ADVANCE="no") (i*j), " "
        j = j+1
        END DO

        WRITE(*,'(/)')
        j = 1
    
    i = i+1
    END DO

    filename = "output.txt"
    CALL arr2d_to_file_i(arr, filename)
END SUBROUTINE dev

END PROGRAM proj_feuler
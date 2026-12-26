MODULE time_utils
    IMPLICIT NONE
    PUBLIC :: print_elapsed

CONTAINS
    SUBROUTINE print_elapsed(start)
    IMPLICIT NONE
        INTEGER, DIMENSION(8) :: start
        INTEGER, DIMENSION(8) :: end
        CHARACTER(LEN=32) :: out

        CALL DATE_AND_TIME(VALUES=end)

        WRITE(out, "(A10, I0.2, A1, I0.3, A2)") "Runtime : ", ABS(end(7)-start(7)), ".", ABS((end(8)-start(8))), " s"

        WRITE(*,"(A4, A18)") "", out
        WRITE(*,*) ""
    END SUBROUTINE print_elapsed
END MODULE time_utils
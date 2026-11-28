MODULE solve
    IMPLICIT NONE
    PUBLIC :: solve_0001
CONTAINS
    ! Problem 1: Multiples of 3 or 5
    SUBROUTINE solve_0001()
        IMPLICIT NONE
        INTEGER :: i
        INTEGER :: max = 1000
        INTEGER :: sum = 0

        DO i=1, max-1
            IF (MOD(i,3) .EQ. 0 .OR. MOD(i,5) .EQ. 0) THEN
                sum = sum + i
            END IF
        END DO

        WRITE(*,"(A30)") "Problem 1: Multiples of 3 or 5"
        WRITE(*,"(A11,I0,/)") "Solution = ", sum
    END SUBROUTINE solve_0001 
END MODULE solve
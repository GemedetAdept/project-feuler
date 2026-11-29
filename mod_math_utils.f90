MODULE math_utils
    IMPLICIT NONE
    ! PUBLIC ::
CONTAINS
    FUNCTION is_prime(n) RESULT(out)
        INTEGER :: n
        LOGICAL :: out
        INTEGER :: i

        i = 2
        out = .FALSE.

        IF (n .LE. 1) RETURN
        DO WHILE (i**2 .LE. n)
            IF (MOD(n,i) .EQ. 0) RETURN
            i = i+1
        END DO

        out = .TRUE.
        RETURN
    END FUNCTION is_prime
END MODULE math_utils
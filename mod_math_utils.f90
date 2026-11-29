MODULE math_utils
    USE array_utils
    IMPLICIT NONE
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

    FUNCTION get_prime_factors(n) RESULT(out)
        INTEGER :: n
        INTEGER, ALLOCATABLE :: out(:)
        INTEGER :: k, max, val

        ALLOCATE(out(1))
        out(1) = 0

        IF (n .LE. 1) RETURN
        IF (n .EQ. 2 .OR. n .EQ. 4) THEN
            out(1) = 2
            RETURN
        ELSE IF (n .EQ. 3) THEN
            out(1) = 3
            RETURN
        END IF

        k=1
        max = NINT(REAL(n)/6)
        DO WHILE (k .LE. max)
        IF (is_prime((6*k)+1) .OR. is_prime((6*k)-1)) THEN

            val = (6*k)-1
            IF (MOD(n,val) .EQ. 0) CALL arr_append(out, val)

            val = (6*k)+1
            IF (MOD(n,val) .EQ. 0) CALL arr_append(out, val)
        END IF

        k = k+1
        END DO

        CALL arr_trim_lead(out, 1)
        RETURN 
    END FUNCTION get_prime_factors
END MODULE math_utils
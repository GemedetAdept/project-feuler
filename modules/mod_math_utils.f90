MODULE math_utils
    USE array_utils
    IMPLICIT NONE
    PUBLIC :: is_prime, get_prime_factors, get_nth_digit

    INTERFACE is_prime
        PROCEDURE is_prime_i, is_prime_i32
    END INTERFACE is_prime

    INTERFACE get_prime_factors
        PROCEDURE get_prime_factors_i, get_prime_factors_i32
    END INTERFACE get_prime_factors

    INTERFACE get_nth_digit
        PROCEDURE get_nth_digit_i
    END INTERFACE get_nth_digit

CONTAINS
    FUNCTION is_prime_i(n) RESULT(out)
    IMPLICIT NONE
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
    END FUNCTION is_prime_i
    FUNCTION is_prime_i32(n) RESULT(out)
    IMPLICIT NONE
        INTEGER, PARAMETER :: I32 = selected_int_kind(32)
        INTEGER(KIND=I32) :: n
        LOGICAL(KIND=I32) :: out
        INTEGER(KIND=I32) :: i

        i = 2
        out = .FALSE.

        IF (n .LE. 1) RETURN
        DO WHILE (i**2 .LE. n)
            IF (MOD(n,i) .EQ. 0) RETURN
            i = i+1
        END DO

        out = .TRUE.
        RETURN
    END FUNCTION is_prime_i32

    FUNCTION get_prime_factors_i(n) RESULT(out)
    IMPLICIT NONE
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
            val = (6*k)-1
            IF (is_prime(val)) THEN
                IF (MOD(n,val) .EQ. 0) CALL arr_append(out, val)
            END IF

            val = (6*k)+1
            IF (is_prime(val)) THEN
                IF (MOD(n,val) .EQ. 0) CALL arr_append(out, val)
            END IF

            k = k+1
        END DO

        CALL arr_trim_lead(out, 1)
        RETURN 
    END FUNCTION get_prime_factors_i

    FUNCTION get_prime_factors_i32(n) RESULT(out)
    IMPLICIT NONE
        INTEGER, PARAMETER :: I32 = selected_int_kind(32)
        INTEGER(KIND=I32) :: n
        INTEGER(KIND=I32), ALLOCATABLE :: out(:)
        INTEGER(KIND=I32) :: k, val

        ALLOCATE(out(1))
        out(1) = 0_i32

        IF (n .LE. 1) RETURN
        IF (n .EQ. 2 .OR. n .EQ. 4) THEN
            out(1) = 2_i32
            RETURN
        ELSE IF (n .EQ. 3) THEN
            out(1) = 3_i32
            RETURN
        END IF

        DO WHILE (k .LE. n/6)
            IF (MOD(k,2) .EQ. 0) CONTINUE

            val = (6*k)-1
            IF (is_prime(val) .AND. MOD(n,val) .EQ. 0) THEN
                CALL arr_append(out, val)
                WRITE(*,"(A14, I0)") "Prime factor: ", val
            END IF

            val = (6*k)+1
            IF (is_prime(val) .AND. MOD(n,val) .EQ. 0) THEN
                CALL arr_append(out, val)
                WRITE(*,"(A14, I0)") "Prime factor: ", val
            END IF

            k = k+1
        END DO

        CALL arr_trim_lead(out, 1_i32)
        RETURN 
    END FUNCTION get_prime_factors_i32

    FUNCTION get_nth_digit_i(x, n) RESULT(out)
    IMPLICIT NONE
        INTEGER :: x
        INTEGER :: n
        INTEGER :: out

        ! TODO : out of bounds check

        out = INT(MOD(x, 10**n) / 10**(n-1))
        RETURN
    END FUNCTION get_nth_digit_i
END MODULE math_utils
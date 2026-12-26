MODULE math_utils
    USE array_utils
    IMPLICIT NONE
    PUBLIC :: is_prime, get_prime_factors, get_nth_prime, get_nth_digit, check_has_factors, get_factors, get_factor_pairs, &
                square, square_sum

    INTERFACE is_prime
        PROCEDURE is_prime_i, is_prime_i128
    END INTERFACE is_prime

    INTERFACE get_prime_factors
        PROCEDURE get_prime_factors_i32, get_prime_factors_i128
    END INTERFACE get_prime_factors

    INTERFACE get_nth_prime
        PROCEDURE get_nth_prime_i, get_nth_prime_i128
    END INTERFACE

    INTERFACE get_nth_digit
        PROCEDURE get_nth_digit_i
    END INTERFACE get_nth_digit

    INTERFACE check_has_factors
        PROCEDURE check_has_factors_i, check_has_factors_i128
    END INTERFACE check_has_factors

    INTERFACE get_factors
        PROCEDURE get_factors_i, get_factors_i128
    END INTERFACE get_factors

    INTERFACE get_factor_pairs
        PROCEDURE get_factor_pairs_i, get_factor_pairs_i128
    END INTERFACE get_factor_pairs

    INTERFACE square
        PROCEDURE square_i32, square_i128
    END INTERFACE square

    INTERFACE square_sum
        PROCEDURE square_sum_i32, square_sum_i128
    END INTERFACE square_sum
CONTAINS
! == Primes ==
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

    FUNCTION is_prime_i128(n) RESULT(out)
        IMPLICIT NONE
        INTEGER, PARAMETER :: I128 = selected_int_kind(32)
        INTEGER(KIND=I128) :: i
        INTEGER(KIND=I128) :: n
        LOGICAL(KIND=I128) :: out

        i = 2
        out = .FALSE.

        IF (n .LE. 1) RETURN
        DO WHILE (i**2 .LE. n)
            IF (MOD(n,i) .EQ. 0) RETURN
            i = i+1
        END DO

        out = .TRUE.
        RETURN
    END FUNCTION is_prime_i128

    FUNCTION get_nth_prime_i(n) RESULT(out)
    IMPLICIT NONE
        INTEGER :: n
        INTEGER :: out
        INTEGER :: i, k

        IF (n .EQ. 1) THEN
            out = 2
            RETURN
        END IF

        k = 1
        i = 1
        DO WHILE (k .LT. n)
            i = i+2
            IF (is_prime_i(i)) k = k+1
        END DO

        out = i
        RETURN
    END FUNCTION get_nth_prime_i

    FUNCTION get_nth_prime_i128(n) RESULT(out)
    IMPLICIT NONE
        INTEGER, PARAMETER :: I128 = selected_int_kind(32)
        INTEGER(KIND=I128) :: n
        INTEGER(KIND=I128) :: out
        INTEGER(KIND=I128) :: i, k

        IF (n .EQ. 1_i128) THEN
            out = 2_i128
            RETURN
        END IF

        k = 1_i128
        i = 1_i128
        DO WHILE (k .LT. n)
            i = i+2_i128
            IF (is_prime_i128(i)) k = k+1_i128
        END DO

        out = i
        RETURN
    END FUNCTION get_nth_prime_i128
! == Factors and Divisors ==
    FUNCTION get_prime_factors_i32(n) RESULT(out)
        IMPLICIT NONE
        INTEGER :: n
        INTEGER :: k, max, val
        INTEGER, ALLOCATABLE :: out(:)

        ALLOCATE(out(0))

        IF (is_prime(n)) THEN
            CALL arr_append(out, n)
            RETURN
        END IF

        IF (MOD(n, 2) .EQ. 0) CALL arr_append(out, 2)
        IF (MOD(n, 3) .EQ. 0) CALL arr_append(out, 3)

        k = 1
        max = (n/6)
        DO WHILE (k .LE. max)

            val = (6*k)-1
            IF (is_prime(val) .AND. MOD(n,val) .EQ. 0) THEN
                IF (.NOT. is_in_arr(val, out)) CALL arr_append(out, val)
            END IF

            val = (6*k)+1
            IF (is_prime(val) .AND. MOD(n,val) .EQ. 0) THEN
                IF (.NOT. is_in_arr(val, out)) CALL arr_append(out, val)
            END IF

            k = k+1
        END DO

        RETURN 
    END FUNCTION get_prime_factors_i32

    FUNCTION get_prime_factors_i128(n) RESULT(out)
        IMPLICIT NONE
        INTEGER, PARAMETER :: I128 = selected_int_kind(32)
        INTEGER(KIND=I128) :: n
        INTEGER(KIND=I128) :: k, max, val
        INTEGER(KIND=I128), ALLOCATABLE :: out(:)

        ALLOCATE(out(0))

        IF (is_prime(n)) THEN
            CALL arr_append(out, n)
            RETURN
        END IF

        IF (MOD(n, 2_i128) .EQ. 0) CALL arr_append(out, 2_i128)
        IF (MOD(n, 3_i128) .EQ. 0) CALL arr_append(out, 3_i128)

        k = 1_i128
        max = (n/6_i128)
        DO WHILE (k .LE. max)

            val = (6*k)-1
            IF (is_prime(val) .AND. MOD(n,val) .EQ. 0) THEN
                IF (.NOT. is_in_arr(val, out)) CALL arr_append(out, val)
            END IF

            val = (6*k)+1
            IF (is_prime(val) .AND. MOD(n,val) .EQ. 0) THEN
                IF (.NOT. is_in_arr(val, out)) CALL arr_append(out, val)
            END IF

            k = k+1
        END DO

        RETURN 
    END FUNCTION get_prime_factors_i128

    FUNCTION check_has_factors_i(n, factors) RESULT(out_bool)
        IMPLICIT NONE
        INTEGER :: i
        INTEGER :: n
        INTEGER, ALLOCATABLE :: factors(:)
        LOGICAL :: out_bool

        out_bool = .TRUE.
        DO i=1, SIZE(factors)
            IF (MOD(n, factors(i)) .NE. 0) THEN
                out_bool = .FALSE.
                RETURN
            END IF
        END DO

        RETURN
    END FUNCTION check_has_factors_i

    FUNCTION check_has_factors_i128(n_i128, factors) RESULT(out_bool)
        IMPLICIT NONE
        INTEGER, PARAMETER :: I128 = selected_int_kind(32)
        INTEGER :: i
        INTEGER(KIND=I128) :: n_i128
        INTEGER(KIND=I128), ALLOCATABLE :: factors(:)
        LOGICAL :: out_bool

        out_bool = .TRUE.
        DO i=1, SIZE(factors)
            IF (MOD(n_i128, factors(i)) .NE. 0) THEN
                out_bool = .FALSE.
                RETURN
            END IF
        END DO

        RETURN
    END FUNCTION check_has_factors_i128

    FUNCTION get_factors_i(n) RESULT(out_arr)
        IMPLICIT NONE
        INTEGER :: i
        INTEGER :: n
        INTEGER, ALLOCATABLE :: out_arr(:)
        REAL :: sqrt_n

        sqrt_n = SQRT(REAL(n))

        ALLOCATE(out_arr(0))
        DO i=1, INT(sqrt_n)+1
            IF (MOD(n, i) .EQ. 0) THEN
                CALL arr_append(out_arr, i)
            END IF
        END DO

        RETURN
    END FUNCTION get_factors_i

    FUNCTION get_factors_i128(n) RESULT(out_arr)
        IMPLICIT NONE
        INTEGER, PARAMETER :: I128 = selected_int_kind(32)
        INTEGER(KIND=I128) :: i
        INTEGER(KIND=I128) :: n
        INTEGER(KIND=I128), ALLOCATABLE :: out_arr(:)
        REAL :: sqrt_n

        sqrt_n = SQRT(REAL(n))

        ALLOCATE(out_arr(0))
        DO i=1, INT(sqrt_n)+1
            IF (MOD(n, i) .EQ. 0) THEN
                CALL arr_append(out_arr, i)
            END IF
        END DO

        RETURN
    END FUNCTION get_factors_i128

    FUNCTION get_factor_pairs_i(n) RESULT(out_arr)
        IMPLICIT NONE
        INTEGER :: i
        INTEGER :: n
        INTEGER, ALLOCATABLE :: out_arr(:), pair_arr(:)
        REAL :: sqrt_n

        sqrt_n = SQRT(REAL(n))

        ALLOCATE(out_arr(0))
        DO i=1, INT(sqrt_n)

            IF (MOD(n, i) .EQ. 0) THEN
                CALL arr_append(out_arr, i)
                CALL arr_append(pair_arr, (n/i))
            END IF
        END DO

        CALL arr_reverse_i(pair_arr)
        CALL arr_append(out_arr, pair_arr)
        RETURN
    END FUNCTION get_factor_pairs_i

    FUNCTION get_factor_pairs_i128(n) RESULT(out_arr)
        IMPLICIT NONE
        INTEGER, PARAMETER :: I128 = selected_int_kind(32)
        INTEGER(KIND=I128) :: i
        INTEGER(KIND=I128) :: n
        INTEGER(KIND=I128), ALLOCATABLE :: out_arr(:), pair_arr(:)
        REAL :: sqrt_n

        sqrt_n = SQRT(REAL(n))

        ALLOCATE(out_arr(0))
        DO i=1, INT(sqrt_n)
            IF (MOD(n, i) .EQ. 0) THEN
                CALL arr_append(out_arr, i)
                CALL arr_append(pair_arr, (n/i))
            END IF
        END DO

        CALL arr_reverse(pair_arr)
        CALL arr_append(out_arr, pair_arr)
        RETURN
    END FUNCTION get_factor_pairs_i128
    
! == Iterated Binary Operations ==
    ELEMENTAL FUNCTION square_i32(n) RESULT(out)
        IMPLICIT NONE
        INTEGER, INTENT(IN) :: n
        INTEGER :: out

        out = n**2
    END FUNCTION square_i32

    ELEMENTAL FUNCTION square_i128(n) RESULT(out)
        IMPLICIT NONE
        INTEGER, PARAMETER :: I128 = selected_int_kind(32)
        INTEGER(KIND=I128), INTENT(IN) :: n
        INTEGER(KIND=I128) :: out

        out = n**2
        RETURN
    END FUNCTION square_i128

    FUNCTION square_sum_i32(arr_i32) RESULT(out)
        IMPLICIT NONE
        INTEGER, ALLOCATABLE :: arr_i32(:)
        INTEGER :: out

        out = SUM(square_i32(arr_i32))
        RETURN
    END FUNCTION square_sum_i32

    FUNCTION square_sum_i128(arr_i128) RESULT(out)
        IMPLICIT NONE
        INTEGER, PARAMETER :: I128 = selected_int_kind(32)
        INTEGER(KIND=I128), ALLOCATABLE :: arr_i128(:)
        INTEGER(KIND=I128) :: out

        out = SUM(square_i128(arr_i128))
        RETURN
    END FUNCTION square_sum_i128
! == General / Misc. ==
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
MODULE string_utils
    USE math_utils
    IMPLICIT NONE
    PUBLIC :: int_len, is_palindromic, &
        arr_to_str, str_to_arr, str_to_int

    INTERFACE int_len
        PROCEDURE int_len_i, int_len_i128
    END INTERFACE

    INTERFACE str_to_int
        PROCEDURE str_to_i32, str_to_i128
    END INTERFACE str_to_int

    INTERFACE int_to_str
        PROCEDURE i32_to_str, i128_to_str
    END INTERFACE int_to_str

    INTERFACE is_palindromic
        PROCEDURE is_palindromic_i
    END INTERFACE is_palindromic

    INTERFACE str_to_arr
        PROCEDURE str_to_str_arr, str_to_2d_i32
    END INTERFACE str_to_arr
CONTAINS
    FUNCTION int_len_i(n_i) RESULT(out)
        IMPLICIT NONE
        INTEGER :: n_i
        INTEGER :: out

        out = INT(LOG10(REAL(n_i))) + 1
        RETURN
    END FUNCTION int_len_i

    FUNCTION int_len_i128(n_i128) RESULT(out)
        IMPLICIT NONE
        INTEGER, PARAMETER :: I128 = selected_int_kind(32)
        INTEGER(KIND=I128) :: n_i128
        INTEGER :: out

        out = INT(LOG10(REAL(n_i128))) + 1
        RETURN
    END FUNCTION

    FUNCTION arr_to_str(arr) RESULT(out)
        IMPLICIT NONE
        CHARACTER(LEN=1), ALLOCATABLE :: arr(:)
        CHARACTER(LEN=:), ALLOCATABLE :: out
        INTEGER :: i, arr_len

        arr_len = SIZE(arr)
        ALLOCATE(CHARACTER(LEN=arr_len) :: out)
        
        DO i=1, arr_len
            out(i:i) = arr(i)
        END DO

        RETURN
    END FUNCTION arr_to_str

    FUNCTION str_to_str_arr(str) RESULT(out)
        IMPLICIT NONE
        CHARACTER(LEN=:), ALLOCATABLE :: str
        CHARACTER(LEN=1), ALLOCATABLE :: out(:)
        INTEGER :: i, str_len

        str_len = LEN(str)
        ALLOCATE(out(str_len))

        DO i=1, str_len
            out(i) = str(i:i)
        END DO

        RETURN
    END FUNCTION str_to_str_arr

    FUNCTION str_to_i32(str, kind_i32) RESULT(out)
        IMPLICIT NONE
        INTEGER, PARAMETER :: I32 = selected_int_kind(8)

        CHARACTER(LEN=:), ALLOCATABLE :: str
        INTEGER(KIND=I32) :: kind_i32
        INTEGER(KIND=I32) :: out

        READ(str, "(I10)") out
        IF (KIND(kind_i32) .EQ. KIND(out)) THEN
            RETURN
        ELSE
            out = -1
            RETURN
        END IF
    END FUNCTION str_to_i32

    FUNCTION str_to_i128(str, kind_i128) RESULT(out)
        IMPLICIT NONE
        INTEGER, PARAMETER :: I128 = selected_int_kind(32)

        CHARACTER(LEN=:), ALLOCATABLE :: str
        INTEGER(KIND=I128) :: kind_i128
        INTEGER(KIND=I128) :: out

        READ(str, "(I39)") out
        IF (KIND(kind_i128) .EQ. KIND(out)) THEN
            RETURN
        ELSE
            out = -1_i128
            RETURN
        END IF
    END FUNCTION str_to_i128

    FUNCTION i32_to_str(in_i32) RESULT(out)
        IMPLICIT NONE

        INTEGER :: in_i32, i_len
        CHARACTER(LEN=:), ALLOCATABLE :: out

        i_len = int_len_i(in_i32)
        ALLOCATE(CHARACTER(LEN=i_len) :: out)

        WRITE(out, "(I0)") in_i32

        RETURN
    END FUNCTION i32_to_str

    FUNCTION i128_to_str(in_i128) RESULT(out)
        IMPLICIT NONE
        INTEGER, PARAMETER :: I128 = selected_int_kind(32)

        INTEGER(KIND=I128) :: in_i128, i_len
        CHARACTER(LEN=:), ALLOCATABLE :: out

        i_len = int_len_i128(in_i128)
        ALLOCATE(CHARACTER(LEN=i_len) :: out)

        WRITE(out, "(I0)") in_i128

        RETURN
    END FUNCTION i128_to_str

    FUNCTION is_palindromic_i(n) RESULT(out)
        IMPLICIT NONE
        INTEGER :: i, j
        INTEGER :: n
        LOGICAL :: out
        INTEGER :: n_len, n_mid

        out = .FALSE.
        n_len = int_len(n)
        n_mid = INT(n_len/2)
        
        j = n_len
        DO i=1, n_mid
            IF (get_nth_digit(n, i) .EQ. get_nth_digit(n, j)) THEN
                out = .TRUE.
            ELSE
                out = .FALSE.
                RETURN
            END IF

            j = j-1
        END DO

        RETURN
    END FUNCTION is_palindromic_i

    FUNCTION str_to_2d_i32(str, x, y, delim) RESULT(out)
    IMPLICIT NONE
        INTEGER :: i
        INTEGER :: x, y
        CHARACTER(LEN=:), ALLOCATABLE :: str
        CHARACTER(LEN=:), ALLOCATABLE :: buffer
        CHARACTER(LEN=1) :: delim, char
        INTEGER, ALLOCATABLE :: str_i(:), out(:,:)

        buffer = ""
        DO i=1, LEN(str)+1
            char = str(i:i)

            IF (char .EQ. delim) THEN
                CALL arr_append(str_i, str_to_int(buffer, i))
                buffer = ""

                CYCLE
            END IF

            buffer = buffer//char
        END DO
        
        IF (str(:1) .NE. delim) THEN
            CALL arr_append(str_i, str_to_int(buffer, i))
        END IF

        ALLOCATE(out(x,y))
        out = RESHAPE(str_i, SHAPE(out))
        RETURN
    END FUNCTION str_to_2d_i32
END MODULE string_utils
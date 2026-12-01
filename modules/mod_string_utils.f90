MODULE string_utils
    IMPLICIT NONE
    INTERFACE int_len
        PROCEDURE int_len_i, int_len_i32
    END INTERFACE
CONTAINS
    FUNCTION int_len_i(n_i) RESULT(out)
    IMPLICIT NONE
        INTEGER :: n_i
        INTEGER :: out

        out = INT(LOG10(REAL(n_i))) + 1
        RETURN
    END FUNCTION int_len_i
    FUNCTION int_len_i32(n_i32) RESULT(out)
    IMPLICIT NONE
        INTEGER, PARAMETER :: I32 = selected_int_kind(32)
        INTEGER(KIND=I32) :: n_i32
        INTEGER :: out

        out = INT(LOG10(REAL(n_i32))) + 1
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

    FUNCTION str_to_arr(str) RESULT(out)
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
    END FUNCTION str_to_arr
END MODULE string_utils
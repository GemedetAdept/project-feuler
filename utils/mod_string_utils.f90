MODULE string_utils
    IMPLICIT NONE
    INTERFACE get_int_len
        PROCEDURE int_len, int_len_i32
    END INTERFACE
CONTAINS
    FUNCTION int_len(n) RESULT(out)
    IMPLICIT NONE
        INTEGER :: n
        INTEGER :: out

        out = INT(LOG10(REAL(n)))+1
        RETURN
    END FUNCTION int_len

    FUNCTION int_len_i32(n_i32) RESULT(out)
    IMPLICIT NONE
        INTEGER, PARAMETER :: I32 = selected_int_kind(32)
        INTEGER(KIND=I32) :: n_i32
        INTEGER :: out

        out = INT(LOG10(REAL(n_i32)))+1
    END FUNCTION
END MODULE string_utils
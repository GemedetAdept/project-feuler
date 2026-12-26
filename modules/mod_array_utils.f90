MODULE array_utils
    IMPLICIT NONE
    PUBLIC :: arr_append, arr_trim_lead, arr_reverse, fill_range, is_in_arr, arr_fill, h_trace

    INTERFACE arr_append
        PROCEDURE arr_append_i, arr_append_i128, arr_append_bool, &
                    arr_append_arr_i, arr_append_arr_i128
    END INTERFACE arr_append

    INTERFACE arr_trim_lead
        PROCEDURE arr_trim_lead_i, arr_trim_lead_i128
    END INTERFACE arr_trim_lead

    INTERFACE arr_reverse
        PROCEDURE arr_reverse_i, arr_reverse_i128
    END INTERFACE

    INTERFACE fill_range
        PROCEDURE fill_range_i, fill_range_i128
    END INTERFACE fill_range
    
    INTERFACE is_in_arr
        PROCEDURE is_in_arr_i, is_in_arr_i128
    END INTERFACE is_in_arr

    INTERFACE arr_fill
        PROCEDURE arr_fill_bool
    END INTERFACE arr_fill

    INTERFACE h_trace
        PROCEDURE h_trace_i32, h_trace_i128
    END INTERFACE h_trace
CONTAINS
! == Array Appendment ==
    SUBROUTINE arr_append_i(arr, n)
    IMPLICIT NONE
        INTEGER, ALLOCATABLE :: arr(:)
        INTEGER, ALLOCATABLE :: tmp(:)
        INTEGER :: n

        IF (.NOT. ALLOCATED(arr)) ALLOCATE(arr(0))

        ALLOCATE(tmp(SIZE(arr)+1))
        tmp(:-1) = arr(:)
        tmp(SIZE(tmp)) = n
        DEALLOCATE(arr)

        ALLOCATE(arr(SIZE(tmp)))
        arr(:) = tmp(:)
        DEALLOCATE(tmp)
    END SUBROUTINE arr_append_i

    SUBROUTINE arr_append_i128(arr, n)
    IMPLICIT NONE
        INTEGER, PARAMETER :: I128 = selected_int_kind(32)
        INTEGER(KIND=I128), ALLOCATABLE :: arr(:)
        INTEGER(KIND=I128), ALLOCATABLE :: tmp(:)
        INTEGER(KIND=I128) :: n

        IF (.NOT. ALLOCATED(arr)) ALLOCATE(arr(0))

        ALLOCATE(tmp(SIZE(arr)+1))
        tmp(:-1) = arr(:)
        tmp(SIZE(tmp)) = n
        DEALLOCATE(arr)

        ALLOCATE(arr(SIZE(tmp)))
        arr(:) = tmp(:)
        DEALLOCATE(tmp)
    END SUBROUTINE arr_append_i128

    SUBROUTINE arr_append_bool(arr, n)
    IMPLICIT NONE
        LOGICAL, ALLOCATABLE :: arr(:)
        LOGICAL, ALLOCATABLE :: tmp(:)
        LOGICAL :: n

        IF (.NOT. ALLOCATED(arr)) ALLOCATE(arr(0))

        ALLOCATE(tmp(SIZE(arr)+1))
        tmp(:-1) = arr(:)
        tmp(SIZE(tmp)) = n
        DEALLOCATE(arr)

        ALLOCATE(arr(SIZE(tmp)))
        arr(:) = tmp(:)
        DEALLOCATE(tmp)
    END SUBROUTINE arr_append_bool

    SUBROUTINE arr_append_arr_i(arr_1, arr_2)
    IMPLICIT NONE
        INTEGER :: i
        INTEGER, ALLOCATABLE :: arr_1(:)
        INTEGER, ALLOCATABLE :: arr_2(:)

        DO i=1, SIZE(arr_2)
            CALL arr_append_i(arr_1, arr_2(i))
        END DO
    END SUBROUTINE arr_append_arr_i

    SUBROUTINE arr_append_arr_i128(arr_1, arr_2)
    IMPLICIT NONE
        INTEGER, PARAMETER :: I128 = selected_int_kind(32)
        INTEGER(KIND=I128) :: i
        INTEGER(KIND=I128), ALLOCATABLE :: arr_1(:)
        INTEGER(KIND=I128), ALLOCATABLE :: arr_2(:)

        DO i=1, SIZE(arr_2)
            CALL arr_append_i128(arr_1, arr_2(i))
        END DO
    END SUBROUTINE arr_append_arr_i128

! == Array Trimming ==
    SUBROUTINE arr_trim_lead_i(arr, n)
    IMPLICIT NONE
        INTEGER, ALLOCATABLE :: arr(:)
        INTEGER, ALLOCATABLE :: tmp(:)
        INTEGER :: n
        
        ALLOCATE(tmp(SIZE(arr-n)))
        tmp = arr(n+1:)
        DEALLOCATE(arr)

        ALLOCATE(arr(SIZE(tmp)))
        arr(:) = tmp(:)
        DEALLOCATE(tmp)

        RETURN
    END SUBROUTINE arr_trim_lead_i

    SUBROUTINE arr_trim_lead_i128(arr, n)
    IMPLICIT NONE
        INTEGER, PARAMETER :: I128 = selected_int_kind(32)
        INTEGER(KIND=I128), ALLOCATABLE :: arr(:)
        INTEGER(KIND=I128), ALLOCATABLE :: tmp(:)
        INTEGER(KIND=I128) :: n
        
        ALLOCATE(tmp(SIZE(arr-n)))
        tmp = arr(n+1:)
        DEALLOCATE(arr)

        ALLOCATE(arr(SIZE(tmp)))
        arr(:) = tmp(:)
        DEALLOCATE(tmp)

        RETURN
    END SUBROUTINE arr_trim_lead_i128

! == Array Element Filling ==
    FUNCTION fill_range_i(min, max) RESULT(out_arr)
    IMPLICIT NONE
        INTEGER :: i
        INTEGER :: min, max, size
        INTEGER, ALLOCATABLE :: out_arr(:)

        size = (max-min) + 1
        ALLOCATE(out_arr(size))

        DO i=1, size
            out_arr(i) = min + (i-1)
        END DO

        RETURN
    END FUNCTION fill_range_i

    FUNCTION fill_range_i128(min_i128, max_i128) RESULT(out_arr)
    IMPLICIT NONE
        INTEGER, PARAMETER :: I128 = selected_int_kind(32)
        INTEGER(KIND=I128) :: i
        INTEGER(KIND=I128) :: min_i128, max_i128, size
        INTEGER(KIND=I128), ALLOCATABLE :: out_arr(:)

        size = (max_i128 - min_i128) + 1
        ALLOCATE(out_arr(size))

        DO i=1, size
            out_arr(i) = min_i128 + (i-1)
        END DO

        RETURN
    END FUNCTION fill_range_i128

    SUBROUTINE arr_fill_bool(arr, bool)
    IMPLICIT NONE
        INTEGER :: i
        LOGICAL, ALLOCATABLE :: arr(:)
        LOGICAL :: bool

        DO i=1, SIZE(arr)
            arr(i) = bool
        END DO
    END SUBROUTINE arr_fill_bool

! == Array Search & Check ==
    FUNCTION is_in_arr_i(n, arr) RESULT(out_bool)
        INTEGER :: i
        INTEGER :: n
        INTEGER, ALLOCATABLE :: arr(:)
        LOGICAL :: out_bool

        out_bool = .FALSE.
        DO i=1, SIZE(arr)
            IF (n .EQ. arr(i)) THEN
                out_bool = .TRUE.
                RETURN
            END IF
        END DO

        RETURN
    END FUNCTION is_in_arr_i

    FUNCTION is_in_arr_i128(n, arr) RESULT(out_bool)
        INTEGER, PARAMETER :: I128 = selected_int_kind(32)
        INTEGER(KIND=I128) :: i
        INTEGER(KIND=I128) :: n
        INTEGER(KIND=I128), ALLOCATABLE :: arr(:)
        LOGICAL :: out_bool

        out_bool = .FALSE.
        DO i=1, SIZE(arr)
            IF (n .EQ. arr(i)) THEN
                out_bool = .TRUE.
                RETURN
            END IF
        END DO

        RETURN
    END FUNCTION is_in_arr_i128
! == Misc. Array Utilities ==
    SUBROUTINE arr_reverse_i(arr)
        IMPLICIT NONE
        INTEGER :: i, max
        INTEGER, ALLOCATABLE :: arr(:)
        INTEGER, ALLOCATABLE :: tmp(:)

        max = SIZE(arr)
        ALLOCATE(tmp(max))
        
        DO i=0, max-1
            tmp(max-i) = arr(i+1)
        END DO

        arr = tmp
    END SUBROUTINE arr_reverse_i

    SUBROUTINE arr_reverse_i128(arr)
        IMPLICIT NONE
        INTEGER, PARAMETER :: I128 = selected_int_kind(32)
        INTEGER(KIND=I128) :: i, max
        INTEGER(KIND=I128), ALLOCATABLE :: arr(:)
        INTEGER(KIND=I128), ALLOCATABLE :: tmp(:)

        max = SIZE(arr)
        ALLOCATE(tmp(max))
        
        DO i=0, max-1
            tmp(max-i) = arr(i+1)
        END DO

        arr = tmp
    END SUBROUTINE arr_reverse_i128

! == Array Trace Functions ==
    FUNCTION h_trace_i32(arr, i, len) RESULT(out)
    IMPLICIT NONE
        INTEGER, ALLOCATABLE :: arr(:)
        INTEGER, ALLOCATABLE :: out(:)
        INTEGER :: i, len, end, x

        x = SIZE(arr)
        ALLOCATE(out(len))

        end = i + (len-1)
        IF (end .GT. x) THEN
            out = (/len * (-1)/)
            RETURN
        END IF

        out(:) = arr(i:end)
    END FUNCTION h_trace_i32

    FUNCTION h_trace_i128(arr, i, len) RESULT(out)
    IMPLICIT NONE
        INTEGER, PARAMETER :: I128 = selected_int_kind(32)
        INTEGER(KIND=I128), ALLOCATABLE :: arr(:)
        INTEGER(KIND=I128), ALLOCATABLE :: out(:)
        INTEGER(KIND=I128) :: i, len, end, x

        x = SIZE(arr)
        ALLOCATE(out(len))

        end = i + (len-1)
        IF (end .GT. x) THEN
            out = (/len * (-1)/)
            RETURN
        END IF

        out(:) = arr(i:end)
    END FUNCTION h_trace_i128
END MODULE array_utils
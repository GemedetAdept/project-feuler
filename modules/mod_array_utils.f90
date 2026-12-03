MODULE array_utils
    IMPLICIT NONE
    PUBLIC :: arr_append, arr_trim_lead, fill_range

    INTERFACE arr_append
        PROCEDURE arr_append_i, arr_append_i32
    END INTERFACE arr_append

    INTERFACE arr_trim_lead
        PROCEDURE arr_trim_lead_i, arr_trim_lead_i32
    END INTERFACE arr_trim_lead

    INTERFACE fill_range
        PROCEDURE fill_range_i, fill_range_i32
    END INTERFACE fill_range
    
CONTAINS
    SUBROUTINE arr_append_i(arr, n)
    IMPLICIT NONE
        INTEGER, ALLOCATABLE :: arr(:)
        INTEGER, ALLOCATABLE :: tmp(:)
        INTEGER :: n

        ALLOCATE(tmp(SIZE(arr)+1))
        tmp(:-1) = arr(:)
        tmp(SIZE(tmp)) = n
        DEALLOCATE(arr)

        ALLOCATE(arr(SIZE(tmp)))
        arr(:) = tmp(:)
        DEALLOCATE(tmp)
    END SUBROUTINE arr_append_i

    SUBROUTINE arr_append_i32(arr, n)
    IMPLICIT NONE
        INTEGER, PARAMETER :: I32 = selected_int_kind(32)
        INTEGER(KIND=I32), ALLOCATABLE :: arr(:)
        INTEGER(KIND=I32), ALLOCATABLE :: tmp(:)
        INTEGER(KIND=I32) :: n

        ALLOCATE(tmp(SIZE(arr)+1))
        tmp(:-1) = arr(:)
        tmp(SIZE(tmp)) = n
        DEALLOCATE(arr)

        ALLOCATE(arr(SIZE(tmp)))
        arr(:) = tmp(:)
        DEALLOCATE(tmp)
    END SUBROUTINE arr_append_i32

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

    SUBROUTINE arr_trim_lead_i32(arr, n)
    IMPLICIT NONE
        INTEGER, PARAMETER :: I32 = selected_int_kind(32)
        INTEGER(KIND=I32), ALLOCATABLE :: arr(:)
        INTEGER(KIND=I32), ALLOCATABLE :: tmp(:)
        INTEGER(KIND=I32) :: n
        
        ALLOCATE(tmp(SIZE(arr-n)))
        tmp = arr(n+1:)
        DEALLOCATE(arr)

        ALLOCATE(arr(SIZE(tmp)))
        arr(:) = tmp(:)
        DEALLOCATE(tmp)

        RETURN
    END SUBROUTINE arr_trim_lead_i32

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

    FUNCTION fill_range_i32(min_i32, max_i32) RESULT(out_arr)
    IMPLICIT NONE
        INTEGER, PARAMETER :: I32 = selected_int_kind(32)
        INTEGER(KIND=I32) :: i
        INTEGER(KIND=I32) :: min_i32, max_i32, size
        INTEGER(KIND=I32), ALLOCATABLE :: out_arr(:)

        size = (max_i32 - min_i32) + 1
        ALLOCATE(out_arr(size))

        DO i=1, size
            out_arr(i) = min_i32 + (i-1)
        END DO

        RETURN
    END FUNCTION fill_range_i32
END MODULE array_utils
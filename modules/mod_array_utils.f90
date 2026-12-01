MODULE array_utils
    IMPLICIT NONE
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
END MODULE array_utils
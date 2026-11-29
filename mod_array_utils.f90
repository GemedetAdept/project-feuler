MODULE array_utils
    IMPLICIT NONE
CONTAINS
    SUBROUTINE arr_append(arr, n)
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
    END SUBROUTINE arr_append

    SUBROUTINE arr_trim_lead(arr, n)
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
    END SUBROUTINE arr_trim_lead
END MODULE array_utils
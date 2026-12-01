MODULE io_utils
    IMPLICIT NONE
    PUBLIC :: arr2d_to_file

    INTERFACE arr2d_to_file
        PROCEDURE :: arr2d_to_file_i
    END INTERFACE

CONTAINS
    SUBROUTINE arr2d_to_file_i(arr, filename)
    IMPLICIT NONE
        INTEGER, ALLOCATABLE :: arr(:,:)
        CHARACTER(LEN=:), ALLOCATABLE :: filename
        INTEGER :: io
        INTEGER :: i=1, j=1

        OPEN(NEWUNIT=io, FILE=filename, STATUS="new", ACTION="write")
        DO WHILE (i .LE. SIZE(arr,1))

            j = 1
            DO WHILE (j .LE. SIZE(arr,2))
                arr(i,j) = i*j

                IF (j .EQ. SIZE(arr,2)) THEN
                    WRITE(io, FMT='(I0.3, A1)', ADVANCE="yes") (i*j), " "
                ELSE
                    WRITE(io, FMT='(I0.3, A1)', ADVANCE="no") (i*j), " "
                END IF

                j = j+1
            END DO

            i = i+1
        END DO

        CLOSE(io)
    END SUBROUTINE arr2d_to_file_i
END MODULE io_utils
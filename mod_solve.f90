MODULE solve
    USE math_utils
    USE array_utils
    IMPLICIT NONE
CONTAINS
    ! Problem #0001: Multiples of 3 or 5
    SUBROUTINE solve_0001()
        IMPLICIT NONE
        INTEGER :: i
        INTEGER :: max = 1000
        INTEGER :: sum = 0

        DO i=1, max-1
            IF (MOD(i,3) .EQ. 0 .OR. MOD(i,5) .EQ. 0) THEN
                sum = sum + i
            END IF
        END DO

        WRITE(*,"(A34)") "Problem #0001: Multiples of 3 or 5"
        WRITE(*,"(A11,I0,/)") "Solution = ", sum
    END SUBROUTINE solve_0001

    ! Problem #0002: Even Fibonacci Numbers
    ! Code for generating Fibonacci sequence from here: 
    ! https://www.mycompiler.io/view/C0m6cdd9JbY
    SUBROUTINE solve_0002()
        IMPLICIT NONE
        INTEGER :: n
        INTEGER :: a=0, a1=1, a2=1
        INTEGER :: sum=0


        n = 4000000
        DO WHILE (a .LE. n)
            a1=a2
            a2=a
            a=a1+a2

            IF (MOD(a,2) .EQ. 0) THEN
                sum = sum + a
            END IF
        END DO

        WRITE(*,"(A37)") "Problem #0002: Even Fibonacci Numbers"
        WRITE(*,"(A11, I0,/)") "Solution = ", sum
    END SUBROUTINE solve_0002

    ! Problem #0003: Largest Prime Factor
    ! Notes: I'm glad to have the prime functions now, but man was I overcomplicating this one by trying to check for primes first
    SUBROUTINE solve_0003()
        IMPLICIT NONE
        INTEGER, PARAMETER :: I32 = selected_int_kind(32)
        INTEGER(KIND=I32) :: n = 600851475143_i32
        INTEGER(KIND=I32) :: i = 1_i32
        INTEGER(KIND=I32) :: out = 0_i32
        
        DO WHILE (i*i .LE. n)
            IF (MOD(n, i) .EQ. 0 .AND. is_prime_i32(i)) THEN
                IF (i > out) out = i
            END IF

            i = i+1
        END DO

        WRITE(*,"(A37)") "Problem #0003: Largest Prime Factor"
        WRITE(*,"(A11, I0,/)") "Solution = ", out
    END SUBROUTINE solve_0003
END MODULE solve
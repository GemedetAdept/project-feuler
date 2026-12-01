MODULE solve
    USE math_utils
    USE string_utils
    IMPLICIT NONE
CONTAINS
    ! Problem #0001: Multiples of 3 or 5
    ! |> Find the sum of all the multiples of 3 or 5 below 1000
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
    ! |> By considering the terms in the Fibonacci sequence whose values do not exceed four million, find the sum of the even-valued terms.

    SUBROUTINE solve_0002()
    IMPLICIT NONE
        INTEGER :: n
        INTEGER :: a=0, a1=1, a2=1
        INTEGER :: sum=0


        ! Code for generating Fibonacci sequence from here: 
        ! https://www.mycompiler.io/view/C0m6cdd9JbY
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
    ! |> What is the largest prime factor of the number 600851475143
    ! Notes: I'm glad to have the prime functions now, but man was I overcomplicating this one by trying to check for primes first
    SUBROUTINE solve_0003()
    IMPLICIT NONE
    INTEGER, PARAMETER :: I32 = selected_int_kind(32)
        INTEGER(KIND=I32) :: i = 1_i32
        INTEGER(KIND=I32) :: n = 600851475143_i32
        INTEGER(KIND=I32) :: out = 0_i32
        
        DO WHILE (i*i .LE. n)
            IF (MOD(n, i) .EQ. 0 .AND. is_prime_i32(i)) THEN
                IF (i > out) out = i
            END IF

            i = i+1
        END DO

        WRITE(*,"(A35)") "Problem #0003: Largest Prime Factor"
        WRITE(*,"(A11, I0,/)") "Solution = ", out
    END SUBROUTINE solve_0003

    ! Problem #0004: Largest Palindrome Product
    ! |> Find the largest palindrome made from the product of two 3-digit numbers
    !    Generalized to find the largest palindromic product of n1- and n2- digit numbers
    SUBROUTINE solve_0004()
    IMPLICIT NONE
        INTEGER :: i, j, n1, n2
        INTEGER, ALLOCATABLE :: products(:)
        INTEGER :: digits_n1, min_n1, max_n1
        INTEGER :: digits_n2, min_n2, max_n2
        INTEGER :: out

        digits_n1 = 3
        digits_n2 = 3

        min_n1 = 10**(digits_n1-1)
        max_n1 = 10**(digits_n1)-1
        min_n2 = 10**(digits_n2-1)
        max_n2 = 10**(digits_n2)-1

        j=0
        out = 0
        ALLOCATE(products(0))
        DO i=0, (max_n1-min_n1)-1
            IF (j .GE. (max_n2-min_n2)) EXIT

            n1 = max_n1 - i
            DO n2 = max_n2, (max_n2 - j), -1
                IF (is_palindromic_i((n1*n2))) THEN
                    WRITE(*,FMT="(I0.6, A1)", ADVANCE="no") (n1*n2), " " 
                    CALL arr_append_i(products, (n1*n2))
                END IF
            END DO

            j = j+1
            WRITE(*,FMT="(A)", ADVANCE="yes")
        END DO

        WRITE(*,"(A41)") "Problem #0004: Largest Palindrome Product"
        WRITE(*,*) products(:)
        ! WRITE(*,"(A11, I0,/)") "Solution = ", out
    END SUBROUTINE solve_0004
END MODULE solve
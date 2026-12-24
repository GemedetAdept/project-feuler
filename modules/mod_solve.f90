MODULE solve
    USE math_utils
    USE string_utils
    USE array_utils
    USE time_utils
    IMPLICIT NONE

CONTAINS
! Problem #0001 : Multiples of 3 or 5
    ! |> Find the sum of all the multiples of 3 or 5 below 1000
    SUBROUTINE solve_0001()
    IMPLICIT NONE
        INTEGER :: i
        INTEGER :: max = 1000
        INTEGER :: sum = 0

    INTEGER, DIMENSION(8) :: clock
    CALL DATE_AND_TIME(VALUES=clock)

        DO i=1, max-1
            IF (MOD(i,3) .EQ. 0 .OR. MOD(i,5) .EQ. 0) THEN
                sum = sum + i
            END IF
        END DO

        WRITE(*,"(A35)") "|Problem #0001: Multiples of 3 or 5"
        WRITE(*,"(A4, A11, I0)") "", "Solution = ", sum
        CALL print_elapsed(clock)
    END SUBROUTINE solve_0001

! Problem #0002 : Even Fibonacci Numbers
    ! |> By considering the terms in the Fibonacci sequence whose values do not exceed four million, find the sum of the even-valued terms.

    SUBROUTINE solve_0002()
    IMPLICIT NONE
        INTEGER :: n
        INTEGER :: a=0, a1=1, a2=1
        INTEGER :: sum=0

    INTEGER, DIMENSION(8) :: clock
    CALL DATE_AND_TIME(VALUES=clock)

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

        WRITE(*,"(A38)") "|Problem #0002: Even Fibonacci Numbers"
        WRITE(*,"(A4, A11, I0)") "", "Solution = ", sum
        CALL print_elapsed(clock)
    END SUBROUTINE solve_0002

! Problem #0003 : Largest Prime Factor
    ! |> What is the largest prime factor of the number 600851475143
    ! Notes: I'm glad to have the prime functions now, but man was I overcomplicating this one by trying to check for primes first
    SUBROUTINE solve_0003()
    IMPLICIT NONE
    INTEGER, PARAMETER :: I32 = selected_int_kind(32)
        INTEGER(KIND=I32) :: i = 1_i32
        INTEGER(KIND=I32) :: n = 600851475143_i32
        INTEGER(KIND=I32) :: out = 0_i32
    
    INTEGER, DIMENSION(8) :: clock
    CALL DATE_AND_TIME(VALUES=clock)
        
        DO WHILE (i*i .LE. n)
            IF (MOD(n, i) .EQ. 0 .AND. is_prime(i)) THEN
                IF (i > out) out = i
            END IF

            i = i+1
        END DO

        WRITE(*,"(A36)") "|Problem #0003: Largest Prime Factor"
        WRITE(*,"(A4, A11, I0)") "", "Solution = ", out
        CALL print_elapsed(clock)
    END SUBROUTINE solve_0003

! Problem #0004 : Largest Palindrome Product
    ! |> Find the largest palindrome made from the product of two 3-digit numbers
    !    Generalized to find the largest palindromic product of n1- and n2- digit numbers
    SUBROUTINE solve_0004()
    IMPLICIT NONE
        INTEGER :: i, j, n1, n2
        INTEGER :: digits_n1, min_n1, max_n1
        INTEGER :: digits_n2, min_n2, max_n2
        INTEGER, ALLOCATABLE :: products(:)
        INTEGER :: out

    INTEGER, DIMENSION(8) :: clock
    CALL DATE_AND_TIME(VALUES=clock)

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
            n1 = max_n1 - i
            
            DO n2 = max_n2, (max_n2 - j), -1
                IF (is_palindromic(n2*n1)) CALL arr_append(products, (n2*n1))
            END DO
            
            j = j+1
            IF (j .GE. (max_n2-min_n2)) EXIT
        END DO

        out = MAXVAL(products)
        
        WRITE(*,"(A42)") "|Problem #0004: Largest Palindrome Product"
        WRITE(*,"(A4, A11, I0)") "", "Solution = ", out
        CALL print_elapsed(clock)
    END SUBROUTINE solve_0004

! Problem #0005 : Smallest Multiple
    ! |> What is the smallest positive number that is evenly divisible by all of the numbers 1 to 20
    ! Note: for anyone who somehow decides to look through this, the reason there's so many reworks and long gaps between commits
    !       is that I'm working through these on paper as edification and trying to work the problem before resorting to looking
    !       for established algorithms and theories
    SUBROUTINE solve_0005()
    IMPLICIT NONE
    INTEGER, PARAMETER :: I32 = selected_int_kind(32)
        INTEGER(KIND=I32) :: i
        INTEGER(KIND=I32) :: min, max
        INTEGER(KIND=I32), ALLOCATABLE :: divisors(:), factors(:), factorization(:)
        INTEGER(KIND=I32) :: out

    INTEGER, DIMENSION(8) :: clock
    CALL DATE_AND_TIME(VALUES=clock)
        
        min = 1_i32
        max = 20_i32
        divisors = fill_range_i32(min, max)

        DO i=1, SIZE(divisors)
            CALL arr_append(factors, get_prime_factors(divisors(i)))
        END DO

        DO i=1, SIZE(factors)
            IF (i .EQ. 1) THEN
                CALL arr_append(factorization, factors(i))
            ELSE IF (.NOT. is_in_arr(factors(i), factorization)) THEN
                CALL arr_append(factorization, factors(i))
            END IF
        END DO

        ! This is a really clunky and not at all elegant way of doing this, but without searching for an existing algorithm and with my
        ! current mathematics ability, this is the best I've got.
        !
        ! My thinking is to bring up the minimum prime factorization to being divisible by the maximum divisor so that when checking
        ! for all of the divisors the loop can increment by the max value each time
        i = PRODUCT(factorization)
        DO WHILE (.TRUE.)
            IF (MOD(i, max) .EQ. 0) THEN
                EXIT
            END IF

            i = i+1
        END DO

        DO WHILE (.TRUE.)
            IF (check_has_factors(i, divisors)) THEN
                out = i
                EXIT
            END IF

            i = i+max
        END DO

        WRITE(*,"(A33)") "|Problem #0005: Smallest Multiple"
        WRITE(*,"(A4, A11, I0)") "", "Solution = ", out
        CALL print_elapsed(clock)
    END SUBROUTINE solve_0005

! Problem #0006 : Sum Square Difference
    SUBROUTINE solve_0006()
    IMPLICIT NONE
        INTEGER :: i
        INTEGER :: min, max, sum1, sum2
        INTEGER :: out
    INTEGER, DIMENSION(8) :: clock
    CALL DATE_AND_TIME(VALUES=clock)

        min = 1
        max = 100

        sum1 = 0
        DO i=min, max
            sum1 = sum1 + (i**2)
        END DO

        sum2 = 0
        DO i=min, max
            sum2 = sum2 + i
        END DO
        sum2 = sum2**2

        out = sum2 - sum1

        WRITE(*,"(A38)") "|Problem #0006: Sum Square Differences"
        WRITE(*,"(A4, A11, I0)") "", "Solution = ", out
        CALL print_elapsed(clock)
    END SUBROUTINE solve_0006

! Problem #0007 : 10001st Prime
    SUBROUTINE solve_0007()
    IMPLICIT NONE
        INTEGER :: out
    INTEGER, DIMENSION(8) :: clock
    CALL DATE_AND_TIME(VALUES=clock)
        
        out = get_nth_prime(10001)

        WRITE(*,"(A29)") "|Problem #0007: 10001st Prime"
        WRITE(*,"(A4, A11, I0)") "", "Solution = ", out
        CALL print_elapsed(clock)
    END SUBROUTINE solve_0007
END MODULE solve
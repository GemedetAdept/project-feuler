MODULE solve
    USE test
    USE math_utils
    USE string_utils
    USE array_utils
    USE time_utils
    IMPLICIT NONE

CONTAINS
! Problem #0001 : Multiples of 3 or 5
    ! |> Find the sum of all the multiples of 3 or 5 below 1000
    SUBROUTINE solve_0001(out)
    IMPLICIT NONE
    INTEGER, PARAMETER :: I128 = selected_int_kind(32)
        INTEGER :: i
        INTEGER :: max = 1000
        INTEGER(KIND=I128) :: out
    INTEGER, DIMENSION(8) :: clock
    CALL DATE_AND_TIME(VALUES=clock)

        out = 0

        DO i=1, max-1
            IF (MOD(i,3) .EQ. 0 .OR. MOD(i,5) .EQ. 0) THEN
                out = out + i
            END IF
        END DO

        WRITE(*,"(A35)") "|Problem #0001: Multiples of 3 or 5"
        WRITE(*,"(A4, A11, I0)") "", "Solution = ", out
        CALL check(out, 1)
        CALL print_elapsed(clock)
    END SUBROUTINE solve_0001

! Problem #0002 : Even Fibonacci Numbers
    ! |> By considering the terms in the Fibonacci sequence whose values do not exceed four million, find the sum of the even-valued terms.

    SUBROUTINE solve_0002(out)
    IMPLICIT NONE
        INTEGER, PARAMETER :: I128 = selected_int_kind(32)
        INTEGER :: n
        INTEGER :: a=0, a1=1, a2=1
        INTEGER(KIND=I128) :: out
    INTEGER, DIMENSION(8) :: clock
    CALL DATE_AND_TIME(VALUES=clock)

        ! Code for generating Fibonacci sequence from here: 
        ! https://www.mycompiler.io/view/C0m6cdd9JbY
        out = 0
        n = 4000000
        DO WHILE (a .LE. n)
            a1=a2
            a2=a
            a=a1+a2

            IF (MOD(a,2) .EQ. 0) THEN
                out = out + a
            END IF
        END DO

        WRITE(*,"(A38)") "|Problem #0002: Even Fibonacci Numbers"
        WRITE(*,"(A4, A11, I0)") "", "Solution = ", out
        CALL check(out, 2)
        CALL print_elapsed(clock)
    END SUBROUTINE solve_0002

! Problem #0003 : Largest Prime Factor
    ! |> What is the largest prime factor of the number 600851475143
    ! Notes: I'm glad to have the prime functions now, but man was I overcomplicating this one by trying to check for primes first
    SUBROUTINE solve_0003(out)
    IMPLICIT NONE
    INTEGER, PARAMETER :: I128 = selected_int_kind(32)
        INTEGER(KIND=I128) :: i = 1_i128
        INTEGER(KIND=I128) :: n = 600851475143_i128
        INTEGER(KIND=I128) :: out
    INTEGER, DIMENSION(8) :: clock
    CALL DATE_AND_TIME(VALUES=clock)
        
        out = 0_i128
        DO WHILE (i*i .LE. n)
            IF (MOD(n, i) .EQ. 0 .AND. is_prime(i)) THEN
                IF (i > out) out = i
            END IF

            i = i+1
        END DO

        WRITE(*,"(A36)") "|Problem #0003: Largest Prime Factor"
        WRITE(*,"(A4, A11, I0)") "", "Solution = ", out
        CALL check(out, 3)
        CALL print_elapsed(clock)
    END SUBROUTINE solve_0003

! Problem #0004 : Largest Palindrome Product
    ! |> Find the largest palindrome made from the product of two 3-digit numbers
    !    Generalized to find the largest palindromic product of n1- and n2- digit numbers
    SUBROUTINE solve_0004(out)
    IMPLICIT NONE
    INTEGER, PARAMETER :: I128 = selected_int_kind(32)
        INTEGER :: i, j, n1, n2
        INTEGER :: digits_n1, min_n1, max_n1
        INTEGER :: digits_n2, min_n2, max_n2
        INTEGER, ALLOCATABLE :: products(:)
        INTEGER(KIND=I128) :: out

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
        CALL check(out, 4)
        CALL print_elapsed(clock)
    END SUBROUTINE solve_0004

! Problem #0005 : Smallest Multiple
    ! |> What is the smallest positive number that is evenly divisible by all of the numbers 1 to 20
    ! Note: for anyone who somehow decides to look through this, the reason there's so many reworks and long gaps between commits
    !       is that I'm working through these on paper as edification and trying to work the problem before resorting to looking
    !       for established algorithms and theories
    SUBROUTINE solve_0005(out)
    IMPLICIT NONE
    INTEGER, PARAMETER :: I128 = selected_int_kind(32)
        INTEGER(KIND=I128) :: i
        INTEGER(KIND=I128) :: min, max
        INTEGER(KIND=I128), ALLOCATABLE :: divisors(:), factors(:), factorization(:)
        INTEGER(KIND=I128) :: out

    INTEGER, DIMENSION(8) :: clock
    CALL DATE_AND_TIME(VALUES=clock)
        
        min = 1_i128
        max = 20_i128
        divisors = fill_range_i128(min, max)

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
        CALL check(out, 5)
        CALL print_elapsed(clock)
    END SUBROUTINE solve_0005

! Problem #0006 : Sum Square Difference
    SUBROUTINE solve_0006(out)
    IMPLICIT NONE
    INTEGER, PARAMETER :: I128 = selected_int_kind(32)
        INTEGER :: i
        INTEGER :: min, max, sum1, sum2
        INTEGER(KIND=I128) :: out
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
        CALL check(out, 6)
        CALL print_elapsed(clock)
    END SUBROUTINE solve_0006

! Problem #0007 : 10001st Prime
    SUBROUTINE solve_0007(out)
    IMPLICIT NONE
    INTEGER, PARAMETER :: I128 = selected_int_kind(32)
        INTEGER(KIND=I128) :: out
    INTEGER, DIMENSION(8) :: clock
    CALL DATE_AND_TIME(VALUES=clock)
        
        out = get_nth_prime(10001)

        WRITE(*,"(A29)") "|Problem #0007: 10001st Prime"
        WRITE(*,"(A4, A11, I0)") "", "Solution = ", out
        CALL check(out, 7)
        CALL print_elapsed(clock)
    END SUBROUTINE solve_0007

! Problem #0008 : Largest Product in a Series
    SUBROUTINE solve_0008(out)
    IMPLICIT NONE
    INTEGER, PARAMETER :: I128 = selected_int_kind(32)
        INTEGER(KIND=I128) :: i, j
        INTEGER(KIND=I128) :: out
        CHARACTER(LEN=:), ALLOCATABLE :: str_in, substring
        INTEGER :: max_len
        INTEGER(KIND=I128) :: prod, max_product
    INTEGER, DIMENSION(8) :: clock
    CALL DATE_AND_TIME(VALUES=clock)

        str_in = "7316717653133062491922511967442657474235534919493496983520312774506326239578318016984801869478851843&
                  &8586156078911294949545950173795833195285320880551112540698747158523863050715693290963295227443043557&
                  &6689664895044524452316173185640309871112172238311362229893423380308135336276614282806444486645238749&
                  &3035890729629049156044077239071381051585930796086670172427121883998797908792274921901699720888093776&
                  &6572733300105336788122023542180975125454059475224352584907711670556013604839586446706324415722155397&
                  &5369781797784617406495514929086256932197846862248283972241375657056057490261407972968652414535100474&
                  &8216637048440319989000889524345065854122758866688116427171479924442928230863465674813919123162824586&
                  &1786645835912456652947654568284891288314260769004224219022671055626321111109370544217506941658960408&
                  &0719840385096245544436298123098787992724428490918884580156166097919133875499200524063689912560717606&
                  &0588611646710940507754100225698315520005593572972571636269561882670428252483600823257530420752963450"

        i = 1
        max_len = 13
        max_product = 0
        DO WHILE (i .LE. LEN(str_in)-max_len)
            prod = 1_i128

            ! WRITE(*,'(A13, A3)', ADVANCE="NO") str_in(i:i+max_len-1), " : "

            DO j=i, i+max_len-1
                substring = str_in(j:j)

                IF (str_in(j:j) .EQ. "0") THEN
                    i = i+(j-i)+1
                    CONTINUE
                END IF

                prod = prod * str_to_i128(substring, prod)
            END DO

            ! WRITE(*,'(I0)', ADVANCE="YES") prod

            IF (prod .GT. max_product) max_product = prod
            i = i+1
        END DO

        out = max_product
        WRITE(*,"(A43)") "|Problem #0008: Largest Product in a Series"
        WRITE(*,"(A4, A11, I0)") "", "Solution = ", out
        CALL check(out, 8)
        CALL print_elapsed(clock)
    END SUBROUTINE solve_0008

! Problem #0009 : Special Pythagorean Triplet
    ! Note: I'm allowing myself to look for, use, and study common formulae. I think the line I want to draw is to not look for
    !       entire algorithms. In this case, it draws from Euclid's formula for Pythagorean triplets.
    SUBROUTINE solve_0009(out)
    IMPLICIT NONE
    INTEGER, PARAMETER :: I128 = selected_int_kind(32)
        INTEGER :: i
        INTEGER(KIND=I128) :: out
        REAL :: a, b, c, x, x_lim
    INTEGER, DIMENSION(8) :: clock
    CALL DATE_AND_TIME(VALUES=clock)

        x = 1000.0
        x_lim = x/3.0

        a = 0.0
        DO i=1, INT(x_lim)-1
            a = a + 1.0
            b = ((x * (a - (x/2))) / (a - x)) ! I got this one via WolframAlpha after inputting what I had mostly simplified by hand
            c = SQRT((a**2) + (b**2))

            IF (INT(a) .LT. INT(b) .AND. INT(b) .LT. INT(C)) THEN
                IF ((INT(a)+INT(b)+INT(C)) .EQ. INT(x)) THEN
                    out = INT(a)*INT(b)*INT(c)
                    EXIT
                END IF
            END IF
        END DO

        WRITE(*,"(A43)") "|Problem #0009: Special Pythagorean Triplet"
        WRITE(*,"(A4, A11, I0)") "", "Solution = ", out
        CALL check(out, 9)
        CALL print_elapsed(clock)
    END SUBROUTINE solve_0009

! Problem #0010 : Summation of Primes
    SUBROUTINE solve_0010(out)
    IMPLICIT NONE
        INTEGER, PARAMETER :: I128 = selected_int_kind(32)
        INTEGER(KIND=I128) :: i
        INTEGER(KIND=I128) :: max
        INTEGER(KIND=I128) :: out
    INTEGER, DIMENSION(8) :: clock
    CALL DATE_AND_TIME(VALUES=clock)
        max = 2000000

        out = 2
        DO i=3, max, 2
            IF (is_prime(i)) out = out + i
        END DO

        WRITE(*,'(A35)') '|Problem #0010: Summation of Primes'
        WRITE(*,'(A4, A11, I0)') '', 'Solution = ', out
        CALL check(out, 10)
        CALL print_elapsed(clock)
    END SUBROUTINE solve_0010
END MODULE solve
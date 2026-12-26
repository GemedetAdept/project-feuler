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

! Problem #0011 : Largest Product in a Grid
    SUBROUTINE solve_0011()
    IMPLICIT NONE
        INTEGER :: i, j
        INTEGER :: out
        INTEGER :: arr_x, arr_y
        CHARACTER(LEN=:), ALLOCATABLE :: str
        INTEGER, ALLOCATABLE :: arr(:,:)
        INTEGER, ALLOCATABLE :: slice(:)
    INTEGER, DIMENSION(8) :: clock
    CALL DATE_AND_TIME(VALUES=clock)

        arr_x = 20
        arr_y = 20

        str = "08 02 22 97 38 15 00 40 00 75 04 05 07 78 52 12 50 77 91 08 &
              &49 49 99 40 17 81 18 57 60 87 17 40 98 43 69 48 04 56 62 00 &
              &81 49 31 73 55 79 14 29 93 71 40 67 53 88 30 03 49 13 36 65 &
              &52 70 95 23 04 60 11 42 69 24 68 56 01 32 56 71 37 02 36 91 &
              &22 31 16 71 51 67 63 89 41 92 36 54 22 40 40 28 66 33 13 80 &
              &24 47 32 60 99 03 45 02 44 75 33 53 78 36 84 20 35 17 12 50 &
              &32 98 81 28 64 23 67 10 26 38 40 67 59 54 70 66 18 38 64 70 &
              &67 26 20 68 02 62 12 20 95 63 94 39 63 08 40 91 66 49 94 21 &
              &24 55 58 05 66 73 99 26 97 17 78 78 96 83 14 88 34 89 63 72 &
              &21 36 23 09 75 00 76 44 20 45 35 14 00 61 33 97 34 31 33 95 &
              &78 17 53 28 22 75 31 67 15 94 03 80 04 62 16 14 09 53 56 92 &
              &16 39 05 42 96 35 31 47 55 58 88 24 00 17 54 24 36 29 85 57 &
              &86 56 00 48 35 71 89 07 05 44 44 37 44 60 21 58 51 54 17 58 &
              &19 80 81 68 05 94 47 69 28 73 92 13 86 52 17 77 04 89 55 40 &
              &04 52 08 83 97 35 99 16 07 97 57 32 16 26 26 79 33 27 98 66 &
              &88 36 68 87 57 62 20 72 03 46 33 67 46 55 12 32 63 93 53 69 &
              &04 42 16 73 38 25 39 11 24 94 72 18 08 46 29 32 40 62 76 36 &
              &20 69 36 41 72 30 23 88 34 62 99 69 82 67 59 85 74 04 36 16 &
              &20 73 35 29 78 31 90 01 74 31 49 71 48 86 81 16 23 57 05 54 &
              &01 70 54 71 83 51 54 69 16 92 33 48 61 43 52 01 89 19 67 48"

        arr = str_to_arr(str, 20, 20, " ")

        ALLOCATE(slice(SIZE(arr,1)))
        slice(:) = arr(:,1)
        WRITE(*,*) h_trace(slice, 1, 4)

        out = 0
        WRITE(*,'(A41)') '|Problem #0011: Largest Product in a Grid'
        WRITE(*,'(A4, A11, I0)') '', 'Solution = ', out
        CALL print_elapsed(clock)
    END SUBROUTINE solve_0011

END MODULE solve
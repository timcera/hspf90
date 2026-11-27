!

SUBROUTINE algebr(Messfl, Opt, Nval, Tblsiz, C1, C2, K1, Bufin1, Bufin2, Sum, Kount, Bufout)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This routine performs math transformations on the time series
   !     in the CMATH common block.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Opt
   INTEGER, INTENT(IN) :: Nval
   INTEGER, INTENT(IN) :: Tblsiz
   REAL, INTENT(INOUT), DIMENSION(Tblsiz) :: C1
   REAL, INTENT(IN), DIMENSION(Tblsiz) :: C2
   INTEGER, INTENT(IN) :: K1
   REAL, INTENT(IN), DIMENSION(Nval) :: Bufin1
   REAL, INTENT(IN), DIMENSION(Nval) :: Bufin2
   REAL, INTENT(INOUT) :: Sum
   INTEGER, INTENT(INOUT) :: Kount
   REAL, INTENT(OUT), DIMENSION(Nval) :: Bufout

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     OPT    - algebra option
   !               1 - DONE    2 - +C      3 - *C
   !               4 - ADD     5 - SUB     6 - MULT
   !               7 - DIV     8 - MEAN    9 - WGHT
   !              10 - **C    11 - C**    12 - POW
   !              13 - LGE    14 - LG10   15 - LGE
   !              16 - ABS    17 - Z-     18 - Z+
   !              19 - MIN    20 - MAX    21 - SUM
   !              22 - SIGF   23 - LINE   24 - TABLE
   !     NVAL   - array size of input and output buffers
   !     TBLSIZ - array size of real coefficients
   !     K1     - integer coefficient, required for
   !              OPT = 21, optional for OPT = 10
   !     C1     - real coefficient, required for
   !              OPT = 2, 3, 9, 11, 17, 18 and 23,
   !              optional for OPT = 10
   !     C2     - real coefficient, required for
   !              OPT = 17, 18, and 23
   !     BUFIN1 - first input array
   !     BUFIN2 - second input array, optional
   !     SUM    - cumulative sum of array BUFIN1,
   !              for OPT = 21
   !     KOUNT  - count of invalid algebra
   !              calculations
   !     BUFOUT - output array

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   REAL, SAVE :: bad, rangee, zero

   !  + + + LOCAL VARIABLES + + +
   REAL :: b, blog, sign
   INTEGER :: l, loc, n, sclu, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA rangee/80.5/
   DATA bad/10.0E20/
   DATA zero/0.1E-20/

   !  + + + EXTERNALS + + +
   EXTERNAL ermath

   !     + + + KEYWORDS + + +
   !     message file

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 129
   sgrp = 1

   IF (Opt == 1) THEN
   ELSE IF (Opt == 3) THEN

      !       multiply by a constant
      DO n = 1, Nval
         Bufout(n) = C1(1) * Bufin1(n)
      END DO
   ELSE IF (Opt == 4 .OR. Opt == 5) THEN

      !       add two time series
      IF (Opt == 4) THEN
         C1(1) = 1.0
      ELSE
         C1(1) = -1.0
      END IF
      DO n = 1, Nval
         Bufout(n) = Bufin1(n) + C1(1) * Bufin2(n)
      END DO
   ELSE IF (Opt == 6) THEN

      !       multiply two time series
      DO n = 1, Nval
         Bufout(n) = Bufin1(n) * Bufin2(n)
      END DO
   ELSE IF (Opt == 7) THEN

      !       divide a time series by a time series
      DO n = 1, Nval
         IF (abs(Bufin2(n)) >= zero) THEN
            Bufout(n) = Bufin1(n) / Bufin2(n)
         ELSE
            Kount = Kount + 1
            IF (Kount < 10) CALL ermath(Messfl, sclu, sgrp, Opt)
            Bufout(n) = bad
         END IF
      END DO
   ELSE IF (Opt == 8) THEN

      !       finds the mean time series of two time series
      DO n = 1, Nval
         Bufout(n) = (Bufin1(n) + Bufin2(n)) / 2.0
      END DO
   ELSE IF (Opt == 9) THEN

      !       finds the weighted average of two time series
      DO n = 1, Nval
         Bufout(n) = C1(1) * Bufin1(n) + C2(1) * Bufin2(n)
      END DO
   ELSE IF (Opt == 10) THEN

      !       raises a time series to a constant power
      IF (K1/=0) THEN
         DO n = 1, Nval
            IF (abs(Bufin1(n)) < zero .AND. K1 <= 0) THEN
               Kount = Kount + 1
               IF (Kount < 10) CALL ermath(Messfl, sclu, sgrp, Opt)
               Bufout(n) = bad
            ELSE
               Bufout(n) = Bufin1(n)**K1
            END IF
         END DO
      ELSE
         DO n = 1, Nval
            IF (Bufin1(n) < -zero) THEN
               Kount = Kount + 1
               IF (Kount < 10) CALL ermath(Messfl, sclu, sgrp, Opt)
               Bufout(n) = bad
            ELSE IF (Bufin1(n) < zero) THEN
               Bufout(n) = 0.0
            ELSE
               Bufout(n) = Bufin1(n)**C1(1)
            END IF
         END DO
      END IF
   ELSE IF (Opt == 11) THEN

      !       raises a constant to the power of the time series
      DO n = 1, Nval
         Bufout(n) = C1(1)**Bufin1(n)
      END DO
   ELSE IF (Opt == 12) THEN

      !       raises a time series to the power of a time series
      DO n = 1, Nval
         IF (abs(Bufin1(n)) < zero .AND. Bufin2(n) <= zero) THEN
            Kount = Kount + 1
            IF (Kount < 10) CALL ermath(Messfl, sclu, sgrp, Opt)
            Bufout(n) = 0.0
         ELSE
            Bufout(n) = Bufin1(n)**Bufin2(n)
         END IF
      END DO
   ELSE IF (Opt == 13) THEN

      !       raises e to the power of the time series
      DO n = 1, Nval
         IF (Bufin1(n) <= rangee) THEN
            Bufout(n) = exp(Bufin1(n))
         ELSE
            Kount = Kount + 1
            IF (Kount < 10) CALL ermath(Messfl, sclu, sgrp, Opt)
            Bufout(n) = bad
         END IF
      END DO
   ELSE IF (Opt == 14) THEN

      !       log base 10 of a time series
      DO n = 1, Nval
         IF (Bufin1(n) > 0.0) THEN
            Bufout(n) = log10(Bufin1(n))
         ELSE
            Kount = Kount + 1
            IF (Kount < 10) CALL ermath(Messfl, sclu, sgrp, Opt)
            Bufout(n) = bad
         END IF
      END DO
   ELSE IF (Opt == 15) THEN

      !       log base e of a time series
      DO n = 1, Nval
         IF (Bufin1(n) > 0.0) THEN
            Bufout(n) = log(Bufin1(n))
         ELSE
            Kount = Kount + 1
            IF (Kount < 10) CALL ermath(Messfl, sclu, sgrp, Opt)
            Bufout(n) = bad
         END IF
      END DO
   ELSE IF (Opt == 16) THEN

      !       absolute value
      DO n = 1, Nval
         Bufout(n) = abs(Bufin1(n))
      END DO
   ELSE IF (Opt == 17) THEN

      !       replaces values in a timeseries below C1(1) with C2(1)
      DO n = 1, Nval
         IF (Bufin1(n) < C1(1)) THEN
            Bufout(n) = C2(1)
         ELSE
            Bufout(n) = Bufin1(n)
         END IF
      END DO
   ELSE IF (Opt == 18) THEN

      !       replaces values in a timeseries above C1(1) with C2(1)
      DO n = 1, Nval
         IF (Bufin1(n) > C1(1)) THEN
            Bufout(n) = C2(1)
         ELSE
            Bufout(n) = Bufin1(n)
         END IF
      END DO
   ELSE IF (Opt == 19) THEN

      !       finds the minimum time series of two time series
      DO n = 1, Nval
         Bufout(n) = min(Bufin1(n), Bufin2(n))
      END DO
   ELSE IF (Opt == 20) THEN

      !       finds the maximum time series of two time series
      DO n = 1, Nval
         Bufout(n) = max(Bufin1(n), Bufin2(n))
      END DO
   ELSE IF (Opt == 21) THEN

      !       cumulates a time series
      DO n = 1, Nval
         Sum = Sum + Bufin1(n)
         Bufout(n) = Sum
      END DO
   ELSE IF (Opt == 22) THEN
      !       rounds off to K1 significant figures
      DO n = 1, Nval
         IF (abs(Bufin1(n)) > zero) THEN
            IF (Bufin1(n) < 0.0) THEN
               b = abs(Bufin1(n))
               sign = -1.0
            ELSE
               b = Bufin1(n)
               sign = 1.0
            END IF
            blog = log10(b) + 0.001
            IF (blog < 0.0) blog = blog - 1.0
            l = int(blog) - K1 + 1
            b = (b / 10.0**l) + 0.5
            Bufout(n) = int(b) * 10.0**l * sign
         ELSE
            Bufout(n) = Bufin1(n)
         END IF
      END DO
   ELSE IF (Opt == 23) THEN

      !       straight line
      DO n = 1, Nval
         Bufout(n) = C1(1) * Bufin1(n) + C2(1)
      END DO
   ELSE IF (Opt == 24) THEN

      !       use table
      loc = 1
      DO n = 1, Nval
         IF (Bufin1(n) < C1(1)) THEN
            Bufout(n) = -1.0E20
         ELSE IF (Bufin1(n) > C1(Tblsiz)) THEN
            Bufout(n) = 1.0E20
         ELSE
            IF (C1(loc) <= Bufin1(n)) THEN
               Loop_2_1: DO
                  !             go up table
                  loc = loc + 1
                  IF (C1(loc) > Bufin1(n)) THEN
                     loc = loc - 1
                     EXIT Loop_2_1
                  END IF
               END DO Loop_2_1
            ELSE
               Loop_2_2: DO
                  !             go down table
                  loc = loc - 1
                  IF (C1(loc) <= Bufin1(n)) EXIT Loop_2_2
               END DO Loop_2_2
            END IF
            Bufout(n) = C2(loc) + (C2(loc + 1) - C2(loc)) * (Bufin1(n) - C1(loc)) &
                  / (C1(loc + 1) - C1(loc))
         END IF
      END DO
   ELSE

      !       add constant
      DO n = 1, Nval
         Bufout(n) = Bufin1(n) + C1(1)
      END DO
   END IF

END SUBROUTINE algebr


SUBROUTINE ermath(Messfl, Sclu, Sgrp0, Err)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This routine writes out error messages for the PGENER group.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp0
   INTEGER, INTENT(IN) :: Err

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     SCLU  - message file group number
   !     SGRP0  - question number
   !     ERR    - error number

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   !     EXTERNAL   PRNTXT

   !     + + + KEYWORDS + + +
   !     message file

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   SELECT CASE (Err)
   CASE (1)
   CASE (2)
   CASE (3)
   CASE (4)
   CASE (5)
   CASE (6)
   CASE (7)

      sgrp = Sgrp0 + 1
      RETURN
   CASE (8)
   CASE (9)
   CASE (10)

      sgrp = Sgrp0 + 2
      RETURN
   CASE (11)
   CASE (12)

      sgrp = Sgrp0 + 3
      RETURN
   CASE (13)

      sgrp = Sgrp0 + 4
      RETURN
   CASE (14)

      sgrp = Sgrp0 + 5
      RETURN
   CASE (15)

      sgrp = Sgrp0 + 6
      RETURN
   CASE (16)
   END SELECT

   sgrp = Sgrp0

   !     CALL PRNTXT ( MESSFL, SCLU, SGRP )

END SUBROUTINE ermath

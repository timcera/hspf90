!

SUBROUTINE scalit(Itype, Mmin, Mmax, Plmn, Plmx)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Itype
   REAL, INTENT(IN) :: Mmin
   REAL, INTENT(IN) :: Mmax
   REAL, INTENT(OUT) :: Plmn
   REAL, INTENT(OUT) :: Plmx
   !
   ! Local variable declarations
   !
   INTEGER :: a, i, is
   REAL :: m, tmax, x
   REAL, DIMENSION(15), SAVE :: r
   REAL, EXTERNAL :: rndlow
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine determines an appropriate scale based on the
   !     minimum and maximum values and whether an arithmetic, probability,
   !     or logrithmic scale is requested. Minimum and maximum for
   !     probability plots must be standard deviates.  For log scales,
   !     the minimum and maximum must not be transformed.

   !     + + + KEYWORDS + + +
   !     GKS

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ITYPE  - indicator for type of scale
   !              0 - arithmetic
   !              1 - arithmetic (force 0 for min when min < half max)
   !              2 - logrithmic (untransformed min & max)
   !              3-6 - probability (standard deviates)
   !     MMIN   - user defined minimum value
   !     MMAX   - user defined maximum value
   !     PLMN   - minimum value to use for axis
   !     PLMX   - maximum value to use for axis

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA r/0.1, 0.15, 0.2, 0.4, 0.5, 0.6, 0.8, 1.0, 1.5, 2.0, 4.0, 5.0, 6.0, 8.0, 10.0/

   !     + + + END SPECIFICATIONS + + +

   IF (Itype == 0 .OR. Itype == 1) THEN
      !       arithmetic scale
      !       get next lowest mult of 10
      x = rndlow(Mmax)
      IF (x > 0.0) THEN
         is = 1
         i = 1
      ELSE
         is = -1
         i = 15
      END IF
      Loop_1_2: DO
         m = r(i) * x
         i = i + is
         IF (Mmax <= m .OR. i > 15 .OR. i < 1) THEN
            Plmx = m

            IF (Mmin < 0.5 * Mmax .AND. Mmin >= 0.0 .AND. Itype == 1) THEN
               Plmn = 0.0
            ELSE
               !         get next lowest mult of 10
               x = rndlow(Mmin)
               IF (x >= 0.0) THEN
                  is = -1
                  i = 15
               ELSE
                  is = 1
                  i = 1
               END IF
               Loop_2_1: DO
                  m = r(i) * x
                  i = i + is
                  IF (Mmin >= m .OR. i < 1 .OR. i > 15) THEN
                     Plmn = m
                     EXIT Loop_2_1
                  END IF
               END DO Loop_2_1
            END IF
            EXIT Loop_1_2
         END IF
      END DO Loop_1_2

   ELSE IF (Itype == 2) THEN
      !       logarithmic scale
      IF (Mmin > 1.0E-9) THEN
         a = int(alog10(Mmin))
      ELSE
         !         too small or neg value, set to -9
         a = -9
      END IF
      IF (Mmin < 1.0) a = a - 1
      Plmn = 10.0**a

      IF (Mmax > 1.0E-9) THEN
         a = int(alog10(Mmax))
      ELSE
         !         too small or neg value, set to -8
         a = -8
      END IF
      IF (Mmax > 1.0) a = a + 1
      Plmx = 10.0**a

      !         limit range to 7 cycles
      IF (Plmn * 1.0E7 < Plmx) Plmn = Plmx / 1.0E7

   ELSE
      !       probability plots - assumes data transformed to normal deviates
      tmax = abs(Mmax)
      IF (abs(Mmin) > tmax) tmax = abs(Mmin)
      tmax = real(int(tmax * 10.0) + 1) / 10.0
      IF (tmax > 4.0) tmax = 4.0
      Plmn = -tmax
      Plmx = tmax
   END IF

END SUBROUTINE scalit


SUBROUTINE sizaxe(Xpage, Ypage, Ncrv, Ctype, Ytype, Nlt, Nlx, Nly, Xlen, Ylen, Sizel, Xphys, &
      & Yphys)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Xpage
   REAL, INTENT(IN) :: Ypage
   INTEGER, INTENT(IN) :: Ncrv
   INTEGER, INTENT(IN), DIMENSION(20) :: Ctype
   INTEGER, INTENT(IN), DIMENSION(20) :: Ytype
   REAL, INTENT(OUT) :: Nlt
   REAL, INTENT(OUT) :: Nlx
   REAL, INTENT(OUT) :: Nly
   REAL, INTENT(OUT) :: Xlen
   REAL, INTENT(OUT) :: Ylen
   REAL, INTENT(OUT) :: Sizel
   REAL, INTENT(OUT) :: Xphys
   REAL, INTENT(OUT) :: Yphys
   !
   ! Local variable declarations
   !
   INTEGER :: i, k
   REAL :: ymlen
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Sizes axes and letters and locates origin, all in inches,
   !     based on horizontal and vertical page size and type plot.

   !     + + + DUMMY AGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XPAGE  - horizontal page size, in inches
   !     YPAGE  - vertical page size, in inches
   !     NCRV   - number of curves
   !     CTYPE  - array of types of curves
   !              1 - uniform time step with lines or
   !                  symbols (main plot)
   !              2 - uniform time step with bars
   !                  (main plot)
   !              3 - uniform time step with lines or
   !                  symbols (auxilary plot on top)
   !              4 - uniform time step with bars
   !                  (auxilary plot on top)
   !              6 - X-Y plot
   !     YTYPE  - scale for Y-axis (left first, right second)
   !              0 - none
   !              1 - arithmetic
   !              2 - logarithmic
   !     NLT    - number of lines for title of plot
   !     NLX    - number of lines for title of X-axis
   !     NLY    - number of lines for title of Y-axis
   !     XLEN   - length of X-axis, in inches
   !     YLEN   - length of y-axis or length of main Y-axis and
   !              auxilary axis plus small space between, in inches
   !     SIZEL  - height of lettering, in inches
   !     XPHYS  - physical origin in horizontal direction, in inches
   !     YPHYS  - physical origin in vertical direction, in inches

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +
   !     (none)

   !     + + + END SPECIFICATIONS + + +

   IF (abs(Nlt) > 3) Nlt = 3
   IF (abs(Nly) > 2) Nly = 2
   IF (abs(Nlx) > 2) Nlx = 2
   !     compute length of axes, reduce for 1/2 inch margin and
   !     reduce for label and title (initial estimate)
   Ylen = (Ypage - 1.0) / 1.275
   i = 0
   Loop_1_1: DO
      !       begin twice thru loop
      i = i + 1
      !       reduce for histogram
      ymlen = Ylen
      DO k = 1, Ncrv
         IF (Ctype(k) == 3) ymlen = Ylen - 1.0
      END DO

      !       estimate letter size based on 40 CHAR axis label
      Sizel = ymlen / 41.0
      IF (Sizel < 0.07) Sizel = 0.07
      Sizel = 0.01 * real(int(Sizel * 100.0))

      !       reduce for axis label and 1/2 inch margin
      Xlen = Xpage - 1.0 - (7.0 + 2.0 * real(Nly)) * Sizel
      !         reduce XLEN further for room for axis on the right.
      IF (Ytype(2)/=0) Xlen = Xlen - (7.0 + 2.0 * real(Nly)) * Sizel

      !       set origin
      Xphys = 10.0 * Sizel + 0.5
      Yphys = 9.75 * Sizel + 0.5

      !       reset YLEN
      Ylen = Ypage - 1.0 - (8.0 + 2.0 * real(Nlt + Nlx)) * Sizel
      IF (i >= 2) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE sizaxe


SUBROUTINE trnsda(Transf, X, Err)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Transf
   REAL, INTENT(INOUT) :: X
   INTEGER, INTENT(OUT) :: Err
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine performs all the transformations needed for the
   !     data and the axes.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     TRANSF - transformation type
   !              2 - logrithmic
   !              3 - log pearson type III
   !     X      - value to be transformed
   !     ERR    - return code
   !              0 - successful
   !              1 - unsuccessful

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +
   !     (none)

   !     + + + END SPECIFICATIONS + + +

   Err = 0

   IF (Transf == 2) THEN
      IF (X > 1.0E-20) THEN
         !         OK value for log transform
         X = alog10(X)
      ELSE
         !         can't take log
         X = -1.0E20
         Err = 1
      END IF
   END IF

   !       normal distribution
   IF (Transf == 3) Err = 1

END SUBROUTINE trnsda


SUBROUTINE ichour(Dt, Chour)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dt
   CHARACTER(4), INTENT(OUT) :: Chour
   !
   ! Local variable declarations
   !
   CHARACTER(1), SAVE :: blnk, zro
   CHARACTER(1), DIMENSION(4) :: cdt
   INTEGER :: i, just, len, olen
   EXTERNAL intchr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine converts an integer number for hour-minutes
   !     into a character string with blanks as zeros.

   !     + + + DUMMY ARGUMENTS  + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DT     - hour-minutes
   !     CHOUR  - character string of hours-minutes with zeros filled
   !              in the blanks.

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA zro/"0"/, blnk/" "/

   !     + + + END SPECIFICATIONS + + +

   just = 0
   len = 4
   CALL intchr(Dt, len, just, olen, cdt)
   !     fill leading blanks with '0'S
   DO i = 1, 4
      IF (cdt(i) == blnk) cdt(i) = zro
   END DO

   WRITE(Chour, 99001)(cdt(i), i = 1, 4)

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(4A1)

END SUBROUTINE ichour


SUBROUTINE dtstrg(Dt, Iopt, Space, Sizel, Len, Cstr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN), DIMENSION(6) :: Dt
   INTEGER, INTENT(IN) :: Iopt
   REAL, INTENT(IN) :: Space
   REAL, INTENT(IN) :: Sizel
   INTEGER, INTENT(OUT) :: Len
   CHARACTER(18), INTENT(OUT) :: Cstr
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(1), SAVE :: bk
   CHARACTER(1), SAVE :: blnk
   CHARACTER(1), DIMENSION(2), SAVE :: commab
   CHARACTER(1), DIMENSION(18) :: ctmp
   INTEGER :: dlen, i, just, lm, loc, max, molen, olen, yflg
   INTEGER, SAVE :: l1, l18, l2, l4, l9
   CHARACTER(1), DIMENSION(9) :: mo
   CHARACTER(1), DIMENSION(4, 12), SAVE :: mon
   CHARACTER(1), DIMENSION(9, 12), SAVE :: month
   INTEGER, EXTERNAL :: strlnx
   EXTERNAL chrchr, intchr, zipc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine takes a date as a 6 integer array and produces
   !     a character string with the month abreviated to 4 characters
   !     and a comma between the day and year.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DT     - date string (yr,mo,dy,hr,mn,sc)
   !     IOPT   - output option
   !              1 - year and month
   !              2 - year, month and day
   !     SPACE  - available space on plot, in inches
   !     SIZEL  - height of lettering, in inches
   !     LEN    - length of character string
   !     CSTR   - output character string containing date

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA commab/",", " "/
   DATA l1, l2, l4, l9, l18/1, 2, 4, 9, 18/
   DATA blnk/" "/, bk/" "/
   DATA mon/"J", "A", "N", " ", "F", "E", "B", " ", "M", "A", "R", " ", "A", "P", "R", " ", "M", &
         &"A", "Y", " ", "J", "U", "N", "E", "J", "U", "L", "Y", "A", "U", "G", " ", "S", "E", "P",&
         &"T", "O", "C", "T", " ", "N", "O", "V", " ", "D", "E", "C", " "/
   DATA month/"J", "A", "N", "U", "A", "R", "Y", " ", " ", "F", "E", "B", "R", "U", "A", "R", "Y", &
         &" ", "M", "A", "R", "C", "H", " ", " ", " ", " ", "A", "P", "R", "I", "L", " ", " ", " ",&
         &" ", "M", "A", "Y", " ", " ", " ", " ", " ", " ", "J", "U", "N", "E", " ", " ", " ", " ",&
         &" ", "J", "U", "L", "Y", " ", " ", " ", " ", " ", "A", "U", "G", "U", "S", "T", " ", " ",&
         &" ", "S", "E", "P", "T", "E", "M", "B", "E", "R", "O", "C", "T", "O", "B", "E", "R", " ",&
         &" ", "N", "O", "V", "E", "M", "B", "E", "R", " ", "D", "E", "C", "E", "M", "B", "E", "R",&
         &" "/

   !     + + + END SPECIFICATIONS + + +

   just = 1
   CALL zipc(l18, blnk, ctmp)
   CALL zipc(l9, blnk, mo)
   !     compute maximum character for space
   max = int(Space / Sizel)
   !     length of day (characters)
   dlen = 1
   loc = 0
   IF (Dt(3) >= 10) dlen = 2
   lm = Dt(2)
   CALL chrchr(l9, month(1, lm), mo)
   Len = 6 + strlnx(l9, month(1, lm))
   !     add space for day if iopt=2
   IF (Iopt == 2) Len = Len + dlen + 1
   IF (Len <= max) THEN
      !       space enough for full month
      yflg = 1
   ELSE
      !       not enough space, try abbreviation of month
      CALL zipc(l9, blnk, mo)
      CALL chrchr(l4, mon(1, lm), mo)
      molen = strlnx(l4, mon(1, lm))
      Len = 6 + molen
      !       add space for day if iopt=2
      IF (Iopt == 2) Len = Len + dlen + 1
      IF (Len <= max) THEN
         !         short month OK
         yflg = 1
      ELSE
         !         not enough space, try cutting the year
         Len = Len - 6
         IF (Len <= max) THEN
            !           OK without year
            yflg = 0
            !           bad news, too little space
         ELSE IF (Iopt == 1) THEN
            !             just return month character
            loc = 2
            CALL chrchr(l1, mon(1, lm), ctmp)
         ELSE
            !             return day only
            loc = dlen + 1
            CALL intchr(Dt(3), dlen, just, olen, ctmp)
         END IF
      END IF
   END IF

   IF (loc == 0) THEN
      !       fill in array when more than day or month
      Len = strlnx(l9, mo)
      CALL chrchr(Len, mo, ctmp)
      loc = Len + 1
      IF (Iopt == 2) THEN
         !         add the day
         CALL chrchr(l1, bk(1), ctmp(loc))
         loc = loc + 1
         CALL intchr(Dt(3), dlen, just, olen, ctmp(loc))
         loc = loc + olen
      END IF
      IF (yflg == 1) THEN
         !         add the year
         CALL chrchr(l2, commab, ctmp(loc))
         loc = loc + 2
         CALL intchr(Dt(1), l4, just, olen, ctmp(loc))
         loc = loc + 4
      END IF
   END IF

   Len = loc - 1
   WRITE(Cstr, 99001)(ctmp(i), i = 1, 18)

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(18A1)

END SUBROUTINE dtstrg


SUBROUTINE clnsft(Len, Iflg, Title, Olen, Decpla)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Len
   INTEGER, INTENT(IN) :: Iflg
   CHARACTER(1), INTENT(INOUT), DIMENSION(Len) :: Title
   INTEGER, INTENT(OUT) :: Olen
   INTEGER, INTENT(OUT) :: Decpla
   !
   ! Local variable declarations
   !
   CHARACTER(1), SAVE :: blnk, dot, zero
   CHARACTER(1), DIMENSION(132) :: buff
   INTEGER :: dotflg, i, is, k, l, tlen
   INTEGER, EXTERNAL :: strlnx
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine left justifies a string of characters within
   !     the buffer TITLE, counts number of non-blank characters,
   !     and counts number of decimal places.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - available length of character string
   !     IFLG   - 0 - don't delete trailing zeros
   !              1 - delete trailing zeros
   !     TITLE  -  character string
   !     OLEN   - actual length of character string
   !     DECPLA - number of decimal places

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA blnk/" "/, dot/"."/, zero/"0"/

   !     + + + END SPECIFICATIONS + + +

   tlen = Len
   IF (tlen > 132) tlen = 132
   i = 0
   Loop_1_3: DO
      i = i + 1
      IF (Title(i)/=blnk .OR. i >= tlen) THEN
         IF (Title(i) == blnk .AND. i == tlen) i = i + 1
         is = i
         !     found beginning of non-blanks

         IF (is <= tlen .AND. is/=1) THEN
            !       title not all blanks and not currently left justified.
            l = tlen - (is - 1)
            DO i = 1, tlen
               buff(i) = Title(i)
               Title(i) = blnk
            END DO
            DO i = 1, l
               k = is + i - 1
               Title(i) = buff(k)
            END DO
         END IF

         IF (Iflg == 1) THEN
            !       now eliminate trailing 0's and . and get length
            l = tlen + 1
            Olen = -9
            Loop_2_1: DO
               l = l - 1
               IF (Title(l) == dot) THEN
                  Title(l) = blnk
                  Olen = l - 1
               ELSE IF (Title(l) == zero) THEN
                  Title(l) = blnk
               ELSE IF (Title(l)/=blnk) THEN
                  Olen = l
               END IF
               IF (Olen >= 0) EXIT Loop_2_1
            END DO Loop_2_1
         ELSE
            !       just get length of string
            Olen = strlnx(tlen, Title)
         END IF

         IF (Olen > tlen) Olen = tlen

         !     count decimal places
         Decpla = 0
         i = 0
         dotflg = 0
         DO
            i = i + 1
            !         found decimal point
            IF (Title(i) == dot) dotflg = 1
            IF (dotflg/=0 .OR. i >= Olen) THEN

               IF (i < Olen) THEN
                  !       loop to count decimal places
                  Decpla = -1
                  Loop_3_2: DO
                     i = i + 1
                     Decpla = Decpla + 1
                     IF (Title(i) == blnk .OR. i >= tlen) THEN
                        IF (Title(i)/=blnk .AND. i == tlen) Decpla = Decpla + 1
                        EXIT Loop_3_2
                     END IF
                  END DO Loop_3_2
               END IF
               EXIT Loop_1_3
            END IF
         END DO
      END IF
   END DO Loop_1_3

END SUBROUTINE clnsft


SUBROUTINE logcyc(Pmin, Pmax, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(INOUT) :: Pmin
   REAL, INTENT(INOUT) :: Pmax
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: cmax, cycles, iplmn, iplmx
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine checks that the number of cycles for a log scale
   !     is appropriate and multiples of ten.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     PMIN   - minimum value on axis for log scale
   !     PMAX   - maximum value on axis for log scale
   !     RETCOD - 0 - ok, 1 - values changed to full cycles
   !              2 - too many cycles, minimum increased so only 7

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + END SPECIFICATIONS + + +

   Retcod = 0
   IF (Pmin < 1.0E-9) THEN
      Pmin = 1.0E-9
      Retcod = 1
   END IF
   IF (Pmax < 1.0E-7) THEN
      Pmax = 1.0E-7
      Retcod = 1
   END IF
   !     find even/smaller for min and even/larger for max
   IF (Pmin < 1.0) THEN
      iplmn = int(alog10(Pmin * 1.0001)) - 1
   ELSE IF (Pmin > 1.0) THEN
      iplmn = int(alog10(Pmin * 1.0001))
   ELSE
      iplmn = 0
   END IF
   IF (Pmax < 1.0) THEN
      iplmx = int(alog10(Pmax * 0.9999))
   ELSE IF (Pmax > 1.0) THEN
      iplmx = int(alog10(Pmax * 0.9999)) + 1
   ELSE
      iplmx = 0
   END IF
   !     maximum cycles for graphic devices
   cmax = 7
   cycles = iplmx - iplmn
   IF (cycles > cmax) THEN
      !       maximum of 7 cycles, minimum changed.
      Retcod = 2
      iplmn = iplmx - cmax
   END IF

   IF (abs((Pmax - 10.0**iplmx) / Pmax) > 0.001) Retcod = 1
   IF (abs((Pmin - 10.0**iplmn) / Pmin) > 0.001) Retcod = 1
   Pmax = 10.0**iplmx
   Pmin = 10.0**iplmn

END SUBROUTINE logcyc


FUNCTION rndlow(Px)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   REAL :: rndlow
   REAL, INTENT(IN) :: Px
   !
   ! Local variable declarations
   !
   INTEGER :: a
   REAL :: sign, x
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine sets values less than 1.0E-19 to 0.0 for the
   !     plotting routines for bug in DISSPLA/PR1ME.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITION + + +
   !     PX     - real number to be reset if less than 1.0E-19

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + END SPECIFICATIONS + + +

   sign = 1.0
   IF (Px < 0.0) sign = -1.0
   x = abs(Px)
   IF (x < 1.0E-19) THEN
      rndlow = 0.0
   ELSE
      a = int(alog10(x))
      rndlow = sign * 10.0**a
   END IF

END FUNCTION rndlow

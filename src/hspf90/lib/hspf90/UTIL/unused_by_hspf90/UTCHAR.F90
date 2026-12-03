! SUBROUTINE chdece was moved from '../UTCHAR.F90'
SUBROUTINE chdece(Len, Str, Rval, Errflg)
   USE hspf_numeric_constant_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert a character array to its real equivalent.  The
   !     real is expected to be right justified in STR.  For an
   !     invalid real, ERRFLG is set to 1.  Valid characters are
   !     '0' - '9', '+', '-', '.', 'D', and 'E'.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   CHARACTER(1), INTENT(IN), DIMENSION(Len) :: Str
   REAL, INTENT(INOUT) :: Rval
   INTEGER, INTENT(OUT) :: Errflg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - size of character array
   !     STR    - character array containing real value
   !     RVAL   - real value
   !     ERRFLG - flag indicating success of conversion
   !              0 - successful
   !              1 - unsuccessful

   !  + + + COMMON BLOCKS + + +
   !     numeric constants

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: errrea

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: chrdec

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL numini

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     may need to init maching dependent numeric constants (CONST.INC)
   CALL numini

   errrea = -R0max
   Rval = chrdec(Len, Str)
   Errflg = 0
   !       ivalid real
   IF (Rval <= errrea) Errflg = 1

END SUBROUTINE chdece


! SUBROUTINE chinte was moved from '../UTCHAR.F90'
SUBROUTINE chinte(Len, Str, Ival, Errflg)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert a character array to its integer equivalent.
   !     The integer is expected to be right justified in STR.
   !     For an invalid integer, ERRFLG is set to 1.
   !     Valid characters are '0' - '9', '+', and '-'.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   CHARACTER(1), INTENT(IN), DIMENSION(Len) :: Str
   INTEGER, INTENT(INOUT) :: Ival
   INTEGER, INTENT(OUT) :: Errflg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - size of character array
   !     STR    - character array containing an integer value
   !     IVAL   - integer value
   !     ERRFLG - flag indicating success of conversion
   !              0 - successful
   !              1 - unsuccessful

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: cdig
   INTEGER :: dig, i, sign

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chrdig

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Ival = 0
   Errflg = 0
   sign = 1
   i = 1
   Loop_1_1: DO
      cdig = Str(i)
      IF ((cdig == "-" .OR. cdig == "+" .OR. cdig == " ") .AND. Ival == 0) THEN
         !         replace blank, - sign, or + sign with a 0 if no number yet
         !           change sign
         IF (cdig == "-") sign = -1
         cdig = "0"
      END IF
      dig = chrdig(cdig)
      Ival = Ival * 10 + dig
      i = i + 1
      IF (i > Len .OR. dig < 0) THEN

         !       invalid integer
         IF (dig == -1) Errflg = 1

         Ival = Ival * sign
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE chinte


! FUNCTION cknblk was moved from '../UTCHAR.F90'
FUNCTION cknblk(Len, Cbuf)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Check character array CBUF for all blanks.  Return
   !     a zero if all blanks, otherwise return a one.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   CHARACTER(1), INTENT(IN), DIMENSION(Len) :: Cbuf

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +
   INTEGER :: cknblk

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !     + + + ARGUMENT DEFINITION + + +
   !     LEN    - size of character array
   !     CBUF   - character array

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   j = 0
   DO i = 1, Len
      IF (Cbuf(i)/=" ") j = 1
   END DO

   cknblk = j

END FUNCTION cknblk


! SUBROUTINE ctrstr was moved from '../UTCHAR.F90'
SUBROUTINE ctrstr(Len, Title)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Center the characters within the array TITLE.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   CHARACTER(1), INTENT(INOUT), DIMENSION(Len) :: Title

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - size of character array, 1 <= LEN <= 132
   !     TITLE  - character array

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), SAVE :: blnk

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: b, i, ie, is, j, k, l, tlen
   CHARACTER(1), DIMENSION(132) :: buff

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA blnk/" "/

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   tlen = Len
   IF (tlen > 132) tlen = 132
   i = 0
   Loop_1_1: DO
      i = i + 1
      IF (Title(i)/=blnk .OR. i >= tlen) THEN
         is = i
         !     found beginning of non-blanks

         i = tlen + 1
         DO
            i = i - 1
            IF (Title(i)/=blnk .OR. i <= 1) THEN
               ie = i
               !     found end of non-blanks

               IF (ie >= is) THEN
                  !       title not all blanks
                  l = ie - (is - 1)
                  b = (tlen - l) / 2
                  DO i = 1, tlen
                     buff(i) = Title(i)
                     Title(i) = blnk
                  END DO
                  DO i = 1, l
                     j = b + i
                     k = is + i - 1
                     Title(j) = buff(k)
                  END DO
               END IF
               EXIT Loop_1_1
            END IF
         END DO
      END IF
   END DO Loop_1_1

END SUBROUTINE ctrstr


! SUBROUTINE datchr was moved from '../UTCHAR.F90'
SUBROUTINE datchr(Yr, Mo, Dy, Olen, Dbuff)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Put a date into a character array.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Yr
   INTEGER, INTENT(IN) :: Mo
   INTEGER, INTENT(IN) :: Dy
   INTEGER, INTENT(INOUT) :: Olen
   CHARACTER(1), INTENT(OUT), DIMENSION(10) :: Dbuff

   !  + + + ARGUMENT DEFINITIONS + + +
   !     YR     - year
   !     MO     - month
   !     DY     - day
   !     OLEN   - actual output size of character array
   !     DBUFF  - output character array

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), SAVE :: blnk, slsh

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: just, len, loc

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA slsh, blnk/"/", " "/

   !  + + + EXTERNALS + + +
   EXTERNAL intchr, zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   just = 1
   loc = 1
   len = 10
   CALL zipc(len, blnk, Dbuff)
   len = 4
   CALL intchr(Yr, len, just, Olen, Dbuff(loc))
   loc = loc + Olen
   IF (Mo > 0 .AND. Mo < 13) THEN
      Dbuff(loc) = slsh
      loc = loc + 1
      len = 2
      CALL intchr(Mo, len, just, Olen, Dbuff(loc))
      loc = loc + Olen
      IF (Dy > 0 .AND. Dy < 32) THEN
         Dbuff(loc) = slsh
         loc = loc + 1
         len = 2
         CALL intchr(Dy, len, just, Olen, Dbuff(loc))
         loc = loc + Olen
      END IF
   END IF
   Olen = loc - 1

END SUBROUTINE datchr


! SUBROUTINE prtlin was moved from '../UTCHAR.F90'
SUBROUTINE prtlin(Date, Numdsn, Data, Wdth, Sgfd, Dpla, Thrsh, Olen, Tbuff)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert DATE and an array of real numbers into a character array.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT), DIMENSION(6) :: Date
   INTEGER, INTENT(IN) :: Numdsn
   REAL, INTENT(IN), DIMENSION(Numdsn) :: Data
   INTEGER, INTENT(IN) :: Wdth
   INTEGER, INTENT(IN) :: Sgfd
   INTEGER, INTENT(IN) :: Dpla
   REAL, INTENT(IN), DIMENSION(2) :: Thrsh
   INTEGER, INTENT(INOUT) :: Olen
   CHARACTER(1), INTENT(INOUT), DIMENSION(250) :: Tbuff

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DATE   - date
   !     NUMDSN - number of data values to output ( 1 <= NUMDSN <= 30 )
   !     DATA   - array of NUMDSN data values to be output
   !     WDTH   - output width ( <= 250 )
   !     SGFD   - significant digits for output
   !     DPLA   - number of decimal places for output
   !     THRSH  - limits for output
   !              (1) - minimum value
   !              (2) - maximum value
   !     OLEN   - actual number of characters output to TBUFF
   !     TBUFF  - output character array

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), SAVE :: blnk, star

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: errflg, i, id, ipos, j, just, len

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA blnk/" "/, star/"*"/

   !  + + + EXTERNALS + + +
   EXTERNAL datlst, decchr, decchx

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, Wdth
      Tbuff(i) = blnk
   END DO
   id = 23
   !     ID is position date end and data starts in ID+1
   just = 0
   ipos = 2
   CALL datlst(Date, Tbuff(ipos), Olen, errflg)

   IF (Date(3) < 10) THEN
      !       shift date string if day  < 10
      DO i = 1, 11
         j = id - i
         Tbuff(j) = Tbuff(j - 1)
      END DO
      Tbuff(11) = blnk
   END IF

   ipos = id
   len = (Wdth - 22) / Numdsn
   IF (len > 12) len = 12
   DO i = 1, Numdsn
      IF (Data(i) < Thrsh(1) .OR. Data(i) > Thrsh(2)) THEN
         !         DO 16 J = 2,LEN
         !           TBUFF(IPOS-2+J) = BLNK
         !16       CONTINUE
         Tbuff(ipos - 2 + len) = star
      ELSE IF (Dpla < 0) THEN
         CALL decchr(Data(i), len, just, Olen, Tbuff(ipos))
      ELSE
         CALL decchx(Data(i), len, Sgfd, Dpla, Tbuff(ipos))
      END IF
      ipos = ipos + len
   END DO
   Olen = ipos - 1

END SUBROUTINE prtlin


! SUBROUTINE prtlno was moved from '../UTCHAR.F90'
SUBROUTINE prtlno(Date, Numdsn, Data, Wdth, Sgfd, Dpla, Dtfg, Olen, Tbuff)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert DATE and an array of real numbers into a character array.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT), DIMENSION(6) :: Date
   INTEGER, INTENT(IN) :: Numdsn
   REAL, INTENT(IN), DIMENSION(Numdsn) :: Data
   INTEGER, INTENT(IN) :: Wdth
   INTEGER, INTENT(IN) :: Sgfd
   INTEGER, INTENT(IN) :: Dpla
   INTEGER, INTENT(IN), DIMENSION(Numdsn) :: Dtfg
   INTEGER, INTENT(INOUT) :: Olen
   CHARACTER(1), INTENT(INOUT), DIMENSION(250) :: Tbuff

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DATE   - date
   !     NUMDSN - number of data values to output ( 1 <= NUMDSN <= 30 )
   !     DATA   - array of NUMDSN data values to be output
   !     WDTH   - output width ( <= 250 )
   !     SGFD   - significant digits for output
   !     DPLA   - number of decimal places for output
   !     DTFG   - array of indicator flag to include data value
   !              0 - leave field blank
   !              1 - convert data to character
   !     OLEN   - actual number of characters output to TBUFF
   !     TBUFF  - output character array

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), SAVE :: blnk

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: errflg, i, id, ipos, j, just, len

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA blnk/" "/

   !  + + + EXTERNALS + + +
   EXTERNAL datlst, decchr, decchx, zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL zipc(Wdth, blnk, Tbuff)
   id = 23
   !     ID is position date end and data starts in ID+1
   just = 0
   ipos = 2
   CALL datlst(Date, Tbuff(ipos), Olen, errflg)

   IF (Date(3) < 10) THEN
      !       shift date string if day  < 10
      DO i = 1, 11
         j = id - i
         Tbuff(j) = Tbuff(j - 1)
      END DO
      Tbuff(11) = blnk
   END IF

   ipos = id
   len = (Wdth - 22) / Numdsn
   IF (len > 12) len = 12
   DO i = 1, Numdsn
      IF (Dtfg(i) == 0) THEN
         Tbuff(ipos - 2 + len) = blnk
      ELSE IF (Dpla < 0) THEN
         CALL decchr(Data(i), len, just, Olen, Tbuff(ipos))
      ELSE
         CALL decchx(Data(i), len, Sgfd, Dpla, Tbuff(ipos))
      END IF
      ipos = ipos + len
   END DO
   Olen = ipos - 1

END SUBROUTINE prtlno


! FUNCTION strlnx was moved from '../UTCHAR.F90'
FUNCTION strlnx(Npts, Buff)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Npts
   INTEGER :: strlnx
   CHARACTER(1), INTENT(IN), DIMENSION(Npts) :: Buff
   !
   ! Local variable declarations
   !
   CHARACTER(1), SAVE :: blnk
   INTEGER :: k, kb, ke
   !
   ! End of declarations
   !

   !     Return the number of characters in the array BUFF, including
   !     imbedded blanks and excluding leading and trailing blanks.
   !     A value of 1 is returned for all blanks.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NPTS   - size of the character array
   !     BUFF   - character array

   !     + + + LOCAL VARIABLES + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA blnk/" "/

   !     + + + END SPECIFICATIONS + + +

   k = 1
   Loop_1_1: DO WHILE (Buff(k) == blnk)
      k = k + 1
      IF (k > Npts) EXIT Loop_1_1
   END DO Loop_1_1
   kb = k - 1

   k = Npts
   Loop_1_2: DO WHILE (Buff(k) == blnk)
      k = k - 1
      IF (k < 1) EXIT Loop_1_2
   END DO Loop_1_2
   ke = k

   k = ke - kb
   IF (k <= 0) k = 1
   strlnx = k

END FUNCTION strlnx


! SUBROUTINE adcoma was moved from '../UTCHAR.F90'
SUBROUTINE adcoma(Len, Str)
   IMPLICIT NONE(TYPE, EXTERNAL)
   ! PARAMETER definitions
   INTEGER, PARAMETER :: MAXTMP = 50

   !  + + + PURPOSE + + +
   !     This routine places a comma(s) in the real number in the string
   !     every 3 digits.  String may include sign, decimal point, and
   !     decimal digits.  If there is not enough room in the string, the
   !     string is returned as it was entered.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   CHARACTER(1), INTENT(INOUT), DIMENSION(Len) :: Str

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - length of the string
   !     STR    - character string of a decimal number

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), SAVE :: blnk, dot, minus
   INTEGER, SAVE :: i1

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, idig, inew, iold, just, loc, neg, olen, shft
   CHARACTER(1), DIMENSION(MAXTMP) :: temp

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr, strfnd

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA minus/"-"/, dot/"."/, blnk/" "/, i1/1/

   !  + + + EXTERNALS + + +
   EXTERNAL copyc, lftstr, rhtstr, zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     check if right of left justified
   IF (Str(Len) == " ") THEN
      !       assume string was left justified
      just = 0
   ELSE
      just = 1
   END IF
   !     shift to left
   CALL lftstr(Len, Str)
   !     locate position of decimal point if any
   loc = strfnd(Len, Str, i1, dot)
   !     check for minus sign
   IF (Str(1) == minus) THEN
      neg = 1
   ELSE
      neg = 0
   END IF
   !     determine length of string
   olen = lenstr(Len, Str)
   !     reset LOC for cases of no decimal point
   IF (loc <= 0) loc = olen + 1
   !     determine number of commas needed, 10000 or greater
   shft = (loc - 2 - neg) / 3
   !     blank out temp buffer
   CALL zipc(MAXTMP, blnk, temp)

   IF (olen + shft <= Len) THEN
      !       sufficient room for commas
      IF (olen + shft <= MAXTMP) THEN
         !         sufficient room for temp buffer
         idig = 0
         DO i = 1, olen
            !           loop thru the character string, right to left
            !           IOLD is position in string without commas
            !           INEW is position in string with commas
            iold = olen - i + 1
            inew = iold + shft
            IF (iold >= loc) THEN
               !             found decimal digit or point, just shift over
               temp(inew) = Str(iold)
            ELSE IF (Str(iold) == "-") THEN
               !             INEW should be equal to IOLD because SHFT should be 0
               temp(inew) = Str(iold)
            ELSE IF (idig < 3) THEN
               !             within cluster of 3, not ready to add comma
               temp(inew) = Str(iold)
               !             count digits
               idig = idig + 1
            ELSE
               !             must be time to add a comma, IDIG = 3
               temp(inew) = ","
               temp(inew - 1) = Str(iold)
               idig = 1
               shft = shft - 1
            END IF
         END DO

         !         replace with new string
         CALL copyc(Len, temp, Str)
         !           was right justified and blank spaces remain
         !           so right justify
         IF (just == 1 .AND. Len > shft + olen) CALL rhtstr(Len, Str)
      END IF
   END IF

END SUBROUTINE adcoma

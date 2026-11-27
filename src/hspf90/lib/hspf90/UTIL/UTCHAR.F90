!     utchar.f 2.1 9/4/91

MODULE hspf_numeric_format_functions
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INTERFACE fpart
      MODULE PROCEDURE fpart_real, fpart_real64
   END INTERFACE fpart


   INTERFACE nonzer
      MODULE PROCEDURE nonzer_real, nonzer_real64
   END INTERFACE nonzer


   INTERFACE nzfrac
      MODULE PROCEDURE nzfrac_real, nzfrac_real64
   END INTERFACE nzfrac


   INTERFACE rnop
      MODULE PROCEDURE rnop_real, rnop_real64
   END INTERFACE rnop
   PUBLIC :: fpart, nzfrac, rnop
CONTAINS
   REAL FUNCTION fpart_real(x)
      REAL, INTENT(IN) :: x
      fpart_real = abs(x) - abs(aint(x))
   END FUNCTION fpart_real


   REAL(KIND=REAL64) FUNCTION fpart_real64(x)
      REAL(KIND=REAL64), INTENT(IN) :: x
      fpart_real64 = abs(x) - abs(aint(x))
   END FUNCTION fpart_real64


   LOGICAL FUNCTION nonzer_real(x)
      REAL, INTENT(IN) :: x
      nonzer_real = x > 0.0
   END FUNCTION nonzer_real


   LOGICAL FUNCTION nonzer_real64(x)
      REAL(KIND=REAL64), INTENT(IN) :: x
      nonzer_real64 = x > 0.0
   END FUNCTION nonzer_real64


   LOGICAL FUNCTION nzfrac_real(x)
      REAL, INTENT(IN) :: x
      nzfrac_real = nonzer(fpart(x))
   END FUNCTION nzfrac_real


   LOGICAL FUNCTION nzfrac_real64(x)
      REAL(KIND=REAL64), INTENT(IN) :: x
      nzfrac_real64 = nonzer(fpart(x))
   END FUNCTION nzfrac_real64


   REAL FUNCTION rnop_real(x)
      REAL, INTENT(IN) :: x
      rnop_real = x
   END FUNCTION rnop_real


   REAL(KIND=REAL64) FUNCTION rnop_real64(x)
      REAL(KIND=REAL64), INTENT(IN) :: x
      rnop_real64 = x
   END FUNCTION rnop_real64
END MODULE hspf_numeric_format_functions

SUBROUTINE carvar(Lena, Cary, Lenv, Cvar)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert a character*1 array of size LENA
   !     to a character variable of length LEN.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lena
   CHARACTER(1), INTENT(IN), DIMENSION(Lena) :: Cary
   INTEGER, INTENT(IN) :: Lenv
   CHARACTER(*), INTENT(OUT) :: Cvar

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LENA   - size of input character*1 array
   !     CARY   - input character array of size LENA
   !     LENV   - length of output character variable
   !     CVAR   - output character variable of length LENV

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), SAVE :: blnk

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: l, l1

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA blnk/" "/

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Lena >= Lenv) THEN
      !       copy input array to output string, truncate if necessary
      DO l = 1, Lenv
         Cvar(l:l) = Cary(l)
      END DO
   ELSE
      !       copy input array to output string, pad with blanks as needed
      DO l = 1, Lena
         Cvar(l:l) = Cary(l)
      END DO
      l1 = Lena + 1
      DO l = l1, Lenv
         Cvar(l:l) = blnk
      END DO
   END IF

END SUBROUTINE carvar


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


FUNCTION chkstr(Len, Nstr, Str1, Str2)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Len
   INTEGER, INTENT(IN) :: Nstr
   INTEGER :: chkstr
   CHARACTER(1), INTENT(IN), DIMENSION(Len) :: Str1
   CHARACTER(1), INTENT(IN), DIMENSION(Len, Nstr) :: Str2
   !
   ! Local variable declarations
   !
   INTEGER :: i, j, mat
   !
   ! End of declarations
   !

   !     Search thru STR2 for a match to the character array STR1.
   !     Return the array location of the match, or a zero if there
   !     is no match.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - size of character array
   !     NSTR   - number of strings to be compared
   !     STR1   - character array of size LEN to search for
   !     STR2   - character array of size LEN,NSTR
   !              to be searched for a match

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   chkstr = 0
   j = 1

   100 i = 1
   mat = 1
   Loop_1_1: DO
      IF (Str1(i)/=Str2(i, j)) mat = 0
      i = i + 1
      IF (i > Len .OR. mat/=1) THEN
         IF (mat == 1) chkstr = j
         j = j + 1
         IF (j > Nstr .OR. chkstr/=0) EXIT Loop_1_1
         GOTO 100
      END IF
   END DO Loop_1_1

END FUNCTION chkstr


SUBROUTINE chrchr(Len, Str1, Str2)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Copy LEN characters from array STR1 to array STR2.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   CHARACTER(1), INTENT(IN), DIMENSION(Len) :: Str1
   CHARACTER(1), INTENT(OUT), DIMENSION(Len) :: Str2

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - size of character arrays
   !     STR1   - input character array
   !     STR2   - output character array

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, Len
      Str2(i) = Str1(i)
   END DO

END SUBROUTINE chrchr


FUNCTION chrdec(Len, Str)
   USE hspf_numeric_format_functions, ONLY: rnop
   USE hspf_numeric_constant_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert a character array to its real equivalent.  Return
   !     a -R0MAX for an invalid array.  The real is expected to
   !     be right justified in the array.  Leading blanks are ignored.
   !     Trailing blanks are treated as a zero.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   CHARACTER(1), INTENT(IN), DIMENSION(Len) :: Str

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - size of array
   !     STR    - character array containing a real value

   !  + + + COMMON BLOCKS + + +
   !     numeric constants

   !  + + + SAVES + + +
   INTEGER, DIMENSION(6, 6), SAVE :: chkord

   !  + + + LOCAL VARIABLES + + +
   REAL :: decsgn, errrea, expon, expsgn, frc, sum, ten, tval
   CHARACTER(1) :: dig
   INTEGER :: erflg, expflg, frcflg, kind, okind, pos
   !  + + + FUNCTIONS + + +
   REAL :: chrdec
   INTEGER, EXTERNAL :: chrdig

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   !                   DOWN OKIND, ACROSS KIND
   DATA chkord/1, 2, 0, 4, 0, 6, 1, 2, 0, 4, 0, 6, 1, 2, 3, 0, 0, 6, 0, 0, 3, 4, 0, 6, 1, 2, 0, 0, &
         & 0, 6, 0, 0, 0, 0, 0, 0/

   !  + + + EXTERNALS + + +
   EXTERNAL numini

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     may need to init maching dependent numeric constants (CONST.INC)
   CALL numini

   errrea = -R0max
   erflg = 0
   expflg = 0
   frcflg = 0
   okind = 6
   pos = 1
   expsgn = 1.0
   decsgn = 1.0
   ten = 10.0
   frc = 1.0
   sum = 0.0
   expon = 0.0

   100 dig = Str(pos)
   kind = 0
   IF (dig == "+") kind = 1
   IF (dig == "-") kind = 2
   IF (dig == ".") kind = 3
   IF (dig == "d" .OR. dig == "D" .OR. dig == "e" .OR. dig == "E") kind = 4
   !       treat a blank as a zero
   IF (dig == " ") THEN
      IF (okind == 6) THEN
         !           leading blank
         kind = 6
      ELSE
         !           not a leading blank - assume zero
         kind = 5
         tval = 0
      END IF
   END IF

   IF (kind == 0) THEN
      tval = chrdig(dig)
      IF (tval >= 0.0) kind = 5
   END IF

   IF (kind == 0) THEN
      erflg = 5
   ELSE
      erflg = chkord(kind, okind)
   END IF
   Loop_1_1: DO

      IF (erflg/=0) THEN
         !         this is a quick exit
         chrdec = errrea
         RETURN
      END IF

      SELECT CASE (kind)
      CASE (1)
      CASE (2)

         !         process a minus sign
         IF (expflg == 0) THEN
            decsgn = -1.0
         ELSE
            expsgn = -1.0
         END IF
      CASE (3)

         !         process a decimal point
         IF (expflg == 1) THEN
            erflg = 3
            CYCLE
         END IF

         !         no fractional exponents allowed
         IF (frcflg == 1) THEN
            erflg = 3
            CYCLE
         END IF

         !         no double decimal point
         frcflg = 1
      CASE (4)

         !         process an exponent (E, e, D, or d)
         IF (expflg == 1) THEN
            erflg = 4
            CYCLE
         END IF

         !         no double exponent
         expflg = 1
      CASE (5)

         !         process a number
         IF (expflg/=0) THEN
            expon = (expon * ten) + tval
         ELSE IF (frcflg == 0) THEN
            sum = (sum * ten) + tval
         ELSE
            frc = frc / ten
            frc = rnop(frc)
            sum = sum + (frc * tval)

            !         process a leading blank
         END IF
      CASE (6)

         !         process a plus sign
      END SELECT
      EXIT Loop_1_1
   END DO Loop_1_1

   !       repeat until finished
   okind = kind
   pos = pos + 1
   IF (pos <= Len) GOTO 100
   chrdec = decsgn * sum * ten**(expsgn * expon)

END FUNCTION chrdec


FUNCTION chrdpr(Len, Str)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE hspf_numeric_constant_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert a character array to its double precision equivalent.
   !     Return a -D0MAX for an invalid array.  The double precision
   !     is expected to be right justified in the array.  Leading blanks
   !     are ignored.  Trailing blanks are treated as a zero.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   CHARACTER(1), INTENT(IN), DIMENSION(Len) :: Str

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - size of array
   !     STR    - character array containing a real value

   !  + + + COMMON BLOCKS + + +
   !     numeric constants

   !  + + + SAVES + + +
   INTEGER, DIMENSION(6, 6), SAVE :: chkord

   !  + + + LOCAL VARIABLES + + +
   REAL(KIND=REAL64) :: decsgn, expon, expsgn, frc, sum, ten, tval
   CHARACTER(1) :: dig
   INTEGER :: erflg, expflg, frcflg, kind, okind, pos
   REAL(KIND=REAL64) :: errrea

   !  + + + FUNCTIONS + + +
   REAL(KIND=REAL64) :: chrdpr
   INTEGER, EXTERNAL :: chrdig

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   !                   DOWN OKIND, ACROSS KIND
   DATA chkord/1, 2, 0, 4, 0, 6, 1, 2, 0, 4, 0, 6, 1, 2, 3, 0, 0, 6, 0, 0, 3, 4, 0, 6, 1, 2, 0, 0, &
         & 0, 6, 0, 0, 0, 0, 0, 0/

   EXTERNAL numini

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     may need to init maching dependent numeric constants (CONST.INC)
   CALL numini

   errrea = -D0max
   erflg = 0
   expflg = 0
   frcflg = 0
   okind = 6
   pos = 1
   expsgn = 1.0
   decsgn = 1.0
   ten = 10.0
   frc = 1.0
   sum = 0.0
   expon = 0.0

   100 dig = Str(pos)
   kind = 0
   IF (dig == "+") kind = 1
   IF (dig == "-") kind = 2
   IF (dig == ".") kind = 3
   IF (dig == "d" .OR. dig == "D" .OR. dig == "e" .OR. dig == "E") kind = 4
   !       treat a blank as a zero
   IF (dig == " ") THEN
      IF (okind == 6) THEN
         !           leading blank
         kind = 6
      ELSE
         !           not a leading blank - assume zero
         kind = 5
         tval = 0
      END IF
   END IF

   IF (kind == 0) THEN
      tval = chrdig(dig)
      IF (tval >= 0.0) kind = 5
   END IF

   IF (kind == 0) THEN
      erflg = 5
   ELSE
      erflg = chkord(kind, okind)
   END IF
   Loop_1_1: DO

      IF (erflg/=0) THEN
         !         this is a quick exit
         chrdpr = errrea
         RETURN
      END IF

      SELECT CASE (kind)
      CASE (1)
      CASE (2)

         !         process a minus sign
         IF (expflg == 0) THEN
            decsgn = -1.0
         ELSE
            expsgn = -1.0
         END IF
      CASE (3)

         !         process a decimal point
         IF (expflg == 1) THEN
            erflg = 3
            CYCLE
         END IF

         !         no fractional exponents allowed
         IF (frcflg == 1) THEN
            erflg = 3
            CYCLE
         END IF

         !         no double decimal point
         frcflg = 1
      CASE (4)

         !         process an exponent (E, e, D, or d)
         IF (expflg == 1) THEN
            erflg = 4
            CYCLE
         END IF

         !         no double exponent
         expflg = 1
      CASE (5)

         !         process a number
         IF (expflg/=0) THEN
            expon = (expon * ten) + tval
         ELSE IF (frcflg == 0) THEN
            sum = (sum * ten) + tval
         ELSE
            frc = frc / ten
            sum = sum + (frc * tval)

            !         process a leading blank
         END IF
      CASE (6)

         !         process a plus sign
      END SELECT
      EXIT Loop_1_1
   END DO Loop_1_1

   !       repeat until finished
   okind = kind
   pos = pos + 1
   IF (pos <= Len) GOTO 100
   chrdpr = decsgn * sum * ten**(expsgn * expon)

END FUNCTION chrdpr


SUBROUTINE chrdel(Len, Pos, String)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Delete the character in array position POS and shift
   !     the rest of the array left one position.  The last
   !     character in the array is set to blank.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   INTEGER, INTENT(IN) :: Pos
   CHARACTER(1), INTENT(INOUT), DIMENSION(Len) :: String

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - size of character array
   !     POS    - array position of the character to be deleted from STRING
   !     STRING - character array of size LEN

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Pos < Len) THEN
      !       no problem with array dimensions
      DO i = Pos, Len - 1
         String(i) = String(i + 1)
      END DO
      String(Len) = " "
   ELSE IF (Pos == Len) THEN
      !       just delete last character
      String(Len) = " "
   END IF

END SUBROUTINE chrdel


FUNCTION chrdig(Chr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: chrdig
   CHARACTER(1), INTENT(IN) :: Chr
   !
   ! Local variable declarations
   !
   INTEGER :: i
   CHARACTER(1), DIMENSION(10), SAVE :: tdig
   !
   ! End of declarations
   !

   !     Convert a single character to an integer. Valid characters
   !     are '0' - '9'.  Return -1 for an invalid character.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     CHR    - a single character

   !     + + + LOCAL VARIABLES + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA tdig/"0", "1", "2", "3", "4", "5", "6", "7", "8", "9"/

   !     + + + END SPECIFICATIONS + + +

   chrdig = -1
   i = 1
   Loop_1_1: DO
      IF (Chr == tdig(i)) chrdig = i - 1
      i = i + 1
      IF (chrdig/=-1 .OR. i > 10) EXIT Loop_1_1
   END DO Loop_1_1

END FUNCTION chrdig


SUBROUTINE chrins(Len, Col, Char, String)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Insert the character CHAR into position COL in the
   !     array STRING.  First shift the characters in
   !     positions COL thru LEN-1 one position to the right.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   INTEGER, INTENT(IN) :: Col
   CHARACTER(1), INTENT(IN) :: Char
   CHARACTER(1), INTENT(INOUT), DIMENSION(Len) :: String

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - output length of character string
   !     COL    - position in STRING that CHAR is to be inserted
   !     CHAR   - character to be inserted in STRING
   !     STRING - character string

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Col == Len) THEN
      !       just fill last position
      String(Len) = Char
   ELSE IF (Col == 1 .AND. Len == 2) THEN
      !       trap weird dimension case
      String(2) = String(1)
      String(1) = Char
   ELSE
      !       all ok
      DO i = Col, Len - 1
         j = Len + Col - i - 1
         String(j + 1) = String(j)
      END DO
      String(Col) = Char
   END IF

END SUBROUTINE chrins


FUNCTION chrint(Len, Str)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert a character array to its integer equivalent.  Return
   !     a 0 for an invalid array.  The integer is expected to be
   !     right justified in the array.  Leading blanks are ignored.
   !     Trailing blanks are treated as a zero.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER :: Len
   CHARACTER(1), DIMENSION(Len) :: Str

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - size of character array
   !     STR    - character array containing an integer value

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: errint

   !  + + + FUNCTIONS + + +
   INTEGER :: chrint
   INTEGER, EXTERNAL :: crinte

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   errint = 0
   chrint = crinte(errint, Len, Str)

END FUNCTION chrint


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


SUBROUTINE copyc(Len, Zip, X)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Copy the character array ZIP of size LEN to
   !     the character array X of size LEN.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   CHARACTER(1), INTENT(IN), DIMENSION(Len) :: Zip
   CHARACTER(1), INTENT(OUT), DIMENSION(Len) :: X

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - size of character arrays
   !     ZIP    - input character array
   !     X      - output character array

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: l

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO l = 1, Len
      X(l) = Zip(l)
   END DO

END SUBROUTINE copyc


FUNCTION crinte(Errint, Len, Str)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert a character array to its integer equivalent.
   !     The integer is expected to be right justified in STR.
   !     For an invalid integer, return ERRINT.  Valid characters
   !     are '0' - '9', '+', '-', '.', 'D', and 'E'.  Leading
   !     blanks are ignored.  Trailing blanks are treated as 0.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER(KIND=INT32), INTENT(IN) :: Len
   INTEGER(KIND=INT32), INTENT(IN) :: Errint
   CHARACTER(1), INTENT(IN), DIMENSION(Len) :: Str

   !  + + + ARGUMENT DEFINITIONS + + +
   !     ERRINT - value to be returned fo an invalid array
   !     LEN    - size of character array
   !     STR    - character array containing an integer value

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: cdig
   INTEGER :: dig, i, itmp, sign
   LOGICAL :: nearmax

   !  + + + FUNCTIONS + + +
   INTEGER :: crinte
   INTEGER, EXTERNAL :: chrdig

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   itmp = 0
   sign = 1
   i = 0
   nearmax = .FALSE.
   Loop_1_1: DO
      i = i + 1
      cdig = Str(i)
      !       replace a blank with a zero
      IF ((cdig == "-" .OR. cdig == "+" .OR. cdig == " ") .AND. itmp == 0) THEN
         !         replace blank, - sign, or + sign with a 0 if no number yet
         !           change sign
         IF (cdig == "-") sign = -1
         cdig = "0"
      END IF
      dig = chrdig(cdig)
      IF (nearmax) THEN
         IF ((dig > 8) .OR. (dig == 8 .AND. sign == 1)) THEN
            !            the last digit cannot be greater than 8, and it can only
            !            be 8 if the number is negative.
            i = i - 1
            EXIT Loop_1_1
         END IF
      END IF
      itmp = itmp * 10 + dig
      IF (i < Len .AND. dig >= 0) THEN
         IF (itmp == 214748364) THEN
            !            right at the border, an additional digit may be possible
            nearmax = .TRUE.
         ELSE IF (itmp > 214748364) THEN
            !            no room for another digit, no matter what it is
            EXIT Loop_1_1
         END IF
         CYCLE
      END IF
      EXIT Loop_1_1
   END DO Loop_1_1

   IF (dig == -1 .OR. i < Len) THEN
      !       bad conversion
      crinte = Errint
   ELSE
      !       ok conversion
      crinte = itmp * sign
   END IF

END FUNCTION crinte


FUNCTION crintx(Len, Str)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert a character array to its integer equivalent.
   !     The integer is expected to be right justified in STR.
   !     For an invalid integer, -999 is returned.  Valid characters
   !     are '0' - '9', '+', and '-' .  Leading blanks are ignored.
   !     Trailing blanks are treated as 0.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER :: Len
   CHARACTER(1), DIMENSION(Len) :: Str

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - size of character array
   !     STR    - character array

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: errint

   !  + + + FUNCTIONS + + +
   INTEGER :: crintx
   INTEGER, EXTERNAL :: crinte

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   errint = -999
   crintx = crinte(errint, Len, Str)

END FUNCTION crintx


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


SUBROUTINE cvarar(Lenv, Cvar, Lena, Cary)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert a character variable of length LENV to
   !     a character array of size LENA.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lenv
   CHARACTER(*), INTENT(IN) :: Cvar
   INTEGER, INTENT(IN) :: Lena
   CHARACTER(1), INTENT(OUT), DIMENSION(Lena) :: Cary

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LENV   - length of input character variable
   !     CVAR   - input character variable of length LENV
   !     LENA   - size of output character array
   !     CARY   - output character array of size LENA

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), SAVE :: blnk

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: l, l1

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA blnk/" "/

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Lenv >= Lena) THEN
      !       copy variable to array, truncate if needed
      DO l = 1, Lena
         Cary(l) = Cvar(l:l)
      END DO
   ELSE
      !       copy variable to array, padding with blanks
      DO l = 1, Lenv
         Cary(l) = Cvar(l:l)
      END DO
      l1 = Lenv + 1
      DO l = l1, Lena
         Cary(l) = blnk
      END DO
   END IF

END SUBROUTINE cvarar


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


SUBROUTINE datlst(Date, Dstrng, Len, Errcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Put DATE into the character array DSTRNG in the
   !     format 1986 FEB. 14 10:30:00.  If hours, minutes,
   !     and seconds are all zero, the format is 1986 FEB. 14.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT), DIMENSION(6) :: Date
   CHARACTER(1), INTENT(OUT), DIMENSION(21) :: Dstrng
   INTEGER, INTENT(INOUT) :: Len
   INTEGER, INTENT(INOUT) :: Errcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DATE   - date
   !     DSTRNG - output character array
   !     LEN    - actual number of characters output to character array
   !     ERRCOD - flag indicating valid date
   !              0 - valid date
   !              1 - invalid year
   !              2 - invalid month
   !              3 - invalid day
   !              4 - invalid hour
   !              5 - invalid minute
   !              6 - invalid second
   !              the ERRCOD for the smallest invalid date element is
   !              returned, if day and hour are both invalid, a 4 is
   !              returned

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), SAVE :: blnk
   CHARACTER(1), DIMENSION(39), SAVE :: mochar

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: j, just, loc, mo, olen

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daymon

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA mochar/"J", "A", "N", "F", "E", "B", "M", "A", "R", "A", "P", "R", "M", "A", "Y", "J", &
         & "U", "N", "J", "U", "L", "A", "U", "G", "S", "E", "P", "O", "C", "T", "N", "O", "V", "D"&
         , &
         &"E", "C", "E", "R", "R"/
   DATA blnk/" "/

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, intchr, zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     check values
   j = 21
   CALL zipc(j, blnk, Dstrng)
   Errcod = 0

   IF (Date(1) <= 0 .OR. Date(1) > 2100) Errcod = 1
   IF (Date(2) <= 0 .OR. Date(2) > 12) Errcod = 2

   IF (Errcod == 0) THEN
      IF (Date(3) <= 0 .OR. Date(3) > daymon(Date(1), Date(2))) Errcod = 3
      IF (Date(4) < 0 .OR. Date(4) > 24) Errcod = 4
      IF (Date(5) < 0 .OR. Date(5) > 60) Errcod = 5
      IF (Date(6) < 0 .OR. Date(6) > 60) Errcod = 6

   END IF
   IF (Errcod == 0) THEN

      !       put date in character array
      !       add year
      just = 1
      Len = 4
      loc = 1
      IF (Date(1) > 9999 .OR. Date(1) < -999) Date(1) = 9999
      CALL intchr(Date(1), Len, just, olen, Dstrng(loc))
      loc = loc + olen + 1

      !       add month
      Len = 3
      mo = 3 * (Date(2) - 1) + 1
      IF (mo < 1 .OR. mo > 34) mo = 37
      CALL chrchr(Len, mochar(mo), Dstrng(loc))
      loc = loc + Len + 1

      !       add day
      Len = 2
      IF (Date(3) > 99 .OR. Date(3) < -9) Date(3) = 99
      CALL intchr(Date(3), Len, just, olen, Dstrng(loc))
      loc = loc + olen + 1

      !       add hour
      IF (Date(4) + Date(5) + Date(6) > 0) THEN
         Len = 2
         IF (Date(4) > 99 .OR. Date(4) < 0) Date(4) = 99
         IF (Date(4) < 10) Len = 1
         IF (Len == 1) THEN
            Dstrng(loc) = "0"
            loc = loc + 1
         END IF
         CALL intchr(Date(4), Len, just, olen, Dstrng(loc))
         loc = loc + olen

         !         add colon
         Dstrng(loc) = ":"
         loc = loc + 1

         !         add minute
         Len = 2
         IF (Date(5) > 99 .OR. Date(5) < 0) Date(5) = 99
         IF (Date(5) < 10) Len = 1
         IF (Len == 1) THEN
            Dstrng(loc) = "0"
            loc = loc + 1
         END IF
         CALL intchr(Date(5), Len, just, olen, Dstrng(loc))
         loc = loc + olen

         !         add colon
         Dstrng(loc) = ":"
         loc = loc + 1

         !         add second
         Len = 2
         IF (Date(6) > 99 .OR. Date(6) < 0) Date(6) = 99
         IF (Date(6) < 10) Len = 1
         IF (Len == 1) THEN
            Dstrng(loc) = "0"
            loc = loc + 1
         END IF
         CALL intchr(Date(6), Len, just, olen, Dstrng(loc))
         loc = loc + olen + 1
      END IF
      Len = loc - 2
   END IF

END SUBROUTINE datlst


SUBROUTINE decchr(Reain, Length, Just, Jlen, Str)
   USE hspf_numeric_format_functions, ONLY: fpart, &
         nzfrac, &
         rnop
   USE hspf_numeric_constant_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This routine converts a real number to a character string.
   !     The number is right justified in the string if the flag
   !     JUST is zero or if the number requires an exponent,
   !     otherwise it is left justified.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Reain
   INTEGER, INTENT(IN) :: Length
   INTEGER, INTENT(INOUT) :: Just
   INTEGER, INTENT(INOUT) :: Jlen
   CHARACTER(1), INTENT(OUT), DIMENSION(Length) :: Str

   !  + + + ARGUMENT DEFINITIONS + + +
   !     REAIN  - real value to be converted to a character string
   !     LENGTH - available length for output character string
   !     JUST   - output justification
   !              0 - right justified
   !              1 - left justified
   !              will be forced to 0 if an exponent is required
   !     JLEN   - actual length of output character string
   !     STR    - output character string

   !  + + + COMMON BLOCKS + + +
   !     numeric constants

   !  + + + SAVES + + +
   CHARACTER(1), SAVE :: blnk, point, star, zero
   INTEGER, SAVE :: i0, i1, i2

   !  + + + LOCAL VARIABLES + + +
   REAL :: artmp, maxfix, minfix, r1, r2, r3, rsub, x
   CHARACTER(1), DIMENSION(79) :: buf
   CHARACTER(79) :: bufstr
   INTEGER :: exdigs, expo, fdigs, i, j, k, klen, l, m, nocnt, prec, whdigs
   LOGICAL :: float, frac, kill, neg, nofit
   CHARACTER(12) :: fmt
   CHARACTER(1), DIMENSION(12) :: fmtbuf
   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(buf, bufstr)
   EQUIVALENCE(fmt, fmtbuf)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: rwdigs

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0, i1, i2, zero, blnk, point, star/0, 1, 2, "0", " ", ".", "*"/

   !  + + + EXTERNALS + + +
   EXTERNAL intchr, numini

   !     + + + LOCAL DEFINITIONS + + +
   !     NOCNT  - for real values less than 1.0, NOCNT is the number of
   !              zeros immediately following the decimal point (which
   !              "don't count" in terms of the number of significant
   !              digits representable by the machine); for real values
   !              greater than or equal to 1.0, NOCNT = 0

   !     number of Whole DIGitS - for X > 0;
   !     double precision needed in the following to ensure correct calc.
   !     of log for DG/UX
   !myg  WDIGS(X)  = int(log10(DBLE(X*RP1MIN))) + 1
   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     may need to init machine-dependent numeric constants (CONST.INC)
   CALL numini

   !     save time with the common case of REAIN .eq. 0
   IF (abs(Reain) > R0min) THEN

      !        the number of decimal digits of precision offered can be found
      !        in the variable RPREC of the ICONST common block.
      prec = RPrec

      !        is the number negative?  set NEG and define MAXFIX/MINFIX
      IF (Reain < 0.0) THEN
         neg = .TRUE.
         maxfix = 10.0**(Length - 1)
         minfix = 1.0 / 10.0**(Length - 1)
      ELSE
         neg = .FALSE.
         maxfix = 10.0**Length
         minfix = 1.0 / 10.0**Length
      END IF

      !        this copy of the absolute value of the number is used frequently
      artmp = abs(Reain)

      !        using scientific notation, how many digits will be in the exponent?
      !        the answer will be in EXDIGS.
      r1 = log10(artmp * RP1min)
      !        (RNOP must be used to keep Ryan/McFarland optimization from causing
      !        problems.  If RNOP is not used, and RM optimization is turned on,
      !        then R1 is left on the stack as an 80-bit number instead of being
      !        popped and pushed.)
      r1 = rnop(r1)
      expo = int(r1)
      IF (r1 < 0.0) THEN
         IF (nzfrac(r1)) expo = expo - 1
      END IF
      IF (expo == 0) THEN
         exdigs = 1
      ELSE
         exdigs = int(log10(real(iabs(expo)) * RP1min)) + 1
      END IF

      !        how many digits in the whole part of the number?
      IF (artmp >= 1.0) THEN
         whdigs = rwdigs(artmp)
      ELSE
         !           one digit to allow room for 0
         whdigs = 1
      END IF

      IF (artmp < minfix .OR. artmp > maxfix .OR. whdigs > prec) THEN
         !           use scientific notation
         float = .FALSE.
         !           force right justification with scientific notation
         Just = 0
      ELSE
         !           use floating point notation
         float = .TRUE.
         !           does the number have a non-zero fractional part?
         frac = nzfrac(Reain)
         !           here, in the context of a floating point number, EXDIGS is
         !           a count of EXtra whole DIGits (not digits in the exponent).
         exdigs = 0
         nocnt = 0
         IF (frac) THEN
            !              if the fractional part were rounded, would the number of
            !              of whole digits increase?  (EXtra whole DIGitS)
            IF (anint(fpart(Reain)) > 0.0) THEN
               !                  IF ((ARTMP+1.0) .GE. 1.0) THEN
               IF (rwdigs(artmp + 1.0) > whdigs) exdigs = 1
               !                  END IF
            END IF
            IF (artmp < 1.0) THEN
               !                 since there is a non-zero fractional part (FRAC = TRUE),
               !                 and the absolute value of the number is less than 1.0,
               !                 how many consecutive zeros immediately follow the decimal
               !                 point?  The NOCNT (no count) zeros don't count against the
               !                 precision available.
               r1 = abs(log10(artmp * RP1min))
               IF (nzfrac(r1)) THEN
                  nocnt = int(r1)
               ELSE
                  nocnt = int(r1) - 1
               END IF
            END IF
         END IF
      END IF

      IF (float) THEN
         !           using floating point notation
         rsub = Reain

         !           first, assume it's not negative, taking into account the '.':
         fdigs = Length - (whdigs + 1)
         IF (fdigs - nocnt > prec) fdigs = prec + nocnt
         !           if it is negative, there will be less room for fractional digits
         IF (neg) fdigs = fdigs - 1
         !           if the number of WHole digits is one, it might just be a zero
         !           in which case, for purposes of precision, we can consider the
         !           number of whole digits to be zero.
         IF (whdigs == 1) THEN
            !              if the whole number IS a zero, then maybe it would be better
            !              to add an extra digit of precision to the fraction rather than
            !              display the zero whole number.  However, don't do this if
            !              the precision would be exceeded.
            IF (aint(artmp) <= 0.0 .AND. fdigs < prec + nocnt) THEN
               whdigs = 0
               !                 we could just add that extra digit of precision to the
               !                 fraction, but if it's just zero too, it looks better to
               !                 keep the zero to the left of the decimal.
               IF (frac) THEN
                  !                    r1 gets the number that we had planned to display, but
                  !                    raised to a power of 10 such that it is a whole number.
                  r1 = anint(artmp * 10.0**fdigs)
                  !                    r2 gets a fraction representing digits which we had
                  !                    not planned to display and r3 is that fraction times 10.
                  r2 = (artmp * 10.0**fdigs) - r1
                  r3 = r2 * 10
                  !                    now, if 1) the number we were not going to display is,
                  !                    when rounded, non-zero, or if 2) the number passed in
                  !                    is negative, but everything we had planned on displaying
                  !                    was zero, then we add the extra digit of precision.
                  !                    in the first case, we just end up dropping the zero to
                  !                    the left of the decimal and adding an extra digit of
                  !                    precision; in the second case, the extra digit of
                  !                    precision is added only if the digits that were to be
                  !                    displayed previously were all zeros and the number
                  !                    itself is negative, so if the extra digit is zero, it
                  !                    is displayed to make up for the fact that the negative
                  !                    sign (for which room has been given) won't be displayed,
                  !                    but if the extra digit is non-zero, the negative sign
                  !                    will be displayed and the zero before the decimal will
                  !                    be lost.
                  IF (nint(r3)/=0 .OR. (neg .AND. r1 <= 1.0E-20)) fdigs = fdigs + 1
               END IF
               !                 if nocnt, the number of zero digits immediately
               !                 following the decimal point (which don't count against the
               !                 number of digits of precision representable by the machine),
               !                 is greater than zero (this can only be the case if the
               !                 absolute value of the number is less than one, as here)
               !                 then we must ensure that the number of digits displayed
               !                 does not exceed the actual machine precision
            END IF
         END IF

         IF ((whdigs + fdigs - nocnt) > prec) fdigs = prec - whdigs + nocnt

         nofit = .FALSE.
         fmt = "(F  .  )"
         IF (fdigs > 0) THEN
            !               expensive internal write replaced, but this is what it did
            !               WRITE(FMT,96) LENGTH,FDIGS
            CALL intchr(Length, i2, i0, klen, fmtbuf(3))
            CALL intchr(fdigs, i2, i0, klen, fmtbuf(6))
         ELSE IF (fdigs == 0) THEN
            rsub = anint(rsub)
            !               expensive internal write replaced, but this is what it did
            !               WRITE(FMT,96) LENGTH,FDIGS
            CALL intchr(Length, i2, i0, klen, fmtbuf(3))
            CALL intchr(fdigs, i2, i0, klen, fmtbuf(6))
         ELSE IF (fdigs == -1) THEN
            rsub = anint(rsub)
            fdigs = 0
            !               expensive internal write replaced, but this is what it did
            !               WRITE(FMT,96) LENGTH+1,FDIGS
            i = Length + 1
            CALL intchr(i, i2, i0, klen, fmtbuf(3))
            CALL intchr(fdigs, i2, i0, klen, fmtbuf(6))
         ELSE
            nofit = .TRUE.
         END IF

      ELSE
         !           using scientific notation
         rsub = Reain
         nofit = .FALSE.
         IF (neg) THEN
            IF (exdigs + 5 <= Length) THEN
               fdigs = Length - (exdigs + 5)
               IF (fdigs + 1 > prec) fdigs = prec - 1
            ELSE
               nofit = .TRUE.
            END IF
         ELSE IF (exdigs + 4 <= Length) THEN
            fdigs = Length - (exdigs + 4)
            IF (fdigs + 1 > prec) fdigs = prec - 1
         ELSE
            nofit = .TRUE.
         END IF
         !            expensive internal write replaced, but this is what it did
         !            IF (.NOT. NOFIT) WRITE(FMT,95) LENGTH,FDIGS,EXDIGS
         IF (.NOT.nofit) THEN
            fmt = "(1PE  .  E )"
            CALL intchr(Length, i2, i0, klen, fmtbuf(5))
            CALL intchr(fdigs, i2, i0, klen, fmtbuf(8))
            CALL intchr(exdigs, i1, i0, klen, fmtbuf(11))
         END IF
      END IF

      !        here we either put asterisks or use 'write' to convert the number
      IF (nofit) THEN
         Jlen = 0
         DO i = 1, Length
            buf(i) = star
         END DO
      ELSE
         !           some compilers don't like blanks embedded in the format string
         !           as they are now, so first squeeze it together, and then use it
         !           to format the given number.

         i = index(fmt, blnk)
         IF (i > 0) THEN
            j = i
            l = len(fmt)
            DO k = i, l
               IF (fmtbuf(k)/=blnk) THEN
                  fmtbuf(j) = fmtbuf(k)
                  j = j + 1
               END IF
            END DO
            DO k = j, l
               fmtbuf(k) = blnk
            END DO
         END IF

         i = index(fmt, blnk)
         IF (i == 0) i = len(fmt)

         WRITE(bufstr, fmt(1:i)) rsub

      END IF

      !        in either form, at most 1 trailing zero should be left.
      !        make J point to the '.' if there is one
      j = index(bufstr, point)
      IF (float) THEN
         IF (j/=0) THEN
            !              kludge to change " .0" to "0.0" in some cases on some 'chines
            IF ((j - 1) > 0) THEN
               IF (buf(j - 1) == blnk) buf(j - 1) = zero
            END IF
            !              we don't want to truncate any zeros if there's no '.'
            !              make K point to the last zero (if there is one)
            i = 0
            k = 0
            Loop_1_2: DO
               i = index(bufstr(k + 1:79), zero)
               IF (i/=0) THEN
                  k = k + i
                  CYCLE
               END IF
               kill = .TRUE.
               IF (k/=79) THEN
                  !                 only kill zeros that are not significant.  if the last
                  !                 zero is followed by something other than a blank,
                  !                 then you can't get rid of it.
                  IF (buf(k + 1)/=blnk) kill = .FALSE.
               END IF
               IF (k > j + 1 .AND. kill) THEN
                  !                 only truncate zeros if they're to the right of the decimal
                  !                 and don't get rid of a zero that is immediately to the
                  !                 right of the decimal point.
                  Loop_2_1: DO i = k, j + 2, -1
                     !                       once a non-zero is found, get out of the loop
                     IF (buf(i)/=zero) EXIT Loop_2_1
                     buf(i) = blnk
                  END DO Loop_2_1
               END IF
               EXIT Loop_1_2
            END DO Loop_1_2
         END IF
         !           get rid of trailing zeros in scientific notation
      ELSE IF (j/=0) THEN
         !              we don't won't to truncate any zeros if there's no '.'
         !              make L point to the 'E'
         l = index(bufstr, "E")
         IF (l/=0) THEN
            !                 make K point to the last digit before the 'E'
            k = l - 1
            IF (k > j + 1) THEN
               !                    only truncate zeros between '.' and 'E', and don't
               !                    get rid of the zero (if there is one) immediately to the
               !                    right of the decimal.
               m = j + 2
               Loop_1_3: DO i = k, j + 2, -1
                  IF (buf(i) == zero) THEN
                     !                          don't truncate the last trailing zero
                     buf(i) = blnk
                  ELSE
                     m = i + 1
                     EXIT Loop_1_3
                  END IF
               END DO Loop_1_3
               !                    a non-zero was found, slide the exponent down to
               !                    fill in the gap left by the truncated zeros.
               Loop_1_4: DO i = m, Length
                  IF (l <= Length) THEN
                     buf(i) = buf(l)
                  ELSE
                     bufstr(i:Length) = blnk
                     EXIT Loop_1_4
                  END IF
                  l = l + 1
               END DO Loop_1_4
            END IF
         END IF
      END IF
   ELSE IF (Length >= 3) THEN
      bufstr = "0.0"
   ELSE IF (Length == 2) THEN
      bufstr = "0."
   ELSE IF (Length == 1) THEN
      bufstr = "0"
   ELSE
      nofit = .TRUE.
   END IF

   !     copy the final string, blanks and all
   IF (Just/=0) THEN
      !        left justified (i.e., JUST != 0)
      j = 1
      Loop_1_5: DO i = 1, Length
         IF (buf(j)/=blnk) EXIT Loop_1_5
         j = j + 1
      END DO Loop_1_5
      Jlen = index(bufstr(j:Length), blnk)
      IF (Jlen == 0) THEN
         Jlen = Length - j + 1
      ELSE
         Jlen = Jlen - 1
      END IF
      k = 1
      DO i = j, Length
         Str(k) = buf(i)
         k = k + 1
      END DO
      DO i = k, Length
         Str(i) = blnk
      END DO
   ELSE
      !        right justified (i.e., JUST == 0)
      j = Length
      Loop_1_6: DO i = Length, 1, -1
         IF (buf(j)/=blnk) EXIT Loop_1_6
         j = j - 1
      END DO Loop_1_6
      DO i = 1, Length - j
         Str(i) = blnk
      END DO
      k = 1
      DO i = Length - j + 1, Length
         Str(i) = buf(k)
         k = k + 1
      END DO
      !        with right justified strings, JLEN is always LENGTH
      Jlen = Length
   END IF

   !      expensive internal writes were replaced, but this is what they did
   !  95  FORMAT('(1PE',I2,'.',I2,'E',I1,')')
   !  96  FORMAT('(F',I2,'.',I2,')')

END SUBROUTINE decchr


SUBROUTINE dprchr(Dprin, Length, Just, Jlen, Str)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE hspf_numeric_format_functions, ONLY: fpart, &
         nzfrac
   USE hspf_numeric_constant_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This routine converts a double precision number to a
   !     character string.  The number is right justified in the
   !     string if the flag JUST is zero or if the number requires
   !     an exponent, otherwise it is left justified.

   !  + + + DUMMY ARGUMENTS + + +
   REAL(KIND=REAL64), INTENT(IN) :: Dprin
   INTEGER, INTENT(IN) :: Length
   INTEGER, INTENT(INOUT) :: Just
   INTEGER, INTENT(INOUT) :: Jlen
   CHARACTER(1), INTENT(OUT), DIMENSION(Length) :: Str

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DPRIN  - double precision value to be converted to a character string
   !     LENGTH - available length for output character string
   !     JUST   - output justification
   !              0 - right justified
   !              1 - left justified
   !              will be forced to 0 if an exponent is required
   !     JLEN   - actual length of output character string
   !     STR    - output character string

   !  + + + COMMON BLOCKS + + +
   !     numeric constants

   !  + + + SAVES + + +
   CHARACTER(1), SAVE :: blnk, point, star, zero
   INTEGER, SAVE :: i0, i1, i2

   !  + + + LOCAL VARIABLES + + +
   REAL(KIND=REAL64) :: artmp, maxfix, minfix, r1, r2, r3, rsub, x
   CHARACTER(1), DIMENSION(79) :: buf
   CHARACTER(79) :: bufstr
   INTEGER :: exdigs, expo, fdigs, i, j, k, klen, l, m, nocnt, prec, whdigs
   LOGICAL :: float, frac, kill, neg, nofit
   CHARACTER(12) :: fmt
   CHARACTER(1), DIMENSION(12) :: fmtbuf
   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(buf, bufstr)
   EQUIVALENCE(fmt, fmtbuf)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: dwdigs

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0, i1, i2, zero, blnk, point, star/0, 1, 2, "0", " ", ".", "*"/

   !  + + + EXTERNALS + + +
   EXTERNAL intchr, numini

   !     + + + LOCAL DEFINITIONS + + +
   !     NOCNT  - for values less than 1.0, NOCNT is the number of
   !              zeros immediately following the decimal point (which
   !              "don't count" in terms of the number of significant
   !              digits representable by the machine); for values
   !              greater than or equal to 1.0, NOCNT = 0

   !     number of Whole DIGitS - for X > 0
   !myg  WDIGS(X)  = int(log10(X*DP1MIN)) + 1

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     may need to init machine-dependent numeric constants (CONST.INC)
   CALL numini

   !     save time with the common case of DPRIN .eq. 0
   IF (abs(Dprin) > D0min) THEN

      !        the number of decimal digits of precision offered can be found
      !        in the variable DPREC of the ICONST common block.
      prec = DPrec

      !        is the number negative?  set NEG and define MAXFIX/MINFIX
      IF (Dprin < 0.0) THEN
         neg = .TRUE.
         maxfix = dble(10.0)**(Length - 1)
         minfix = dble(1.0 / 10.0)**(Length - 1)
      ELSE
         neg = .FALSE.
         maxfix = dble(10.0)**Length
         minfix = dble(1.0 / 10.0)**Length
      END IF

      !        this copy of the absolute value of the number is used frequently
      artmp = abs(Dprin)

      !        using scientific notation, how many digits will be in the exponent?
      !        the answer will be in EXDIGS.
      r1 = log10(artmp * DP1min)
      expo = int(r1)
      IF (r1 < 0.0) THEN
         IF (nzfrac(r1)) expo = expo - 1
      END IF
      IF (expo == 0) THEN
         exdigs = 1
      ELSE
         exdigs = int(log10(dble(iabs(expo)) * DP1min)) + 1
      END IF

      !        how many digits in the whole part of the number?
      IF (artmp >= 1.0) THEN
         whdigs = dwdigs(artmp)
      ELSE
         !           one digit to allow room for 0
         whdigs = 1
      END IF

      IF (artmp < minfix .OR. artmp > maxfix .OR. whdigs > prec) THEN
         !           use scientific notation
         float = .FALSE.
         !           force right justification with scientific notation
         Just = 0
      ELSE
         !           use floating point notation
         float = .TRUE.
         !           does the number have a non-zero fractional part?
         frac = nzfrac(Dprin)
         !           here, in the context of a floating point number, EXDIGS is
         !           a count of EXtra whole DIGits (not digits in the exponent).
         exdigs = 0
         nocnt = 0
         IF (frac) THEN
            !              if the fractional part were rounded, would the number of
            !              of whole digits increase?  (EXtra whole DIGitS)
            IF (int(fpart(Dprin)) > 0.0) THEN
               !                  IF ((ARTMP+DBLE(1.0)) .GE. 1.0) THEN
               IF (dwdigs(artmp + dble(1.0)) > whdigs) exdigs = 1
               !                  END IF
            END IF
            IF (artmp < 1.0) THEN
               !                 since there is a non-zero fractional part (FRAC = TRUE),
               !                 and the absolute value of the number is less than 1.0,
               !                 how many consecutive zeros immediately follow the decimal
               !                 point?  The NOCNT (no count) zeros don't count against the
               !                 precision available.
               r1 = abs(log10(artmp * DP1min))
               IF (nzfrac(r1)) THEN
                  nocnt = int(r1)
               ELSE
                  nocnt = int(r1) - 1
               END IF
            END IF
         END IF
      END IF

      IF (float) THEN
         !           using floating point notation
         rsub = Dprin

         !           first, assume it's not negative, taking into account the '.':
         fdigs = Length - (whdigs + 1)
         IF (fdigs - nocnt > prec) fdigs = prec + nocnt
         !           if it is negative, there will be less room for fractional digits
         IF (neg) fdigs = fdigs - 1
         !           if the number of WHole digits is one, it might just be a zero
         !           in which case, for purposes of precision, we can consider the
         !           number of whole digits to be zero.
         IF (whdigs == 1) THEN
            !              if the whole number IS a zero, then maybe it would be better
            !              to add an extra digit of precision to the fraction rather than
            !              display the zero whole number.  However, don't do this if
            !              the precision would be exceeded.
            IF (dint(artmp) <= 0.0 .AND. fdigs < prec + nocnt) THEN
               whdigs = 0
               !                 we could just add that extra digit of precision to the
               !                 fraction, but if it's just zero too, it looks better to
               !                 keep the zero to the left of the decimal.
               IF (frac) THEN
                  !                    r1 gets the number that we had planned to display, but
                  !                    raised to a power of 10 such that it is a whole number.
                  WRITE(99, *) "ARTMP =", artmp
                  WRITE(99, *) "LENGTH=", Length
                  WRITE(99, *) "FDIGS =", fdigs
                  WRITE(99, *) "DBLE(10.0)**FDIGS =", dble(10.0)**fdigs
                  WRITE(99, *) "ARTMP*DBLE(10.0)**FDIGS =", artmp * dble(10.0)**fdigs
                  WRITE(99, *) "int(ARTMP*DBLE(10.0)**FDIGS) =", int(artmp * dble(10.0)**fdigs)
                  WRITE(99, *) "--"
                  WRITE(99, *) " "
                  r1 = int(artmp * dble(10.0)**fdigs)
                  !                    r2 gets a fraction representing digits which we had
                  !                    not planned to display and r3 is that fraction times 10.
                  r2 = (artmp * dble(10.0)**fdigs) - r1
                  r3 = r2 * 10
                  !                    now, if 1) the number we were not going to display is,
                  !                    when rounded, non-zero, or if 2) the number passed in
                  !                    is negative, but everything we had planned on displaying
                  !                    was zero, then we add the extra digit of precision.
                  !                    in the first case, we just end up dropping the zero to
                  !                    the left of the decimal and adding an extra digit of
                  !                    precision; in the second case, the extra digit of
                  !                    precision is added only if the digits that were to be
                  !                    displayed previously were all zeros and the number
                  !                    itself is negative, so if the extra digit is zero, it
                  !                    is displayed to make up for the fact that the negative
                  !                    sign (for which room has been given) won't be displayed,
                  !                    but if the extra digit is non-zero, the negative sign
                  !                    will be displayed and the zero before the decimal will
                  !                    be lost.
                  IF (nint(r3)/=0 .OR. (neg .AND. r1 <= 1.0D-20)) fdigs = fdigs + 1
               END IF
               !                 if nocnt, the number of zero digits immediately
               !                 following the decimal point (which don't count against the
               !                 number of digits of precision representable by the machine),
               !                 is greater than zero (this can only be the case if the
               !                 absolute value of the number is less than one, as here)
               !                 then we must ensure that the number of digits displayed
               !                 does not exceed the actual machine precision
            END IF
         END IF

         IF ((whdigs + fdigs - nocnt) > prec) fdigs = prec - whdigs + nocnt

         nofit = .FALSE.
         fmt = "(F  .  )"
         IF (fdigs > 0) THEN
            !               expensive internal write replaced, but this is what it did
            !               WRITE(FMT,96) LENGTH,FDIGS
            CALL intchr(Length, i2, i0, klen, fmtbuf(3))
            CALL intchr(fdigs, i2, i0, klen, fmtbuf(6))
         ELSE IF (fdigs == 0) THEN
            rsub = int(rsub)
            !               expensive internal write replaced, but this is what it did
            !               WRITE(FMT,96) LENGTH,FDIGS
            CALL intchr(Length, i2, i0, klen, fmtbuf(3))
            CALL intchr(fdigs, i2, i0, klen, fmtbuf(6))
         ELSE IF (fdigs == -1) THEN
            rsub = int(rsub)
            fdigs = 0
            !               expensive internal write replaced, but this is what it did
            !               WRITE(FMT,96) LENGTH+1,FDIGS
            i = Length + 1
            CALL intchr(i, i2, i0, klen, fmtbuf(3))
            CALL intchr(fdigs, i2, i0, klen, fmtbuf(6))
         ELSE
            nofit = .TRUE.
         END IF

      ELSE
         !           using scientific notation
         rsub = Dprin
         nofit = .FALSE.
         IF (neg) THEN
            IF (exdigs + 5 <= Length) THEN
               fdigs = Length - (exdigs + 5)
               IF (fdigs + 1 > prec) fdigs = prec - 1
            ELSE
               nofit = .TRUE.
            END IF
         ELSE IF (exdigs + 4 <= Length) THEN
            fdigs = Length - (exdigs + 4)
            IF (fdigs + 1 > prec) fdigs = prec - 1
         ELSE
            nofit = .TRUE.
         END IF
         !            expensive internal write replaced, but this is what it did
         !            IF (.NOT. NOFIT) WRITE(FMT,95) LENGTH,FDIGS,EXDIGS
         IF (.NOT.nofit) THEN
            fmt = "(1PE  .  E )"
            CALL intchr(Length, i2, i0, klen, fmtbuf(5))
            CALL intchr(fdigs, i2, i0, klen, fmtbuf(8))
            CALL intchr(exdigs, i1, i0, klen, fmtbuf(11))
         END IF
      END IF

      !        here we either put asterisks or use 'write' to convert the number
      IF (nofit) THEN
         Jlen = 0
         DO i = 1, Length
            buf(i) = star
         END DO
      ELSE
         !           some compilers don't like blanks embedded in the format string
         !           as they are now, so first squeeze it together, and then use it
         !           to format the given number.
         i = index(fmt, blnk)
         IF (i > 0) THEN
            j = i
            l = len(fmt)
            DO k = i, l
               IF (fmtbuf(k)/=blnk) THEN
                  fmtbuf(j) = fmtbuf(k)
                  j = j + 1
               END IF
            END DO
            DO k = j, l
               fmtbuf(k) = blnk
            END DO
         END IF

         i = index(fmt, blnk)
         IF (i == 0) i = len(fmt)

         WRITE(bufstr, fmt(1:i)) rsub

      END IF

      !        in either form, at most 1 trailing zero should be left.
      !        make J point to the '.' if there is one
      j = index(bufstr, point)
      IF (float) THEN
         IF (j/=0) THEN
            !              kludge to change " .0" to "0.0" in some cases on some 'chines
            IF ((j - 1) > 0) THEN
               IF (buf(j - 1) == blnk) buf(j - 1) = zero
            END IF
            !              we don't want to truncate any zeros if there's no '.'
            !              make K point to the last zero (if there is one)
            i = 0
            k = 0
            Loop_1_2: DO
               i = index(bufstr(k + 1:79), zero)
               IF (i/=0) THEN
                  k = k + i
                  CYCLE
               END IF
               kill = .TRUE.
               IF (k/=79) THEN
                  !                 only kill zeros that are not significant.  if the last
                  !                 zero is followed by something other than a blank,
                  !                 then you can't get rid of it.
                  IF (buf(k + 1)/=blnk) kill = .FALSE.
               END IF
               IF (k > j + 1 .AND. kill) THEN
                  !                 only truncate zeros if they're to the right of the decimal
                  !                 and don't get rid of a zero that is immediately to the
                  !                 right of the decimal point.
                  Loop_2_1: DO i = k, j + 2, -1
                     !                       once a non-zero is found, get out of the loop
                     IF (buf(i)/=zero) EXIT Loop_2_1
                     buf(i) = blnk
                  END DO Loop_2_1
               END IF
               EXIT Loop_1_2
            END DO Loop_1_2
         END IF
         !           get rid of trailing zeros in scientific notation
      ELSE IF (j/=0) THEN
         !              we don't won't to truncate any zeros if there's no '.'
         !              make L point to the 'E'
         l = index(bufstr, "E")
         IF (l/=0) THEN
            !                 make K point to the last digit before the 'E'
            k = l - 1
            IF (k > j + 1) THEN
               !                    only truncate zeros between '.' and 'E', and don't
               !                    get rid of the zero (if there is one) immediately to the
               !                    right of the decimal.
               m = j + 2
               Loop_1_3: DO i = k, j + 2, -1
                  IF (buf(i) == zero) THEN
                     !                          don't truncate the last trailing zero
                     buf(i) = blnk
                  ELSE
                     m = i + 1
                     EXIT Loop_1_3
                  END IF
               END DO Loop_1_3
               !                    a non-zero was found, slide the exponent down to
               !                    fill in the gap left by the truncated zeros.
               Loop_1_4: DO i = m, Length
                  IF (l <= Length) THEN
                     buf(i) = buf(l)
                  ELSE
                     bufstr(i:Length) = blnk
                     EXIT Loop_1_4
                  END IF
                  l = l + 1
               END DO Loop_1_4
            END IF
         END IF
      END IF
   ELSE IF (Length >= 3) THEN
      bufstr = "0.0"
   ELSE IF (Length == 2) THEN
      bufstr = "0."
   ELSE IF (Length == 1) THEN
      bufstr = "0"
   ELSE
      nofit = .TRUE.
   END IF

   !     copy the final string, blanks and all
   IF (Just/=0) THEN
      !        left justified (i.e., JUST != 0)
      j = 1
      Loop_1_5: DO i = 1, Length
         IF (buf(j)/=blnk) EXIT Loop_1_5
         j = j + 1
      END DO Loop_1_5
      Jlen = index(bufstr(j:Length), blnk)
      IF (Jlen == 0) THEN
         Jlen = Length - j + 1
      ELSE
         Jlen = Jlen - 1
      END IF
      k = 1
      DO i = j, Length
         Str(k) = buf(i)
         k = k + 1
      END DO
      DO i = k, Length
         Str(i) = blnk
      END DO
   ELSE
      !        right justified (i.e., JUST == 0)
      j = Length
      Loop_1_6: DO i = Length, 1, -1
         IF (buf(j)/=blnk) EXIT Loop_1_6
         j = j - 1
      END DO Loop_1_6
      DO i = 1, Length - j
         Str(i) = blnk
      END DO
      k = 1
      DO i = Length - j + 1, Length
         Str(i) = buf(k)
         k = k + 1
      END DO
      !        with right justified strings, JLEN is always LENGTH
      Jlen = Length
   END IF

   !      expensive internal writes were replaced, but this is what they did
   !  95  FORMAT('(1PE',I2,'.',I2,'E',I1,')')
   !  96  FORMAT('(F',I2,'.',I2,')')

END SUBROUTINE dprchr


FUNCTION rwdigs(Rval)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Determines number of whole digits in input argument.  Used
   !     for real values greater than zero.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Rval

   !  + + + ARGUMENT DEFINITIONS + + +
   !     RVAL   - real value

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: logval

   !  + + + FUNCTIONS + + +
   INTEGER :: rwdigs

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   logval = int(log10(Rval))
   IF (Rval < 10.0**logval .OR. Rval >= 10.0**(logval + 1)) logval = logval + 1

   rwdigs = logval + 1

END FUNCTION rwdigs


FUNCTION dwdigs(Dval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Determines number of whole digits in input argument.  Used
   !     for double precision values greater than zero.

   !  + + + DUMMY ARGUMENTS + + +
   REAL(KIND=REAL64), INTENT(IN) :: Dval

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DVAL   - double precision value

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: logval

   !  + + + FUNCTIONS + + +
   INTEGER :: dwdigs

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   logval = int(log10(Dval))
   IF (Dval < 10.0D0**logval .OR. Dval >= 10.0D0**(logval + 1)) logval = logval + 1

   dwdigs = logval + 1

END FUNCTION dwdigs


SUBROUTINE decchx(Reain, Len, Sigdig, Decpla, Str)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Right justifies the real number REAIN into the
   !     character array STR of size LEN.  The number will have
   !     SIGDIG significant digits and DECPLA decimal places.
   !     If the number will not fit into STR as specified, it
   !     will be output using an exponent.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Reain
   INTEGER, INTENT(IN) :: Len
   INTEGER, INTENT(IN) :: Sigdig
   INTEGER, INTENT(IN) :: Decpla
   CHARACTER(1), INTENT(OUT), DIMENSION(Len) :: Str

   !  + + + ARGUMENT DEFINITIONS + + +
   !     REAIN  - real value to be converted to a character array
   !     LEN    - available size for output character array
   !     SIGDIG - significant digits for output
   !     DECPLA - number of decimal places for output
   !               0 - no decimal places
   !              <0 - force exponential output
   !     STR    - output character array

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), SAVE :: c1
   INTEGER, SAVE :: l1, l20

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dptfg, expflg, force, frstd, i, itmp, j, just, k, l, ldecpl, ldzro, mcry, tsdig
   REAL :: rwrit
   CHARACTER(20) :: ubbuf
   CHARACTER(1), DIMENSION(9) :: ufmt
   CHARACTER(9) :: ufmtl
   CHARACTER(1), DIMENSION(20) :: usbuf

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(ubbuf, usbuf), (ufmtl, ufmt)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chrdig
   CHARACTER(1), EXTERNAL :: digchr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA l1, l20/1, 20/, c1/"1"/

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, chrdel, chrins, intchr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   tsdig = Sigdig
   IF (tsdig == 0) tsdig = 5

   IF (Decpla < 0) THEN
      !       force exponential instead of zero
      force = 1
      ldecpl = -Decpla
   ELSE
      !       dont force exponential
      force = 0
      ldecpl = Decpla
   END IF
   just = 0
   expflg = 0

   ufmt(1) = "("
   ufmt(2) = " "
   ufmt(3) = " "
   ufmt(4) = "F"
   i = 2
   CALL intchr(Len, i, just, j, ufmt(5))
   ufmt(7) = "."
   ufmt(8) = digchr(ldecpl)
   ufmt(9) = ")"

   WRITE(ubbuf, ufmtl, ERR=100) Reain
   GOTO 200
   100 expflg = 1
   200 IF (chrdig(usbuf(1)) < 0 .AND. usbuf(1)/=" " .AND. usbuf(1)/="." .AND. usbuf(1)/="-") THEN
      !       real number didn't fit in user specified format, try E
      expflg = 1
   ELSE IF (force == 1) THEN
      !       check to see if value written is zero
      READ(ubbuf, ufmtl, ERR=250) rwrit
      !hnb is following condition appropriate (for extremely large magnitude numbers
      !hnb that might have a large absolute difference?)
      GOTO 300
      250 expflg = 1
      300 IF ((abs(rwrit) < 1.0E-10) .OR. abs(rwrit - Reain) > 1.0E-6) expflg = 1
   ELSE
      !       no exponent needed here
      expflg = 0
   END IF
   IF (expflg == 1) THEN
      !       try exponential format
      ufmt(2) = "1"
      ufmt(3) = "P"
      ufmt(4) = "E"
      i = Len - 6
      IF (Reain < 0) i = i - 1
      !         don't want too many digits in exp output
      IF (tsdig - 1 < i) i = tsdig - 1
      ufmt(8) = digchr(i)
      WRITE(ubbuf, ufmtl) Reain
   ELSE IF (tsdig > 0) THEN
      !       it fit, remove insignificant digits, if any
      i = 0
      j = 0
      dptfg = 0
      ldzro = 1
      frstd = 0
      Loop_1_2: DO
         i = i + 1
         !         have we passed the decimal point
         IF (usbuf(i) == ".") THEN
            dptfg = i
         ELSE
            !           are we on a digit?
            itmp = chrdig(usbuf(i))
            IF (itmp > 0 .OR. (itmp == 0 .AND. ldzro == 0)) THEN
               !             set counter for first 0-9 digit
               IF (frstd == 0) frstd = i
               ldzro = 0
               !             J is counter for significant digits
               j = j + 1
               IF (j > tsdig) THEN
                  !               we have enough significant digits
                  IF (itmp >= 5 .AND. j == tsdig + 1) THEN
                     !                 we need to carry from the first insig digit
                     k = i - 1
                     Loop_2_1: DO
                        !                 K is next digit back
                        IF (k == dptfg) k = k - 1
                        l = chrdig(usbuf(k)) + 1
                        IF (l/=10) THEN
                           mcry = 0
                        ELSE IF (k == frstd) THEN
                           !                       need to shift over since 9 rounded to 10
                           CALL chrins(l20, k, c1, usbuf)
                           mcry = 0
                           l = 0
                           IF (usbuf(1) == " ") THEN
                              !                         shift back if 1st char blank
                              CALL chrdel(l20, l1, usbuf)
                              frstd = frstd - 1
                           ELSE
                              !                         can't shift so reset pointers
                              i = i + 1
                              k = k + 1
                           END IF
                        ELSE
                           mcry = 1
                           l = 0
                        END IF
                        usbuf(k) = digchr(l)
                        k = k - 1
                        IF (mcry/=1) EXIT Loop_2_1
                     END DO Loop_2_1
                  END IF
                  !               now get rid of insig digits
                  IF (dptfg == 0) THEN
                     !                 before the decimal point
                     usbuf(i) = "0"
                  ELSE
                     !                 after the decimal point
                     usbuf(i) = " "
                  END IF
               END IF
            END IF
         END IF
         IF (i >= Len) EXIT Loop_1_2
      END DO Loop_1_2
   END IF

   !     fill in output buffer
   CALL chrchr(Len, usbuf, Str)

END SUBROUTINE decchx


FUNCTION digchr(Dig)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   CHARACTER(1) :: digchr
   INTEGER, INTENT(IN) :: Dig
   !
   ! Local variable declarations
   !
   INTEGER :: i
   CHARACTER(1), DIMENSION(9), SAVE :: tdig
   CHARACTER(1), SAVE :: tzero
   !
   ! End of declarations
   !

   !     Convert a single digit to a character.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DIG    - digit to be converted to a character

   !     + + + LOCAL VARIABLES + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA tdig/"1", "2", "3", "4", "5", "6", "7", "8", "9"/
   DATA tzero/"0"/

   !     + + + END SPECIFICATIONS + + +

   i = 1
   digchr = tzero
   Loop_1_1: DO
      IF (i == Dig) digchr = tdig(i)
      i = i + 1
      IF (i >= 10 .OR. digchr/=tzero) EXIT Loop_1_1
   END DO Loop_1_1

END FUNCTION digchr


SUBROUTINE intchr(Intin, Lena, Just, Jlen, Strng)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert the integer number INTIN to a character array.
   !     The number will be right justified in the array if the
   !     flag JUST is zero, otherwise is will be left justified.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Intin
   INTEGER, INTENT(IN) :: Lena
   INTEGER, INTENT(IN) :: Just
   INTEGER, INTENT(INOUT) :: Jlen
   CHARACTER(1), INTENT(OUT), DIMENSION(Lena) :: Strng

   !  + + + ARGUMENT DEFINITIONS + + +
   !     INTIN  - integer value to be converted to a character array
   !     LENA   - available size for output character array
   !     JUST   - output justification
   !              0 - right justified in the field
   !              1 - left justified in the field
   !     JLEN   - actual number of characters output to character array
   !     STRNG  - output character array

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), SAVE :: blnk, filchr, minus, zero

   !  + + + LOCAL VARIABLES + + +
   INTEGER(KIND=INT32) :: chksiz, inttmp, jtmp1, jtmp2, pten, remtmp
   INTEGER :: i, im, ist, len, numchr
   CHARACTER(1), DIMENSION(9) :: str

   !  + + + FUNCTIONS + + +
   CHARACTER(1), EXTERNAL :: digchr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA minus, blnk, zero, filchr/"-", " ", "0", "*"/

   !  + + + EXTERNALS + + +
   EXTERNAL copyc, zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   inttmp = Intin
   len = Lena
   IF (len > 9) len = 9
   CALL zipc(len, blnk, str)
   IF (inttmp/=0) THEN
      ist = 1
      IF (inttmp < 0) THEN
         ist = 2
         inttmp = -inttmp
         str(1) = minus
      END IF
      !hnb  guess what, the integral portion of the log base 10 of a number
      !hnb  like 9,999,999 is different than that for 9,999,999*1.00001
      !hnb  (therefore, the following code won't work!)
      numchr = int(log10(real(inttmp) * 1.00001))
      IF (Just == 0) THEN
         Jlen = len
      ELSE
         Jlen = numchr + ist
         IF (Jlen > len) Jlen = len
      END IF
      !                 **** ADDED BECAUSE OF HP BUG IN SSB #5838 ***
      jtmp1 = 10
      jtmp2 = (Jlen - ist + 1)
      !       IF (JTMP2.GT.4) WRITE (*,'("INTCHR,JTMP2:",I8)') JTMP2
      pten = jtmp1**jtmp2
      chksiz = inttmp - pten
      IF (chksiz >= 0) THEN
         !         resulting string will be too long- fill with stars
         CALL zipc(Jlen, filchr, str)
      ELSE
         !hnb  Enough is enough.  I hadn't said anything to this point, but
         !hnb  filling the character array with the most significant digit
         !hnb  first is just too ridiculous.  Change this to
         !hnb  "DO 130 I = JLEN,IST,-1" or something like that.
         DO i = ist, Jlen
            pten = pten / 10
            remtmp = mod(inttmp, pten)
            im = (inttmp - remtmp) / pten
            str(i) = digchr(im)
            im = i - 1
            IF (im <= 0) THEN
               IF (str(1) == zero) str(1) = blnk
            ELSE IF (str(i) == zero) THEN
               IF (str(im) == blnk .OR. str(im) == minus) THEN
                  str(i) = str(im)
                  str(im) = blnk
               END IF
            END IF
            inttmp = remtmp
         END DO
      END IF
      !       process zero
   ELSE IF (Just == 0) THEN
      str(len) = zero
      Jlen = len
   ELSE
      str(1) = zero
      Jlen = 1
   END IF

   CALL zipc(Lena, blnk, Strng)
   IF (len == Lena) THEN
      !       available field length within max allowed length
      CALL copyc(len, str, Strng)
   ELSE IF (Just/=0) THEN
      !       available field length bigger than max, left justify
      CALL copyc(len, str, Strng)
   ELSE
      !       available field length bigger than max, right justify
      i = Lena - len + 1
      CALL copyc(len, str, Strng(i))
   END IF

END SUBROUTINE intchr


FUNCTION lenstr(Len, Str)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Len
   INTEGER :: lenstr
   CHARACTER(1), INTENT(IN), DIMENSION(Len) :: Str
   !
   ! Local variable declarations
   !
   INTEGER :: done, lent
   !
   ! End of declarations
   !

   !     Return the actual length of the character array,
   !     excluding trailing blanks.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - size of character array
   !     STR    - character array

   !     + + + LOCAL VARIALBES + + +

   !     + + + END SPECIFICATIONS + + +

   done = 0
   lent = Len
   Loop_1_1: DO
      IF (Str(lent) == " ") THEN
         lent = lent - 1
      ELSE
         done = 1
      END IF
      IF (lent <= 0 .OR. done/=0) THEN

         lenstr = lent
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END FUNCTION lenstr


SUBROUTINE lftstr(Len, Title)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Left justify characters in the array TITLE.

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
   CHARACTER(1), DIMENSION(132) :: buff
   INTEGER :: i, is, k, l, tlen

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
         IF (Title(i) == blnk .AND. i == tlen) i = i + 1
         is = i
         !     found beginning of non-blanks

         IF (is <= tlen .AND. is/=1) THEN
            !       title not all blanks and not currently left justified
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
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE lftstr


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


FUNCTION strfnd(Len, Str, Flen, Fstr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Len
   INTEGER, INTENT(IN) :: Flen
   INTEGER :: strfnd
   CHARACTER(1), INTENT(IN), DIMENSION(Len) :: Str
   CHARACTER(1), INTENT(IN), DIMENSION(Flen) :: Fstr
   !
   ! Local variable declarations
   !
   INTEGER :: fndpos, i, j
   !
   ! End of declarations
   !

   !     Return the position in the array STR of size LEN that
   !     the array FSTR of size FLEN occurs.  If FSTR is not
   !     found, a zero is returned.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - size of character array being searched
   !     STR    - character array to be searched
   !     FLEN   - size of character array to search for
   !     FSTR   - character array to be searched for

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   fndpos = 0
   IF (Flen <= Len) THEN
      i = 0
      j = 0
      50 j = 0
      Loop_1_1: DO
         i = i + 1
         j = j + 1
         IF (j == Flen .AND. Str(i) == Fstr(j)) fndpos = i - Flen + 1
         IF (Str(i)/=Fstr(j) .OR. fndpos/=0 .OR. j >= Flen) THEN
            i = i - j + 1
            IF (i >= Len - Flen + 1 .OR. fndpos/=0) EXIT Loop_1_1
            GOTO 50
         END IF
      END DO Loop_1_1
   END IF

   strfnd = fndpos

END FUNCTION strfnd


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


SUBROUTINE zljust(String)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Remove leading blanks from a character variable.

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(*), INTENT(INOUT) :: String

   !  + + + ARGUMENT DEFINITIONS + + +
   !     STRING - character variable to left jusfify

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j, k, l

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (String(1:1) == " ") THEN
      !       has at least 1 leading blank
      l = len(String)
      i = 0
      Loop_1_1: DO
         !         loop to look for other leading blanks
         i = i + 1
         IF (i >= l .OR. String(i:i)/=" ") THEN
            !       remove leading blanks
            !hnb  some compilers (OTG) complain about "STRING= STRING(I:L)", so ...
            k = 1
            DO j = i, l
               String(k:k) = String(j:j)
               k = k + 1
            END DO
            String(k:) = " "
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   END IF

END SUBROUTINE zljust


SUBROUTINE prtstr(Funit, Len, Str)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Write a character array to the given file unit.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Funit
   INTEGER, INTENT(IN) :: Len
   CHARACTER(1), INTENT(IN), DIMENSION(Len) :: Str

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FUNIT  - Fortran unit number for output
   !     LEN    - size of character array
   !     STR    - character array

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Len > 0) THEN
      !       output string, then cr/lf
      j = lenstr(Len, Str)
      WRITE(Funit, 99001)(Str(i), i = 1, j)
   ELSE
      !       only write a cr/lf
      WRITE(Funit, 99001)
   END IF

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(250A1)

END SUBROUTINE prtstr


FUNCTION zlntxt(String)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Determine length of text in a character variable,
   !     i.e., the index of the last non-blank or non-null character.

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(*), INTENT(IN) :: String

   !  + + + ARGUMENT DEFINITIONS + + +
   !     STRING - character variable

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: ctmp, null
   INTEGER :: donfg, i

   !  + + + FUNCTIONS + + +
   INTEGER :: zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   null = char(0)
   i = len(String)
   donfg = 0
   IF (i > 0) THEN
      Loop_1_1: DO
         !       string is not all blanks
         ctmp = String(i:i)
         IF (ctmp == " " .OR. ctmp == null) THEN
            !           still nothing useful
            i = i - 1
         ELSE
            !           a character
            donfg = 1
         END IF
         IF (i <= 0 .OR. donfg/=0) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

   zlntxt = i

END FUNCTION zlntxt


SUBROUTINE ztrim(String)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Remove embeded blanks in a character variable

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(*), INTENT(INOUT) :: String

   !  + + + ARGUMENT DEFINITIONS + + +
   !     STRING - character variable having blanks removed

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j
   CHARACTER(255) :: temp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   j = 0
   DO i = 1, len(String)
      !       look at each char
      IF (String(i:i)/=" ") THEN
         !         not blank, save it
         j = j + 1
         temp(j:j) = String(i:i)
      END IF
   END DO

   !       not all blank, return string with no blanks
   IF (j > 0) String = temp(1:j)

END SUBROUTINE ztrim


SUBROUTINE qupcas(Len, String)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     To convert a character string from lower case to upper case

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   CHARACTER(1), INTENT(INOUT), DIMENSION(Len) :: String

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - length of character string
   !     STRING - character string to be made upper case

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, ich

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, Len
      ich = ichar(String(i))
      ich = mod(ich, 128)
      !         character is lower case
      IF (ich >= 97 .AND. ich <= 122) String(i) = char(ich - 32)
   END DO

END SUBROUTINE qupcas


FUNCTION cknblv(Len, Cbuf)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Check character array CBUF for all blanks.  Return
   !     a zero if all blanks, otherwise return position in
   !     character array of first non-blank character.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   CHARACTER(1), INTENT(IN), DIMENSION(Len) :: Cbuf

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +
   INTEGER :: cknblv

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !     + + + ARGUMENT DEFINITION + + +
   !     LEN    - size of character array
   !     CBUF   - character array

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i = 0
   j = 0
   Loop_1_1: DO
      i = i + 1
      IF (Cbuf(i)/=" ") j = i
      IF (i >= Len .OR. j/=0) THEN

         cknblv = j
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END FUNCTION cknblv


SUBROUTINE rhtstr(Len, Title)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Right justify characters in the array TITLE.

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
   INTEGER :: i, i1, i2, is, tlen

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA blnk/" "/

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     find number of blanks on the right
   tlen = Len
   IF (tlen > 132) tlen = 132
   i = tlen + 1
   Loop_1_1: DO
      i = i - 1
      IF (Title(i)/=blnk .OR. i <= 1) THEN
         is = i
         !     found end of non-blanks

         IF (is < tlen) THEN
            !       title not currently right justified
            DO i = 1, is
               i1 = tlen - i + 1
               i2 = is - i + 1
               Title(i1) = Title(i2)
            END DO
            DO i = 1, tlen - is
               Title(i) = blnk
            END DO
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE rhtstr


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

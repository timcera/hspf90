! SUBROUTINE zstadd was moved from '../ZUTILX.F90'
SUBROUTINE zstadd(Stpos, Sttxt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  add to system status buffer

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Stpos
   CHARACTER(78), INTENT(IN) :: Sttxt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  STPOS  - position in status buffer to add
   !  STTXT  - text to put in status buffer

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: stdifg

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zstadq

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   stdifg = 1
   CALL zstadq(Stpos, Sttxt, stdifg)

END SUBROUTINE zstadd


! SUBROUTINE zstore was moved from '../ZUTILX.F90'
SUBROUTINE zstore(Value, Dtyp, Fmt, Pos, String)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE hspf_numeric_constant_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  store data in a buffer in specific format

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(*), INTENT(INOUT) :: Value
   CHARACTER(1), INTENT(IN) :: Dtyp
   CHARACTER(*), INTENT(IN) :: Fmt
   INTEGER, INTENT(IN) :: Pos
   CHARACTER(*), INTENT(OUT) :: String

   !  + + + ARGUMENT DEFINITIONS + + +
   !  VALUE  - data value in text form
   !  DTYP   - data type (I,R,D,C)
   !  FMT    - output format
   !  POS    - starting byte in buffer to receive data
   !  STRING - buffer to store data

   !  + + + COMMON BLOCKS + + +
   !  numeric constants

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(80) :: cval
   REAL(KIND=REAL64) :: derr, dval
   INTEGER :: ival, l, m, n
   REAL :: rerr, rval
   CHARACTER(1), DIMENSION(80) :: str1

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(str1, cval)

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: chrdec
   REAL(KIND=REAL64), EXTERNAL :: chrdpr
   INTEGER, EXTERNAL :: zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   rerr = -R0max
   derr = -D0max
   cval = Value
   m = Pos / 1000
   n = Pos - 1000 * m
   IF (Dtyp == "I") THEN
      !     integer
      READ(Value, 99001, ERR=99999) ival

      !     + + + DATA INITIALIZATIONS + + +
      !hnb  DATA RERR,DERR/-1.0E29,-1.0E29/

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(i10)
      WRITE(String(m:n), Fmt, ERR=99999) ival
   ELSE IF (Dtyp == "R") THEN
      !     real
      l = zlntxt(Value)
      rval = chrdec(l, str1)
      IF (rval > rerr) WRITE(String(m:n), Fmt, ERR=99999) rval
   ELSE IF (Dtyp == "D") THEN
      !     double precision
      l = zlntxt(Value)
      dval = chrdpr(l, str1)
      IF (dval > derr) WRITE(String(m:n), Fmt, ERR=99999) dval
   ELSE
      !     character
      l = n - m + 1
      String(m:n) = Value(1:l)
   END IF

   99999 END SUBROUTINE zstore


! SUBROUTINE zwtrea was moved from '../ZUTILX.F90'
SUBROUTINE zwtrea(Rval, String)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  convert floating point number to numeric string

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Rval
   CHARACTER(*), INTENT(INOUT) :: String

   !  + + + ARGUMENT DEFINITIONS + + +
   !  RVAL   - floating point number
   !  STRING - numeric string

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(7) :: fmt
   INTEGER :: i, l, n

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zljust

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF ((Rval - 0) < 1.0E-5) THEN
      String = "0"
   ELSE
      n = INT(log10(abs(Rval)), KIND=KIND(n))
      IF (n > 6 .OR. n < -4) THEN
         WRITE(String, "(E10.4)") Rval
      ELSE
         fmt = "(F10. )"
         IF (n >= 0) THEN
            l = 7 - n
         ELSE
            l = iabs(n) + 4
         END IF
         WRITE(fmt(6:6), "(I1)") l
         WRITE(String, fmt) Rval
         i = 0
         Loop_1_1: DO
            l = zlntxt(String)
            IF (String(l:l) == "0") THEN
               String(l:l) = " "
               i = 0
            ELSE
               i = 1
            END IF
            IF (i/=0) EXIT Loop_1_1
         END DO Loop_1_1
      END IF
   END IF
   CALL zljust(String)

END SUBROUTINE zwtrea


! SUBROUTINE zanset was moved from '../ZUTILX.F90'
SUBROUTINE zanset(Appnam)
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  set application name to appear in upper right corner of screens

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(*), INTENT(IN) :: Appnam

   !  + + + ARGUMENT DEFINITIONS + + +
   !  APPNAM - application name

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

   ZApnam = " "
   i = len(Appnam)
   IF (i > 78) i = 78
   ZApnam = Appnam(1:i)

END SUBROUTINE zanset

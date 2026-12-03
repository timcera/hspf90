! SUBROUTINE chkdpr was moved from '../UTNUMB.F90'
SUBROUTINE chkdpr(Dmin, Dmax, Ddef, Dval, Dchk)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE hspf_numeric_constant_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Check the double precision DVAL against the minimum (DMIN)
   !     and maximum (DMAX) values.  DVAL is set to the
   !     default (DDEF) if DVAL is zero.

   !  + + + DUMMY ARGUMENTS + + +
   REAL(KIND=REAL64), INTENT(IN) :: Dmin
   REAL(KIND=REAL64), INTENT(IN) :: Dmax
   REAL(KIND=REAL64), INTENT(IN) :: Ddef
   REAL(KIND=REAL64), INTENT(INOUT) :: Dval
   INTEGER, INTENT(OUT) :: Dchk

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DMIN   - minimum allowable value, -999. if there is no minimum
   !     DMAX   - maximum allowable value, -999. if there is no maximum
   !     DDEF   - default value, or -999. if there is no default
   !     DVAL   - value to be checked
   !     DCHK   - indicator flag for valid DVAL
   !              0 - invalid DVAL
   !              1 - valid DVAL

   !  + + + COMMON BLOCKS + + +
   !     numeric constants

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: fact
   INTEGER :: maxchk, minchk

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL numini

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     may need to init maching dependent numeric constants (CONST.INC)
   CALL numini

   Dchk = 0
   !hnb      FACT= 0.999
   fact = REAL(DP1min, KIND=KIND(fact))
   !hnb      IF (ABS(DVAL).LT.1.0E-20)  DVAL= DDEF
   IF (abs(Dval) <= D0min) Dval = Ddef

   minchk = 0
   !hnb      IF      ((ABS(DMIN+999.).LT.0.01)
   !hnb     1  .OR.  ((DVAL.GE.0.0) .AND. (DVAL.GE.DMIN*FACT))
   !hnb     2  .OR.  ((DVAL.LT.0.0) .AND. (DVAL.GT.DMIN/FACT)))
   !hnb     3        MINCHK= 1
   IF ((abs(Dmin + 999.0) < (DP1min - 1.0)) .OR. ((Dval >= 0.0) .AND. (Dval >= Dmin / fact)) .OR. &
         ((Dval < 0.0) .AND. (Dval > Dmin * fact))) minchk = 1

   maxchk = 0
   !hnb      IF      ((ABS(DMAX+999.).LT.0.01)
   !hnb     1  .OR.  ((DVAL.GE.0.0) .AND. (DVAL.LE.DMAX/FACT))
   !hnb     2  .OR.  ((DVAL.LT.0.0) .AND. (DVAL.LT.DMAX/FACT)))
   !hnb     3        MAXCHK= 1
   IF ((abs(Dmax + 999.0) < (DP1min - 1.0)) .OR. ((Dval >= 0.0) .AND. (Dval <= Dmax * fact)) .OR. &
         ((Dval < 0.0) .AND. (Dval < Dmax / fact))) maxchk = 1

   IF (minchk == 1 .AND. maxchk == 1) Dchk = 1

END SUBROUTINE chkdpr


! SUBROUTINE decprc was moved from '../UTNUMB.F90'
SUBROUTINE decprc(Sigdig, Decpla, Rval)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Adjust a real value to contain a specified
   !     number of significant digits and decimal places.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Sigdig
   INTEGER, INTENT(IN) :: Decpla
   REAL, INTENT(INOUT) :: Rval

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SIGDIG - desired number of significant digits
   !     DECPLA - desired number of decimal places
   !     RVAL   - real value

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, ilen
   CHARACTER(1), DIMENSION(20) :: str

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: chrdec
   INTEGER, EXTERNAL :: lenstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL decchx

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     put real value into string with desired number of significant digits
   ilen = 20
   CALL decchx(Rval, ilen, Sigdig, Decpla, str)
   !     determine output length of string
   i = lenstr(ilen, str)
   !     get adjusted real value from string
   Rval = chrdec(i, str)

END SUBROUTINE decprc


! SUBROUTINE shiftd was moved from '../UTNUMB.F90'
SUBROUTINE shiftd(Len, Val, Valtol, X, Ipos)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Moves all array elements equal to VAL to end of array,
   !     shifting remaining elements forward, preserving their order.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   REAL(KIND=REAL64), INTENT(IN) :: Val
   REAL(KIND=REAL64), INTENT(IN) :: Valtol
   REAL(KIND=REAL64), INTENT(INOUT), DIMENSION(Len) :: X
   INTEGER, INTENT(OUT) :: Ipos

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - array length
   !     VAL    - value to be moved to end of array
   !     VALTOL - tolerance for determining how close array elements
   !              need to be to VAL to be moved to end of array
   !     X      - double precision array
   !     IPOS   - position of last "good" value, when all VALs moved to end

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, indx, lenarr, valcnt
   REAL(KIND=REAL64) :: tmpval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     determine number of values to be moved to end
   valcnt = 0
   DO i = 1, Len
      IF (abs(X(i) - Val) <= Valtol) valcnt = valcnt + 1
   END DO

   !     determine position of last "good" value when done shifting ele.s
   Ipos = Len - valcnt

   lenarr = Len
   indx = 1
   IF (valcnt > 0 .AND. valcnt < Len) THEN
      Loop_1_1: DO
         !       at least one value to move, but all elements not equal to VAL
         IF (abs(X(indx) - Val) <= Valtol) THEN
            tmpval = X(indx)
            !           shift array elements left
            DO i = indx, lenarr - 1
               X(i) = X(i + 1)
            END DO
            !           place value in last position
            X(lenarr) = tmpval
            lenarr = lenarr - 1
            !           decrement number of values to be moved
            valcnt = valcnt - 1
         ELSE
            indx = indx + 1
         END IF
         IF (valcnt == 0) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

END SUBROUTINE shiftd


! SUBROUTINE shifti was moved from '../UTNUMB.F90'
SUBROUTINE shifti(Len, Val, Valtol, X, Ipos)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Moves all array elements equal to VAL to end of array,
   !     shifting remaining elements forward, preserving their order.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   INTEGER, INTENT(IN) :: Val
   INTEGER, INTENT(IN) :: Valtol
   INTEGER, INTENT(INOUT), DIMENSION(Len) :: X
   INTEGER, INTENT(OUT) :: Ipos

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - array length
   !     VAL    - value to be moved to end of array
   !     VALTOL - tolerance for determining how close array elements
   !              need to be to VAL to be moved to end of array
   !     X      - integer array
   !     IPOS   - position of last "good" value, when all VALs moved to end

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, indx, lenarr, tmpval, valcnt

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     determine number of values to be moved to end
   valcnt = 0
   DO i = 1, Len
      IF (abs(X(i) - Val) <= Valtol) valcnt = valcnt + 1
   END DO

   !     determine position of last "good" value when done shifting ele.s
   Ipos = Len - valcnt

   lenarr = Len
   indx = 1
   IF (valcnt > 0 .AND. valcnt < Len) THEN
      Loop_1_1: DO
         !       at least one value to move, but all elements not equal to VAL
         IF (abs(X(indx) - Val) <= Valtol) THEN
            tmpval = X(indx)
            !           shift array elements left
            DO i = indx, lenarr - 1
               X(i) = X(i + 1)
            END DO
            !           place value in last position
            X(lenarr) = tmpval
            lenarr = lenarr - 1
            !           decrement number of values to be moved
            valcnt = valcnt - 1
         ELSE
            indx = indx + 1
         END IF
         IF (valcnt == 0) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

END SUBROUTINE shifti


! SUBROUTINE shiftr was moved from '../UTNUMB.F90'
SUBROUTINE shiftr(Len, Val, Valtol, X, Ipos)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Moves all array elements equal to VAL to end of array,
   !     shifting remaining elements forward, preserving their order.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   REAL, INTENT(IN) :: Val
   REAL, INTENT(IN) :: Valtol
   REAL, INTENT(INOUT), DIMENSION(Len) :: X
   INTEGER, INTENT(OUT) :: Ipos

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - array length
   !     VAL    - value to be moved to end of array
   !     VALTOL - tolerance for determining how close array elements
   !              need to be to VAL to be moved to end of array
   !     X      - real array
   !     IPOS   - position of last "good" value, when all VALs moved to end

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, indx, lenarr, valcnt
   REAL :: tmpval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     determine number of values to be moved to end
   valcnt = 0
   DO i = 1, Len
      IF (abs(X(i) - Val) <= Valtol) valcnt = valcnt + 1
   END DO

   !     determine position of last "good" value when done shifting ele.s
   Ipos = Len - valcnt

   lenarr = Len
   indx = 1
   IF (valcnt > 0 .AND. valcnt < Len) THEN
      Loop_1_1: DO
         !       at least one value to move, but all elements not equal to VAL
         IF (abs(X(indx) - Val) <= Valtol) THEN
            tmpval = X(indx)
            !           shift array elements left
            DO i = indx, lenarr - 1
               X(i) = X(i + 1)
            END DO
            !           place value in last position
            X(lenarr) = tmpval
            lenarr = lenarr - 1
            !           decrement number of values to be moved
            valcnt = valcnt - 1
         ELSE
            indx = indx + 1
         END IF
         IF (valcnt == 0) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

END SUBROUTINE shiftr


! SUBROUTINE utvrsn was moved from '../UTNUMB.F90'
SUBROUTINE utvrsn
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Dummy routine to include unix what version information for the
   !     util library.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(LEN=64) :: versn

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +
   INCLUDE 'FVERSN.INC'

   !  + + + END SPECIFICATIONS + + +

END SUBROUTINE utvrsn

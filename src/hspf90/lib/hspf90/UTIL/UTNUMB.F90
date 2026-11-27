!     utnumb.f 2.1 9/4/91

SUBROUTINE chkint(Imin, Imax, Idef, Ival, Ichk)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Check the integer IVAL against the minimum (IMIN)
   !     and maximum (IMAX) values.  IVAL is set to the
   !     default (IDEF) if IVAL is zero.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Imin
   INTEGER, INTENT(IN) :: Imax
   INTEGER, INTENT(IN) :: Idef
   INTEGER, INTENT(INOUT) :: Ival
   INTEGER, INTENT(OUT) :: Ichk

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IMIN   - minimum allowable value, -999 if there is no minimum
   !     IMAX   - maximum allowable value, -999 if there is no maximum
   !     IDEF   - default value, or -999 if there is no default
   !     IVAL   - value to be checked
   !     ICHK   - indicator flag for valid IVAL
   !              0 - invalid IVAL
   !              1 - valid IVAL

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Ichk = 0
   IF (Ival == 0) Ival = Idef
   IF (Ival >= Imin .AND. Ival <= Imax) Ichk = 1
   IF (Ival >= Imin .AND. Imax == -999) Ichk = 1
   IF (Imin == -999 .AND. Ival <= Imax) Ichk = 1
   IF (Imin == -999 .AND. Imax == -999) Ichk = 1

END SUBROUTINE chkint


SUBROUTINE chkrea(Rmin, Rmax, Rdef, Rval, Rchk)
   USE hspf_numeric_constant_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Check the real RVAL against the minimum (RMIN)
   !     and maximum (RMAX) values.  RVAL is set to the
   !     default (RDEF) if RVAL is zero.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Rmin
   REAL, INTENT(IN) :: Rmax
   REAL, INTENT(IN) :: Rdef
   REAL, INTENT(INOUT) :: Rval
   INTEGER, INTENT(OUT) :: Rchk

   !  + + + ARGUMENT DEFINITIONS + + +
   !     RMIN   - minimum allowable value, -999. if there is no minimum
   !     RMAX   - maximum allowable value, -999. if there is no maximum
   !     RDEF   - default value, or -999. if there is no default
   !     RVAL   - value to be checked
   !     RCHK   - indicator flag for valid RVAL
   !              0 - invalid RVAL
   !              1 - valid RVAL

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

   Rchk = 0
   !hnb      FACT= 0.999
   fact = RP1min
   !hnb      IF (ABS(RVAL).LT.1.0E-20)  RVAL= RDEF
   IF (abs(Rval) <= R0min) Rval = Rdef

   minchk = 0
   !hnb      IF      ((ABS(RMIN+999.).LT.0.01)
   !hnb     1  .OR.  ((RVAL.GE.0.0) .AND. (RVAL.GE.RMIN*FACT))
   !hnb     2  .OR.  ((RVAL.LT.0.0) .AND. (RVAL.GT.RMIN/FACT)))
   !hnb     3        MINCHK= 1
   IF ((abs(Rmin + 999.0) < (RP1min - 1.0)) .OR. ((Rval >= 0.0) .AND. (Rval >= Rmin / fact)) .OR. &
         & ((Rval < 0.0) .AND. (Rval > Rmin * fact))) minchk = 1

   maxchk = 0
   !hnb      IF      ((ABS(RMAX+999.).LT.0.01)
   !hnb     1  .OR.  ((RVAL.GE.0.0) .AND. (RVAL.LE.RMAX/FACT))
   !hnb     2  .OR.  ((RVAL.LT.0.0) .AND. (RVAL.LT.RMAX/FACT)))
   !hnb     3        MAXCHK= 1
   IF ((abs(Rmax + 999.0) < (RP1min - 1.0)) .OR. ((Rval >= 0.0) .AND. (Rval <= Rmax * fact)) .OR. &
         & ((Rval < 0.0) .AND. (Rval < Rmax / fact))) maxchk = 1

   IF (minchk == 1 .AND. maxchk == 1) Rchk = 1

END SUBROUTINE chkrea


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
         & ((Dval < 0.0) .AND. (Dval > Dmin * fact))) minchk = 1

   maxchk = 0
   !hnb      IF      ((ABS(DMAX+999.).LT.0.01)
   !hnb     1  .OR.  ((DVAL.GE.0.0) .AND. (DVAL.LE.DMAX/FACT))
   !hnb     2  .OR.  ((DVAL.LT.0.0) .AND. (DVAL.LT.DMAX/FACT)))
   !hnb     3        MAXCHK= 1
   IF ((abs(Dmax + 999.0) < (DP1min - 1.0)) .OR. ((Dval >= 0.0) .AND. (Dval <= Dmax * fact)) .OR. &
         & ((Dval < 0.0) .AND. (Dval < Dmax / fact))) maxchk = 1

   IF (minchk == 1 .AND. maxchk == 1) Dchk = 1

END SUBROUTINE chkdpr


SUBROUTINE numini
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32, &
         REAL32, &
         REAL64
   USE hspf_numeric_format_functions, ONLY: rnop
   USE hspf_numeric_constant_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Initialize machine dependent floating point constants.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !     numeric constants

   !  + + + SAVES + + +
   INTEGER, SAVE :: initfg

   !  + + + LOCAL VARIABLES + + +
   REAL(KIND=REAL64) :: d1, d2, d3, d4
   INTEGER(KIND=INT32) :: d2prec, r2prec, ti
   INTEGER :: precfg
   REAL(KIND=REAL32) :: r1, r2, r3, r4, tr

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA initfg/0/

   !  + + + EXTERNALS + + +

   !     + + + EQUIVALENCE STATEMENTS + + +
   EQUIVALENCE(tr, ti)

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (initfg == 0) THEN
      !       Need to calculate machine dependent numeric constants.
      !       Set flag to do so only once.
      initfg = 1

      !       Determine the number of decimal digits of REAL precision number and
      !       the smallest REAL greater than 1.0.
      !       First find the number of significant binary digits, then convert
      !       it to the number of significant decimal digits.  Any machine used
      !       today is going to have more than 7 binary digits of precision
      !       (actually, we're cheating, because 1 is added to R2PREC after
      !       it is tested.  This usually results in 7 decimal digits of
      !       precision, which is usually the case, whereas strictly
      !       speaking only 6 decimal digits are guaranteed, and 6 is
      !       usually the result if R2PREC is initialized to 6).
      r2prec = 7
      r1 = 1.0
      r2 = 0.0078125
      Loop_1_1: DO
         !         loop until PRECFG=1
         precfg = 0
         r3 = r1 + r2
         !         this 'nop' keeps Ryan/McFarland optimization honest.  Without it,
         !         the precision of an 80 bit floating point register is computed
         !         (instead of a 4-byte real) when R/M optimization is turned on.
         !         You can comment out the call to NOP if you observe that by
         !         doing so DECCHR doesn't provide extra digits of precision.
         r4 = rnop(r3)
         !         The following conditional causes a warning on the PRIME,
         !         but this statement needs to be left as is since we are looking
         !         for the case of the two real numbers being exactly the same
         !         to help determine the precision of the machine.
         IF (r1/=r3) THEN
            RP1min = r3
            r2prec = r2prec + 1
            r2 = r2 / 2.0
            precfg = 1
         END IF
         IF (precfg/=1) THEN

            RPrec = int(log10(2.0**r2prec))

            !       Determine the number of decimal digits of the typical DOUBLE precision
            !       number and the smallest DOUBLE greater than 1.0D0.
            d2prec = 7
            d1 = 1.0D0
            d2 = 0.0078125D0
            DO
               !         loop until PRECFG=1
               precfg = 0
               d3 = d1 + d2
               !         this 'nop' keeps Ryan/McFarland optimization honest.  Without it,
               !         the precision of an 80 bit floating point register is computed
               !         (instead of a 4-byte real) when R/M optimization is turned on.
               !         You can comment out the call to NOP if you observe that by
               !         doing so DECCHR doesn't provide extra digits of precision.
               d4 = rnop(d3)
               !         The following conditional causes a warning on the PRIME,
               !         but this statement needs to be left as is since we are looking
               !         for the case of the two real numbers being exactly the same
               !         to help determine the precision of the machine.
               IF (d1/=d3) THEN
                  DP1min = d3
                  d2prec = d2prec + 1
                  d2 = d2 / 2.0D0
                  precfg = 1
               END IF
               IF (precfg/=1) THEN

                  DPrec = int(log10(2.0D0**d2prec))

                  tr = 1.0
                  IF (ti == 1065353216) THEN
                     !         this should be the case for the Sun or Ryan/McFarland
                     r1 = 1.0E-19
                     R0min = 1.1754945E-19 * r1
                     r1 = 1.0E+19
                     R0max = 3.40282347E+19 * r1
                     !         On DG (unix) system, RP1MIN is calculated a little too small
                     !         to have the needed correcting effect in DECCHR/DPRCHR when
                     !         using LOG10 intrinsics on those machines.  Thus, increase it a
                     !         little bit to force correction. (also see DP1MIN below)
                     RP1min = RP1min**4
                     d1 = 1.0D-28
                     D0min = (2.22507385850720219D-28 * d1**10)
                     d1 = 1.0D+28
                     D0max = (1.7976931348623157D0 * d1**11)
                     DP1min = DP1min**4
                  ELSE IF (ti == 16512) THEN
                     !         this should be the case for the VAX
                     r1 = 1.0E-20
                     R0min = 2.9387359E-19 * r1
                     r1 = 1.0E+18
                     R0max = 1.7014117E+20 * r1
                     IF (DPrec == 17) THEN
                        !            this should be the case for the default /NOG_FLOAT compiler
                        ! option
                        d1 = 1.0D-20
                        D0min = 2.938735877055719D-19 * d1
                        d1 = 1.0E+19
                        D0max = 1.7014118346046923D+19 * d1
                     ELSE IF (DPrec == 16) THEN
                        !            this should be the case for the /G_FLOAT option
                        d3 = 1.0D-21
                        d4 = 1.0D-20
                        D0min = (5.562684646268008D-20) * (d4**5) * (d3**9)
                        d3 = 1.0D+21
                        d4 = 1.0D+20
                        D0max = (8.988465674311578D+21) * (d3**6) * (d4**8)
                     ELSE
                        !            assume D_FLOAT real*8 type
                        WRITE(*, 99001)

                        !     + + + OUTPUT FORMATS + + +
                        99001 FORMAT( &
                              &" UNKNOWN DOUBLE PRECISION FORMAT, using default double pre    " // &
                              "  cision values!" &
                              & )
                        d1 = 1.0D-20
                        D0min = 2.938735877055719D-19 * d1
                        d1 = 1.0E+19
                        D0max = 1.7014118346046923D+19 * d1
                     END IF
                  ELSE
                     !         not quite sure of machine type
                     WRITE(*, 99002)
                     99002 FORMAT(" UNKNOWN MACHINE TYPE, using default precision values!")
                     r1 = 1.0E-19
                     R0min = 1.1754945E-19 * r1
                     r1 = 1.0E+18
                     !         On PRIME system, RP1MIN is calculated a little too small
                     !         to have the needed correcting effect in DECCHR/DPRCHR when
                     !         using LOG10 intrinsics on those machines.  Thus, increase it a
                     !         little bit to force correction. (also see DP1MIN below)
                     RP1min = RP1min**4
                     R0max = 1.7014117E+20 * r1
                     d1 = 1.0D-20
                     D0min = 2.938735877055719D-19 * d1
                     d1 = 1.0E+19
                     D0max = 1.7014118346046923D+19 * d1
                     DP1min = DP1min**4
                  END IF
                  EXIT Loop_1_1
               END IF
            END DO
         END IF
      END DO Loop_1_1
   END IF

END SUBROUTINE numini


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

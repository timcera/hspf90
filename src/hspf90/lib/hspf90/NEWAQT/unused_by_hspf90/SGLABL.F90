!

SUBROUTINE sglabl(Ndsn, Cscenm, Clocnm, Cconnm, Tu, Dtran, Which, Typind, Cntcon, Cntsen, Cntloc, &
      & Alab, Yrlab, Yllab, Titl, Clab, Ctran, Ctunit)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMAXD.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ndsn
   CHARACTER(8), INTENT(IN), DIMENSION(Ndsn) :: Cscenm
   CHARACTER(8), INTENT(IN), DIMENSION(Ndsn) :: Clocnm
   CHARACTER(8), INTENT(IN), DIMENSION(Ndsn) :: Cconnm
   INTEGER, INTENT(IN) :: Tu
   INTEGER, INTENT(IN) :: Dtran
   INTEGER, INTENT(OUT), DIMENSION(Ndsn) :: Which
   INTEGER, INTENT(OUT), DIMENSION(Ndsn) :: Typind
   INTEGER, INTENT(INOUT) :: Cntcon
   INTEGER, INTENT(IN) :: Cntsen
   INTEGER, INTENT(IN) :: Cntloc
   CHARACTER(80), INTENT(OUT) :: Alab
   CHARACTER(80), INTENT(OUT) :: Yrlab
   CHARACTER(80), INTENT(OUT) :: Yllab
   CHARACTER(240), INTENT(OUT) :: Titl
   CHARACTER(20), INTENT(OUT), DIMENSION(Ndsn) :: Clab
   CHARACTER(8), INTENT(INOUT) :: Ctran
   CHARACTER(8), INTENT(INOUT) :: Ctunit
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: blnk
   CHARACTER(1), DIMENSION(8) :: cconn1, clocn1, cscen1
   INTEGER :: clen, i, i8, j, llen, precfg, slen
   CHARACTER(8) :: ctmp
   INTEGER, EXTERNAL :: lenstr
   CHARACTER(8), DIMENSION(MAXD) :: unicon, uniloc, unisen
   EXTERNAL cvarar, struni
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     creates labels for scenario generator plots

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NDSN   - number of data sets for which to set labels
   !     CNTCON - count of constituents
   !     CNTSEN - count of scenarios
   !     CNTLOC - count of locations
   !     WHICH  - which axis flag
   !     TYPIND -
   !     CSCENM - scenario names
   !     CLOCNM - location names
   !     CCONNM - constituent names
   !     CLAB   - plot label
   !     YRLAB  - right axis label
   !     YLLAB  - left axis label
   !     ALAB   - aux axis label
   !     TITL   - title of plot
   !     TU     - time units for data
   !     DTRAN  - transformation function for data
   !     CTRAN  -
   !     CTUNIT -

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i8 = 8
   Yrlab = " "
   Yllab = " "
   blnk = " "
   precfg = 0

   IF (Dtran == 0) THEN
      Ctran = "MEAN   "
   ELSE IF (Dtran == 1) THEN
      Ctran = "SUMMED "
   ELSE IF (Dtran == 2) THEN
      Ctran = "MAXIMUM"
   ELSE IF (Dtran == 3) THEN
      Ctran = "MINIMUM"
   END IF
   IF (Tu == 1) THEN
      Ctunit = "SECONDLY"
   ELSE IF (Tu == 2) THEN
      Ctunit = "MINUTELY"
   ELSE IF (Tu == 3) THEN
      Ctunit = "HOURLY  "
   ELSE IF (Tu == 4) THEN
      Ctunit = "DAILY   "
   ELSE IF (Tu == 5) THEN
      Ctunit = "MONTHLY "
   ELSE IF (Tu == 6) THEN
      Ctunit = "YEARLY  "
   END IF

   IF (Ndsn == 1) THEN
      !       only one curve, put all info in title
      Alab = " "
      Yrlab = " "
      Yllab = Cconnm(1)
      Titl = Ctunit // " " // Ctran // " " // Cscenm(1) // " " // Cconnm(1) // " at " // Clocnm(1)
      Clab(1) = Cscenm(1) // " " // Clocnm(1)
      Which(1) = 1
      Typind(1) = 1
   ELSE
      !       count occurances of locations
      CALL struni(Ndsn, Clocnm, Cntloc, uniloc)
      !       count occurances of constit
      CALL struni(Ndsn, Cconnm, Cntcon, unicon)
      !       count occurances of scenarios
      CALL struni(Ndsn, Cscenm, Cntsen, unisen)
      DO i = 1, Ndsn
         ctmp = Cconnm(i)
         IF (ctmp(1:2) == "PR" .AND. Cntcon > 1) THEN
            !           precip on aux axis
            Which(i) = 3
            Alab = ctmp
            !             reduce count of constit for moved prec
            IF (precfg == 0) Cntcon = Cntcon - 1
            precfg = 1
         ELSE IF (Yllab == " " .OR. Yllab == Cconnm(i)) THEN
            !           we are plotting another constituent on left
            Yllab = Cconnm(i)
            Which(i) = 1
         ELSE
            !           put on right for lack of a better place
            Yrlab = Cconnm(i)
            Which(i) = 2
         END IF
         Typind(i) = i
      END DO

      IF (Cntcon == 1 .AND. Cntloc == 1 .AND. precfg == 0) THEN
         !         only scen varies
         Titl = Ctunit // " " // Ctran // " " // Cconnm(1) // " at " // Clocnm(1)
         DO i = 1, Ndsn
            Clab(i) = Cscenm(i)
         END DO
      ELSE IF (Cntsen == 1 .AND. Cntloc == 1) THEN
         !         only const varies
         Titl = Ctunit // " " // Ctran // " " // Cscenm(1) // " at " // Clocnm(1)
         DO i = 1, Ndsn
            Clab(i) = Cconnm(i)
         END DO
      ELSE IF (Cntsen == 1 .AND. Cntcon == 1) THEN
         !         only locn varies
         Titl = Ctunit // " " // Ctran // " " // Cscenm(1) // " " // Cconnm(1)
         DO i = 1, Ndsn
            Clab(i) = Clocnm(i)
         END DO
      ELSE IF (Cntloc == 1) THEN
         !         scen and con vary
         Titl = "Analysis Plot for " // Ctunit // " " // Ctran // " " // " at " // Clocnm(1)
         DO i = 1, Ndsn
            Clab(i) = Cscenm(i) // " " // Cconnm(i)
         END DO
      ELSE IF (Cntcon == 1) THEN
         !         scen and loc vary
         Titl = "Analysis Plot for " // Ctunit // " " // Ctran // " " // Cconnm(1)
         DO i = 1, Ndsn
            Clab(i) = Cscenm(i) // " " // Clocnm(i)
         END DO
      ELSE IF (Cntsen == 1) THEN
         !         locn and con vary
         Titl = "Analysis Plot for " // Ctunit // " " // Ctran // " " // Cscenm(1)
         DO i = 1, Ndsn
            Clab(i) = Clocnm(i) // " " // Cconnm(i)
         END DO
      ELSE
         !         everything varies
         Titl = "Analysis Plot for " // Ctunit // " " // Ctran // " Values"
         !         initialize curve labels scenario name, reach name
         DO i = 1, Ndsn
            !           build headers for legend
            CALL cvarar(i8, Cscenm(i), i8, cscen1)
            CALL cvarar(i8, Clocnm(i), i8, clocn1)
            CALL cvarar(i8, Cconnm(i), i8, cconn1)
            Clab(i) = " "
            slen = lenstr(i8, cscen1)
            llen = lenstr(i8, clocn1)
            clen = lenstr(i8, cconn1)
            !             only 20 chars allowed, need to shorten
            IF (slen + llen + 2 + clen > 20) clen = 18 - slen - llen
            WRITE(Clab(i), 99001)(cscen1(j), j = 1, slen), blnk, (clocn1(j), j = 1, llen), blnk, &
                  & (cconn1(j), j = 1, clen)

            !     + + + OUTPUT FORMATS + + +
            99001 FORMAT(20A1)
            !            CLAB(I) = CSCENM(I) // ' ' // CLOCNM(I) // ' ' //CCONNM(I)
            WRITE(99, *) Cscenm(i), Clocnm(i), Cconnm(i)
         END DO
      END IF
   END IF

END SUBROUTINE sglabl


SUBROUTINE struni(Nstr, Str, Cnt, Ustr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nstr
   CHARACTER(8), INTENT(IN), DIMENSION(Nstr) :: Str
   INTEGER, INTENT(IN) :: Cnt
   CHARACTER(8), INTENT(INOUT), DIMENSION(Nstr) :: Ustr
   !
   ! Local variable declarations
   !
   INTEGER :: i, j, match
   INTEGER :: cnt_local
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     determine unique strings in str

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NSTR   - number of strings to search
   !     STR    - strings to search
   !     CNT    - count of unique strings
   !     USTR   - unique strings

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   !     first string is unique
   cnt_local = 1
   Ustr(cnt_local) = Str(1)
   DO i = 2, Nstr
      !       look thru other strings
      match = 0
      DO j = 1, cnt_local
         !         look thru existing uniques
         !           not unique
         IF (Str(i) == Ustr(j)) match = 1
      END DO
      IF (match == 0) THEN
         !         unique
         cnt_local = cnt_local + 1
         Ustr(cnt_local) = Str(i)
      END IF
   END DO

END SUBROUTINE struni


SUBROUTINE fitlin(Npts, Bufmax, Yx, Acoef, Bcoef, Rsquar)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Bufmax
   INTEGER, INTENT(IN) :: Npts
   REAL, INTENT(IN), DIMENSION(Bufmax) :: Yx
   REAL, INTENT(INOUT) :: Acoef
   REAL, INTENT(INOUT) :: Bcoef
   REAL, INTENT(OUT) :: Rsquar
   !
   ! Local variable declarations
   !
   REAL :: avg1, avg2, sum1, sum2, sum3, sum4
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     fit a line through a set of data points using least squares
   !     regression.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NPTS   - number of points (number of time steps)
   !     BUFMAX - size of data buffer YX
   !     YX     - data buffer
   !     ACOEF  - 'a' coefficient in regression line (y=ax+b)
   !     BCOEF  - 'b' coefficient in regression line (y=ax+b)
   !     RSQUAR - 'r squared', the coefficient of determination

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   sum1 = 0.0
   sum2 = 0.0
   sum3 = 0.0
   sum4 = 0.0

   DO i = 1, Npts
      sum1 = sum1 + Yx(i)
      sum2 = sum2 + Yx(i + Npts)
   END DO

   IF (sum1 > 0.0 .AND. sum2 > 0.0) THEN
      !       go ahead and compute
      avg1 = sum1 / Npts
      avg2 = sum2 / Npts

      DO i = 1, Npts
         sum3 = sum3 + ((Yx(i) - avg1) * (Yx(i + Npts) - avg2))
         sum4 = sum4 + ((Yx(i + Npts) - avg2) * (Yx(i + Npts) - avg2))
      END DO

      Acoef = sum3 / sum4
      Bcoef = avg1 - (Acoef * avg2)
      !       Y = ACOEF*X + BCOEF

      sum1 = 0
      sum2 = 0
      DO i = 1, Npts
         sum1 = sum1 + ( &
               (Acoef * Yx(i + Npts) + Bcoef - avg1) * (Acoef * Yx(i + Npts) + Bcoef - avg1))
         sum2 = sum2 + ((Yx(i) - avg1) * (Yx(i) - avg1))
      END DO
      Rsquar = sum1 / sum2
   ELSE
      !       regression doesnt make sense, return zeros
      Acoef = 0.0
      Bcoef = 0.0
      Rsquar = 0.0
   END IF

END SUBROUTINE fitlin

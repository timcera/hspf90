!

SUBROUTINE pra193(Messfl, Wdmfl, Igr, Apnam, Dsncnt, Dsnbmx, Dsnbuf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dsnbmx
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmfl
   INTEGER, INTENT(IN) :: Igr
   CHARACTER(11), INTENT(IN) :: Apnam
   INTEGER, INTENT(INOUT) :: Dsncnt
   INTEGER, INTENT(INOUT), DIMENSION(Dsnbmx) :: Dsnbuf
   !
   ! Local variable declarations
   !
   INTEGER, SAVE :: chgdat, i1, logarh, sclu, scnout, wout
   INTEGER :: delfg, devcod, devtyp, fprt, iclos, icnt, ind, iplot, iwait, nbyr, neyr, resp, &
         & retcod, sgrp, wsid
   CHARACTER(64) :: flname
   CHARACTER(8), DIMENSION(1) :: lpthnm
   CHARACTER(8) :: pthnam
   EXTERNAL anprgt, getfun, gpdevc, gpinit, lgpfit, pdnplt, praopt, prntxt, prwmse, qfclos, qresp, &
         & zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Fit a log Pearson Type III distribution to one or more
   !     sets of input data.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for main message file
   !     WDMFL  - Fortran unit number for users WDM file
   !     IGR    - graphics available flag
   !              1 - graphics available
   !              2 - graphics not available
   !     APNAM  - program name and version
   !     DSNCNT - number of data sets in the buffer
   !     DSNBMX - maximum size of data set buffer
   !     DSNBUF - array of data set numbers to be processed

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     CHGDAT - change data period flag
   !              1 - use Full period for each data set
   !              2 - use Common period for all data sets
   !              3 - Specify period for each data set
   !     LOGARH - flag for log transformation (base 10)
   !              1 - yes
   !              2 - no
   !     SCNOUT - option flag for displaying statistics on screen
   !              1 - do not display on screen
   !              2 - display statistics on screen
   !     WOUT   - option flag for saving statistics to wdm file
   !              1 - do not output to wdm
   !              2 - save statistics to wdm file

   !     + + + EXTERNALS + + +

   DATA sclu, chgdat, logarh, scnout, wout, i1/153, 1, 1, 1, 2, 1/

   !     + + + END SPECIFICATIONS + + +

   !     initialize output parameters
   flname = "frqncy.out"
   fprt = 0
   IF (Igr == 1) THEN
      !       init to output graphics
      iplot = 1
   ELSE
      !       graphics not available
      iplot = 0
   END IF

   resp = 1
   Loop_1_2: DO
      !       resp: 1-Select, 2-Options, 3-Analyze, 4-Return
      lpthnm(1) = "S"
      CALL zwnsop(i1, lpthnm)
      sgrp = 1
      CALL qresp(Messfl, sclu, sgrp, resp)
      IF (resp == 1) THEN
         !         select datasets
         pthnam = "SF      "
         CALL prwmse(Messfl, Wdmfl, Dsnbmx, pthnam, Dsnbuf, Dsncnt)
         resp = 2
      ELSE IF (resp == 2) THEN
         !         modify output options
         CALL praopt(Messfl, sclu, Wdmfl, Dsncnt, Dsnbuf, Igr, flname, fprt, iplot, wout, scnout, &
               & chgdat, nbyr, neyr, logarh)
         resp = 3
      ELSE IF (resp == 3 .AND. Dsncnt > 0) THEN
         !         perform analysis
         IF (fprt == 0) THEN
            !           no output file open, open default
            CALL getfun(i1, fprt)
            flname = "frqncy.out"
            OPEN(UNIT = fprt, FILE=flname, STATUS="UNKNOWN")
         END IF
         icnt = 0
         CALL gpinit
         !kmf      set default device to screen, Dec 06 2000
         devtyp = 1
         ind = 39 + devtyp
         CALL anprgt(ind, devcod)
         CALL gpdevc(devtyp, devcod)
         Loop_2_1: DO
            !kmf      end set default device, kmf, Dec 06 2000

            !           begin loop for each station
            icnt = icnt + 1
            CALL lgpfit(Messfl, sclu, Wdmfl, fprt, Dsnbuf(icnt), Apnam, scnout, wout, iplot, &
                  & logarh, chgdat, nbyr, neyr, retcod)
            IF (icnt >= Dsncnt) THEN
               !         close workstations
               wsid = 1
               iclos = 1
               iwait = 0
               CALL pdnplt(wsid, iclos, iwait)
               resp = 1
               EXIT Loop_2_1
            END IF
         END DO Loop_2_1
      ELSE IF (resp == 3 .AND. Dsncnt <= 0) THEN
         !         no data sets to work with
         sgrp = 18
         CALL prntxt(Messfl, sclu, sgrp)
         resp = 1
      END IF
      IF (resp == 4) THEN

         delfg = 0
         CALL qfclos(fprt, delfg)
         EXIT Loop_1_2
      END IF
   END DO Loop_1_2

END SUBROUTINE pra193


SUBROUTINE lgpfit(Messfl, Sclu, Wdmfl, Fprt, Dsn, Apnam, Scnout, Wout, Iplot, Logarh, Chgdat, &
      & Nbyr, Neyr, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PA193.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Wdmfl
   INTEGER, INTENT(IN) :: Fprt
   INTEGER, INTENT(IN) :: Dsn
   CHARACTER(11), INTENT(IN) :: Apnam
   INTEGER, INTENT(IN) :: Scnout
   INTEGER, INTENT(IN) :: Wout
   INTEGER, INTENT(IN) :: Iplot
   INTEGER, INTENT(IN) :: Logarh
   INTEGER, INTENT(IN) :: Chgdat
   INTEGER, INTENT(IN) :: Nbyr
   INTEGER, INTENT(IN) :: Neyr
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   REAL, DIMENSION(13) :: adp, p, q, qnew, ri
   CHARACTER(6), DIMENSION(19) :: atrsav
   REAL, DIMENSION(27) :: c, ccpa, se
   REAL :: cvr, scc, seskew, skew, std, var, xbar
   INTEGER :: devtyp, i, i1, ilh, iret, len, mxyr, ned, nem, nmdays, nmo, nneg, npos, nqs, nsd, &
         & nsm, numons, nzi, sgrp, tcnt
   CHARACTER(9), DIMENSION(12), SAVE :: month
   REAL, DIMENSION(22) :: rsout
   CHARACTER(1), DIMENSION(80) :: statn
   REAL, DIMENSION(MXYRS) :: x, y
   EXTERNAL lgpplt, lgpst1, lgpst2, lpinpt, lpwdo1, lpwdo2, lpwdo3, pmxtxi, q1edit, q1init, qsetr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Manages the steps in a log pearson fit of annual data.
   !     Calls LPINPT to read data from a wdm file, calls LGPST1 to
   !     compute general statistics (mean, standard deviation, skew,
   !     etc.), LGPST2 to fit curve and compute probability, and
   !     LGPPLT to plot the curves.

   !     + + + HISTORY + + +
   !     wrk 01/12/12  # of rows in n-day tables increased from 11 to 12
   !                   to include the .3333 recurrence interval.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - cluster in message file
   !     WDMFL  - Fortran unit number of wdm file
   !     FPRT   - Fortran unit number for printing
   !     DSN    - Data-set to be analyzed
   !     APNAM  - program name and version
   !     SCNOUT - option flag for displaying statistics on screen
   !              1 - do not display on screen
   !              2 - display statistics on screen
   !     WOUT   - option flag for saving statistics to wdm file
   !              1 - do not output to wdm
   !              2 - save statistics to wdm file
   !     IPLOT  - option flag for plotting
   !              1 - generate frequency plot
   !              0 - do not generate frequency plot
   !     LOGARH - flag for log transformation (base 10)
   !              1 - yes
   !              2 - no
   !     CHGDAT - change data period flag
   !              1 - use Full period for each data set
   !              2 - use Common period for all data sets
   !              3 - Specify period for each data set
   !     NBYR   - beginning year for analysis
   !     NEYR   - ending year for analysis
   !     RETCOD - return code

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     NMDAYS - number of days for flow statistic
   !     ILH    - flag for statistics option
   !              1 - high
   !              2 - low
   !              3 - month
   !     NSM    - start month of season
   !     NSD    - start day of season
   !     NEM    - end month of season
   !     NED    - end day of season
   !     NMO    - number of months in season or period
   !     NZI    - number of years of zero events
   !     NPOS   - number of non-zero years
   !     NNEG   - number of negative years, assumed missing and ignored
   !     LOGARH - flag for log transformation (base 10)
   !              1 - yes
   !              2 - no

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA month/"  January", " February", "    March", "    April", "      May", "     June", &
         &"     July", "   August", "September", "  October", " November", " December"/

   !     + + + END SPECIFICATIONS + + +

   devtyp = 1
   i1 = 1
   !     get data
   mxyr = MXYRS
   CALL lpinpt(Messfl, Sclu, Wdmfl, Fprt, Dsn, Scnout, Chgdat, mxyr, Nbyr, Neyr, statn, nmo, nsm, &
         & nsd, nem, ned, npos, nneg, nmdays, numons, nzi, ilh, y, Retcod)
   IF (Retcod == 0) THEN
      IF (ilh == 3) THEN
         !         monthly statistics
         nqs = 12
      ELSE
         !         n-day statistics
         nqs = 11
      END IF

      !       write header and input data
      IF (Logarh == 1) THEN
         WRITE(Fprt, 99001) Apnam

         !     + + + OUTPUT FORMATS + + +
         99001 FORMAT(/, /, "                Log-Pearson Type III Statistics", /, &
               &"                           ", a, /, &
               &"                  (based on USGS Program A193)", //, &
               &"  Notice -- Use of Log-Pearson Type III or Pearson-Type III", /, &
               &"            distributions are for preliminary computations.", /, &
               &"            User is responsible for assessment and ", /, &
               &"            interpretation.")
      ELSE
         WRITE(Fprt, 99002) Apnam
         99002 FORMAT(/, /, "                  Pearson Type III Statistics", /, &
               &"                           ", a, /, &
               &"                  (based on USGS Program A193)", //, &
               &"  Notice -- Use of Pearson Type III distribution is for", /, &
               &"            preliminary computations.  User is responsible", /, &
               &"            for assessment and interpretation.")
      END IF
      WRITE(Fprt, 99003)(statn(i), i = 1, 64)
      99003 FORMAT(//, 15X, 64A1)
      IF (ilh <= 2) THEN
         !         n-day flow statistics
         WRITE(Fprt, 99004) month(nsm), nsd, month(nem), ned, Nbyr, Neyr
         99004 FORMAT(15X, a9, 1X, i2, " - start of season", /, 15X, a9, 1X, i2, &
               " - end of season", /, &
               & 15X, i5, " -", i5, " - time period")
         IF (ilh == 1) THEN
            !           high flow
            WRITE(Fprt, 99006) nmdays
            99006 FORMAT(15X, i3, "-day high", " - parameter")
         ELSE
            !           low flow
            WRITE(Fprt, 99007) nmdays
            99007 FORMAT(15X, i4, "-day low", " - parameter")
         END IF
      ELSE
         !         monthly statistics
         WRITE(Fprt, 99005) nmo, month(nsm), Nbyr, Neyr
         99005 FORMAT(15X, 8X, i4, " - number of months", /, 15X, 3X, a9, " - starting month", /, &
               15X, &
               & i6, " -", i5, " - time period")
         WRITE(Fprt, 99008) numons
         99008 FORMAT(15X, i6, "-month", " - parameter")
      END IF
      WRITE(Fprt, 99009) npos, nzi, nneg, (y(i), i = 1, npos)
      99009 FORMAT(15X, 9X, i3, " - non-zero values", /, 15X, 9X, i3, " - zero values", /, 15X, 9X,&
            i3, &
            &" - negative values (ignored)", //, (5X, 5F12.3))

      IF (npos < 3) THEN
         !         not get enough data for dataset &. Skipping analysis.
         sgrp = 12
         CALL pmxtxi(Messfl, Sclu, sgrp, i1, i1, i1, i1, Dsn)
         Retcod = -5
         !         enough data, continue analysis
      ELSE IF (Scnout == 2) THEN
         !           show data set being analyzed
         sgrp = 13
         CALL pmxtxi(Messfl, Sclu, sgrp, i1, i1, i1, i1, Dsn)
      ELSE
         !           processing data set (print and go)
         sgrp = 34
         CALL pmxtxi(Messfl, Sclu, sgrp, i1, i1, i1, i1, Dsn)
      END IF
   END IF

   !       still ok, comupute statistics
   IF (Retcod == 0) CALL lgpst1(Fprt, y, Logarh, npos, xbar, var, std, skew, seskew, scc, cvr, x, &
         & Retcod)

   IF (Retcod == 0) THEN
      !       successfully computed statistics, table
      IF (Logarh == 2) THEN
         !         statistics, no log transformation
         WRITE(Fprt, 99010) xbar, var, std, skew, seskew, scc, cvr
         99010 FORMAT(//, "  The following 7 statistics are based on non-zero", " values:", //, &
               &"  Mean                             ", f14.3, /, &
               &"  Variance                         ", f14.3, /, &
               &"  Standard Deviation               ", f14.3, /, &
               &"  Skewness                         ", f14.3, /, &
               &"  Standard Error of Skewness       ", f14.3, /, &
               &"  Serial Correlation Coefficient   ", f14.3, /, &
               &"  Coefficient of Variation         ", f14.3)
      ELSE
         !         statistics, with log transformation
         WRITE(Fprt, 99011) xbar, var, std, skew, seskew, scc, cvr
         99011 FORMAT(//, "  The following 7 statistics are based on non-zero", " values:", //, &
               &"  Mean (logs)                             ", f10.3, /, &
               &"  Variance (logs)                         ", f10.3, /, &
               &"  Standard Deviation (logs)               ", f10.3, /, &
               &"  Skewness (logs)                         ", f10.3, /, &
               &"  Standard Error of Skewness (logs)       ", f10.3, /, &
               &"  Serial Correlation Coefficient (logs)   ", f10.3, /, &
               &"  Coefficient of Variation (logs)         ", f10.3)
      END IF
      !         save attributes on wdm file
      IF (Wout == 2) CALL lpwdo1(Wdmfl, Messfl, Sclu, Fprt, Dsn, Logarh, xbar, std, skew, nzi, &
            & npos, atrsav, tcnt, Retcod)
      !       conditional probablility
      CALL lgpst2(npos, nzi, numons, nqs, xbar, std, skew, Logarh, ilh, se, c, ccpa, p, q, adp, &
            & qnew, ri, rsout, Retcod)
   END IF

   IF (Retcod == 0) THEN
      !       successfully computed probabilities, table
      !       Dec 01 - # of rows in n-day tables increased from 11 to 12
      !       to include the .3333 recurrence interval.
      IF (nzi > 0) THEN
         !         zero values, adjusted probablilities
         IF (ilh <= 2) THEN
            !           n-day flow statistics
            IF (ilh == 1) THEN
               !             high flow
               WRITE(Fprt, 99017)
               99017 FORMAT(/, /, &
                     "                                         Adjusted   Adjusted ", /, &
                     &"   Exceedance  Recurrence   Parameter   Exceedance  Parameter", /, &
                     &"  Probability   Interval      Value    Probability    Value  ", /, &
                     &"  -----------  -----------  ---------  -----------  ---------")
            ELSE
               !             low flow
               WRITE(Fprt, 99018)
               99018 FORMAT(/, /, &
                     "      Non-                            Adjusted Non- Adjusted ", /, &
                     &"   Exceedance   Recurrence  Parameter   Exceedance  Parameter", /, &
                     &"  Probability    Interval     Value    Probability    Value  ", /, &
                     &"  -----------  -----------  ---------  -----------  ---------")
            END IF
            WRITE(Fprt, 99020)(p(i), ri(i), q(i), adp(i), qnew(i), i = 1, 12)
            99020 FORMAT(1X, f12.4, 1X, f12.2, f11.3, 1X, f12.4, f11.3)
         ELSE
            !           monthly statistics
            WRITE(Fprt, 99019)
            99019 FORMAT(/, /, "       Non-                Adjusted Non- Adjusted ", /, &
                  &"    Exceedance   Parameter   Exceedance  Parameter", /, &
                  &"   Probability     Value    Probability    Value  ", /, &
                  &"   -----------   ---------  -----------  ---------")
            WRITE(Fprt, 99021)(p(i), q(i), adp(i), qnew(i), i = 1, nqs)
            99021 FORMAT(2X, f12.4, 1X, f11.3, 1X, f12.4, f11.3)
         END IF
         WRITE(Fprt, 99022)
         99022 FORMAT(/, /, "  Note -- Adjusted parameter values include zero values", /, &
               &"          and correspond with non-exceedance probabilities", /, &
               &"          in column 1 and recurrence interval in column 2.", /, &
               &"          Parameter values in column 3 are based on", /, &
               &"          non-zero values.")
         !         no zero data values
      ELSE IF (ilh <= 2) THEN
         !           n-day flow statistics
         IF (ilh == 1) THEN
            !             high flow
            WRITE(Fprt, 99012)

            99012 FORMAT(/, /, "        Exceedance        Recurrence        Parameter", /, &
                  &"        Probability        Interval           Value  ", /, &
                  &"        -----------       ----------        ---------")
         ELSE
            !             low flow
            WRITE(Fprt, 99013)
            99013 FORMAT(/, /, "       Non-exceedance     Recurrence        Parameter", /, &
                  &"        Probability        Interval           Value  ", /, &
                  &"        -----------       ----------        ---------")
         END IF
         WRITE(Fprt, 99015)(p(i), ri(i), q(i), i = 1, 12)
         99015 FORMAT(7X, f12.4, 5X, f12.2, 5X, f12.3)
      ELSE
         !           monthly statistics
         WRITE(Fprt, 99014)
         99014 FORMAT(/, /, "       Non-exceedance      Parameter", /, &
               &"        Probability          Value  ", /, &
               & "        -----------        ---------")
         WRITE(Fprt, 99016)(p(i), q(i), i = 1, nqs)
         99016 FORMAT(7X, f12.4, 5X, f12.3)
      END IF

      IF (Wout == 2) THEN
         !         construct attribute name, find number, put attributes
         IF (ilh <= 2) THEN
            !           for n-day statistics
            CALL lpwdo2(Wdmfl, Messfl, Sclu, Fprt, Dsn, ilh, nmdays, nzi, ri, qnew, q, Scnout, &
                  & tcnt, atrsav)
         ELSE
            !           for n-month statistics
            CALL lpwdo3(Wdmfl, Messfl, Sclu, Fprt, Dsn, nzi, nqs, ri, qnew, q, Scnout, tcnt, &
                  & atrsav)
         END IF
         IF (tcnt > 0) THEN
            !           print out which attributes added
            WRITE(Fprt, 99023) tcnt, Dsn, (atrsav(i), i = 1, tcnt)
            99023 FORMAT(//, i5, " statistics were added as attributes to", " data set", i6, &
                  ":", //, &
                  & (9X, 6(1X, a6)))
         END IF
      END IF

      IF (Scnout == 2) THEN
         !         put results on screen
         sgrp = 40
         CALL q1init(Messfl, Sclu, sgrp)
         len = 22
         CALL qsetr(len, rsout)
         CALL q1edit(iret)
      END IF
      !         generate plot
      IF (Iplot == 1) CALL lgpplt(Messfl, Sclu, statn, npos, nzi, nmdays, Logarh, ilh, nsm, nem, &
            & c, ccpa, se, x, devtyp)
   END IF

   IF (Retcod/=0) THEN
      !       problem with computations
      IF (Retcod == -5) THEN
         !         not enough data values
         WRITE(Fprt, 99024)
         99024 FORMAT(/, " ***", /, " *** Not enough data values, must be at least 3.", /, &
               " ***")
      ELSE IF (Retcod == -7) THEN
         !         too many years
         WRITE(Fprt, 99025) MXYRS, Nbyr, Neyr
         99025 FORMAT(/, " ***", /, " *** Too many years to process", /, &
               " ***         max years =", &
               & i5, /, " ***        begin year =", i5, /, " ***          end year =", i5, /, &
               &" ***")
      ELSE IF (Retcod == -21) THEN
         !         datum too large
         WRITE(Fprt, 99026)
         99026 FORMAT(/, " ***", /, " *** Datum too large or small to process.", /, " ***")
      ELSE IF (Retcod == -22) THEN
         !         mean or variance <= 0, do not continue
         WRITE(Fprt, 99027) xbar, var
         99027 FORMAT(/, " ***", /, " *** Mean or variance is negative or zero", /, &
               &" ***             mean = ", f12.5, /, " ***         variance = ", f12.5, /, &
               &" ***")
      ELSE IF (Retcod == -31) THEN
         !         skew < -3.3 or skew > 3.3
         WRITE(Fprt, 99028) skew
         99028 FORMAT(/, " ***", /, " *** Absolute value of skew is greater than 3.3", /, &
               &" ***             skew = ", f12.5, /, " ***")
      ELSE IF (Retcod == -32) THEN
         !         error in interpolation routine
         WRITE(Fprt, 99029)
         99029 FORMAT(/, " ***", /, " *** Error occurred in interpolation routine.", /, " ***")
      END IF
      WRITE(Fprt, 99030)
      99030 FORMAT(/, " ***", /, " *** No further processing for this data set.", /, " ***")
   END IF

END SUBROUTINE lgpfit


SUBROUTINE lgpst1(Fprt, Y, Logarh, N, Xbar, Var, Std, Skew, Seskew, Scc, Cvr, X, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PA193.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: N
   INTEGER, INTENT(IN) :: Fprt
   REAL, INTENT(IN), DIMENSION(N) :: Y
   INTEGER, INTENT(IN) :: Logarh
   REAL, INTENT(OUT) :: Xbar
   REAL, INTENT(OUT) :: Var
   REAL, INTENT(OUT) :: Std
   REAL, INTENT(OUT) :: Skew
   REAL, INTENT(OUT) :: Seskew
   REAL, INTENT(OUT) :: Scc
   REAL, INTENT(OUT) :: Cvr
   REAL, INTENT(OUT), DIMENSION(N) :: X
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   REAL :: dev, fn, sno, sum1, sum2, sum3, sum4, svar
   INTEGER :: i, nmone
   REAL, DIMENSION(MXYRS) :: xx
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Computes mean, standard deviation, variance, skew, standard
   !     error of skew, serial correlation coefficient, and coefficient
   !     of variation.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     FPRT   - Fortran unit number for error messages
   !     Y      - annual time series
   !     LOGARH - flag for log transformation (base 10)
   !              1 - yes
   !              2 - no
   !     N      - number of years
   !     XBAR   - mean
   !     VAR    - variance
   !     STD    - standard deviation
   !     SKEW   - skewness
   !     SESKEW - standard error of skewness
   !     SCC    - serial correlation coefficient
   !     CVR    - coefficient of variation
   !     X      - annual series
   !              log base 10 tranformation if LOGARH = 1
   !     RETCOD - return code
   !                0 - no problems
   !              -21 - datum value too large or small
   !              -22 - mean or variance <= 0

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + END SPECIFICATIONS + + +

   !     initialize variables
   Retcod = 0
   sum1 = 0.0
   fn = float(N)
   IF (Logarh == 2) THEN
      !       compute with no transformations
      !       accumulate the sum for computation of mean
      DO i = 1, N
         X(i) = Y(i)
         sum1 = sum1 + X(i)
      END DO
   ELSE
      !       convert data to logs base 10
      !       accumulate the sum of the logs for computation of mean
      DO i = 1, N
         X(i) = alog10(Y(i))
         sum1 = sum1 + X(i)
      END DO
   END IF
   !     mean
   Xbar = sum1 / fn

   !     accumulate sum of squares and cube of deviations from mean
   sum2 = 0.0
   sum3 = 0.0
   DO i = 1, N
      dev = X(i) - Xbar
      IF (abs(dev) < 1.0E12) THEN
         sum2 = sum2 + dev * dev
         sum3 = sum3 + dev * dev * dev
      ELSE
         !         datum too large
         WRITE(Fprt, 99001) X(i)

         !     + + + OUTPUT FORMATS + + +
         99001 FORMAT("  *** Datum to large or small to process:", e12.5)
         Retcod = -21
      END IF
   END DO

   !     compute the variance
   Var = sum2 / (fn - 1.0)
   IF (Var > 0.1E-7 .AND. Retcod == 0) THEN
      !       compute the standard deviation
      Std = sqrt(Var)
      !       compute the skewness
      Skew = (fn * sum3) / ((fn - 1.0) * (fn - 2.0) * Std * Std * Std)
      !       compute the standard error of the skewness
      svar = (6.0 * fn * (fn - 1.0)) / ((fn - 2.0) * (fn + 1.0) * (fn + 3.0))
      Seskew = sqrt(svar)
      !       compute serial correlation and coefficient of variation
      sum3 = 0.0
      sno = N - 1
      nmone = N - 1
      DO i = 1, nmone
         xx(i) = X(i) * X(i + 1)
         sum3 = xx(i) + sum3
      END DO
      Scc = (sum1 - X(N)) * (sum1 - X(1))
      Scc = (sno * sum3) - Scc
      sum3 = 0.0
      DO i = 1, N
         xx(i) = X(i) * X(i)
         sum3 = xx(i) + sum3
      END DO
      sum4 = (sum3 - (X(1) * X(1))) * sno
      sum3 = (sum3 - (X(N) * X(N))) * sno
      sum2 = sum1 - X(1)
      sum1 = sum1 - X(N)
      sum1 = sum1 * sum1
      sum2 = sum2 * sum2
      sum3 = (sum3 - sum1) * (sum4 - sum2)
      sum3 = sqrt(sum3)
      Scc = Scc / sum3
      Cvr = Std / Xbar
   ELSE
      !       mean or variance <= 0, do not continue
      Retcod = -22
   END IF

END SUBROUTINE lgpst1


SUBROUTINE lgpst2(N, Nzi, Numons, Nqs, Xbar, Std, Skew, Logarh, Ilh, Se, C, Ccpa, P, Q, Adp, Qnew, &
      & Ri, Rsout, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: N
   INTEGER, INTENT(IN) :: Nzi
   INTEGER, INTENT(IN) :: Numons
   INTEGER, INTENT(IN) :: Nqs
   REAL, INTENT(IN) :: Xbar
   REAL, INTENT(IN) :: Std
   REAL, INTENT(IN) :: Skew
   INTEGER, INTENT(IN) :: Logarh
   INTEGER, INTENT(IN) :: Ilh
   REAL, INTENT(OUT), DIMENSION(27) :: Se
   REAL, INTENT(OUT), DIMENSION(27) :: C
   REAL, INTENT(OUT), DIMENSION(27) :: Ccpa
   REAL, INTENT(OUT), DIMENSION(13) :: P
   REAL, INTENT(OUT), DIMENSION(13) :: Q
   REAL, INTENT(OUT), DIMENSION(13) :: Adp
   REAL, INTENT(OUT), DIMENSION(13) :: Qnew
   REAL, INTENT(OUT), DIMENSION(13) :: Ri
   REAL, INTENT(OUT), DIMENSION(22) :: Rsout
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   REAL, DIMENSION(27) :: fk, qcpa
   REAL, DIMENSION(27, 35), SAVE :: fneg, plus
   REAL, DIMENSION(35), SAVE :: gn, gp
   REAL, EXTERNAL :: hartak
   INTEGER :: i, ik, ntop, ntot
   INTEGER, SAVE :: initsv
   REAL :: pnx, px, t, tni, tzi
   EXTERNAL calcqp, cpa193, fillgn, fillgp, filln, fillp, fillpl, intern, inters
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Computes probabilities.  Does conditional probablility
   !     adjustment if there are zero events.  Computes flow
   !     statistics for selected recurrence intervals.

   !     + + + HISTORY + + +
   !     wrk 01/12/10  correct for problem at lower tail where a negaitve
   !                   value may be computed in some instances.
   !     wrk 01/12/12  add computation for 0.3333 recurrence interval.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     N      - number of years
   !     NZI    - number of years of zero events
   !     NUMONS - number of number of months for statistic
   !     NQS    - number of statistics
   !              12 - for monthly statistic
   !              11 - for high or low statistic
   !     XBAR   - mean
   !     STD    - standard deviation
   !     SKEW   - skewness
   !     LOGARH - flag for log transformation (base 10)
   !              1 - yes
   !              2 - no
   !     ILH    - flag for statistics option
   !              1 - n-day high flow
   !              2 - n-day low flow
   !              3 - month
   !     SE     - probabilities associated with C flows
   !              exceedance if ILH = 1
   !              non-exceedance otherwise
   !     C      - flow characteristics associated with SE
   !     CCPA   - if NZI > 0, then flow characterisitcs C with
   !              conditional probablility adjustment,
   !              otherwise undefined.
   !     P      - exceedance (ILH=1) or non-exceedance (ILH>1)
   !              probablility
   !     Q      - parameter value
   !     ADP    - if NZI > 0, adjusted exceedance (ILH=1) or
   !              non-exceedance probablility (ILH>1),
   !              otherwise undefined
   !     QNEW   - if NZI > 0, adjusted parameter value,
   !              otherwise undefined
   !     RI     - recurrence interval
   !     RSOUT  - recurrence intervals (1:11) and parameter
   !              values (12:22), not adjusted for zero events
   !     RETCOD - return code
   !              -31 - skew out of range (< -3.3 or > 3.3)
   !              -32 - error in interpolation routine

   !     + + + SAVES + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INTITIALIZATIONS + + +
   DATA initsv/0/

   !     + + + END SPECIFICATIONS + + +

   IF (initsv == 0) THEN
      !       initialize arrays
      CALL filln(fneg)
      CALL fillp(plus)
      CALL fillgn(gn)
      CALL fillgp(gp)
      initsv = 1
   END IF

   !     initialize variables
   Retcod = 0

   IF (abs(Skew) > 3.30) THEN
      !       skew out of range ( < -3.3 or > 3.3 )
      Retcod = -31
   ELSE
      !       skew in valid range, interpolate
      IF (Skew >= 0.0) THEN
         CALL inters(Skew, plus, gp, fk, ik)
      ELSE
         CALL intern(Skew, fneg, gn, fk, ik)
      END IF
      !         error in interpolation routine
      IF (ik/=0) Retcod = -32
   END IF

   IF (Retcod == 0) THEN
      DO i = 1, 27
         C(i) = Xbar + fk(i) * Std
         !         Dec 01 - correct for problem at lower tail for negative values
         IF (Logarh == 2 .AND. C(i) < 0.0) C(i) = 0.0
      END DO
      ntop = 0
      ntot = N + Nzi
      IF (Nzi > 0) THEN
         !         zero events, conditional probability adjustment
         CALL cpa193(C, ntot, Nzi, ntop, Ccpa)
         DO i = 1, 27
            !           Dec 01 - first, correct for problem at lower tail for neg values
            IF (Logarh == 2 .AND. Ccpa(i) < 0) Ccpa(i) = 0.0
            IF (abs(Ccpa(i) + 31.0) <= 0.001) THEN
               qcpa(i) = 0.0
               !             This logic is to change a very small number as
               !             defined in the HARTAK routine used by CPA193
            ELSE IF (Logarh == 1) THEN
               qcpa(i) = 10.0**Ccpa(i)
            ELSE
               qcpa(i) = Ccpa(i)
            END IF
         END DO
      END IF

      !       Compute flow statistics for selected recurrence intervals
      CALL fillpl(Se)
      CALL calcqp(Logarh, Ilh, C, qcpa, Nzi, Numons, Nqs, Se, Q, Qnew, P)
      DO i = 1, 11
         Ri(i) = 1.0 / P(i)
         Rsout(i) = real(int(100.0 * Ri(i) + 0.01)) / 100.0
         Rsout(i + 11) = Q(i)
      END DO
      IF (Nzi > 0) THEN
         !         zero flows
         t = N
         tzi = Nzi
         tni = t + tzi
         IF (Ilh > 1) THEN
            !           n-day low flow or month
            DO i = 1, 11
               Adp(i) = (t / tni) * P(i) + tzi / tni
            END DO
         ELSE
            !           n-day high flows
            DO i = 1, 11
               Adp(i) = t / tni * P(i)
            END DO
         END IF
      END IF
   END IF

   !     rev 12/2001 wk -- compute and insert 3-year n-day statistics into
   !     the Q, QNEW, P, ADP, and RI arrays which are returned to LGPFIT
   !     for printing.

   IF (Ilh/=3) THEN
      !       n-day, not monthly,
      !       open up space in arrays for storing 3-year n-day stats
      DO i = 1, 6
         Q(13 - i) = Q(12 - i)
         P(13 - i) = P(12 - i)
         Ri(13 - i) = Ri(12 - i)
         IF (Nzi > 0) THEN
            Qnew(13 - i) = Qnew(12 - i)
            Adp(13 - i) = Adp(12 - i)
         END IF
      END DO

      !       compute the 3-yr stats
      P(6) = 0.3333
      Ri(6) = 3.00
      pnx = P(6)
      IF (Ilh == 1) pnx = 1.0 - P(6)
      Q(6) = hartak(pnx, C)
      IF (Logarh == 1) Q(6) = 10.0**Q(6)

      IF (Nzi > 0) THEN
         !          adjust for zero values
         px = 1.0 - pnx
         Adp(6) = px * N / (N + Nzi)
         IF (Ilh == 2) Adp(6) = 1.0 - Adp(6)
         Qnew(6) = hartak(pnx - px * Nzi / N, C)
         IF (Qnew(6) > -30.9) THEN
            IF (Logarh == 1) Qnew(6) = 10.0**Qnew(6)
         ELSE
            Qnew(6) = 0.0
         END IF
      END IF
   END IF

END SUBROUTINE lgpst2


SUBROUTINE lgpplt(Messfl, Sclu, Statn, N, Nzi, Nmdays, Logarh, Ilh, Nsm, Nem, C, Ccpa, Se, X, &
      & Devtyp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PA193.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: N
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   CHARACTER(1), INTENT(IN), DIMENSION(80) :: Statn
   INTEGER, INTENT(IN) :: Nzi
   INTEGER, INTENT(IN) :: Nmdays
   INTEGER, INTENT(IN) :: Logarh
   INTEGER, INTENT(IN) :: Ilh
   INTEGER, INTENT(IN) :: Nsm
   INTEGER, INTENT(IN) :: Nem
   REAL, INTENT(IN), DIMENSION(27) :: C
   REAL, INTENT(IN), DIMENSION(27) :: Ccpa
   REAL, INTENT(IN), DIMENSION(27) :: Se
   REAL, INTENT(IN), DIMENSION(N) :: X
   INTEGER, INTENT(IN) :: Devtyp
   !
   ! Local variable declarations
   !
   INTEGER :: cmptyp, filnew, i, iclos, iwait, ixtyp, keep, len, resp2, retcod, sgrp, wndflg, &
         & wsid, xtyp
   CHARACTER(1), DIMENSION(80) :: cxlab
   REAL :: fi, t, tni, tzi
   INTEGER, SAVE :: filold, i1
   INTEGER, DIMENSION(7), SAVE :: ic
   CHARACTER(8), DIMENSION(1) :: lpthnm
   REAL, DIMENSION(MXYRS) :: sz
   CHARACTER(8), DIMENSION(2) :: wndnam
   EXTERNAL anprgt, fplot, getfun, gettxt, ggatxb, ggmtfl, gplbxb, pdnplt, pltone, proplt, pstupw, &
         & qresp, rank, ranklw, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Sort flows and manage plotting.

   !     + + + HISTORY + + +
   !     kmf Oct 24, 2000 - added code to free up Fortran unit number
   !                        of old output plot file when a new file
   !                        has been opened.  Previously, the unit
   !                        number had remained allocated, when the
   !                        user output many plots to individual files,
   !                        the maximum number of unit numbers that
   !                        the library manages was exceeded.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - cluster in message file
   !     STATN  - station number and name
   !     N      - number of years
   !     NZI    - number of years of zero events
   !     NMDAYS - number of days for flow statistic
   !     LOGARH - flag for log transformation (base 10)
   !              1 - yes
   !              2 - no
   !     ILH    - flag for statistics option
   !              1 - n-day high flow
   !              2 - n-day low flow
   !              3 - month
   !     NSM    - start month of season
   !     NEM    - end month of season
   !     C      - flow characteristics associated with SE
   !     CCPA   - if NZI > 0, then flow characterisitcs C with
   !              conditional probablility adjustment,
   !              otherwise undefined.
   !     SE     - probabilities associated with C flows
   !              exceedance if ILH = 1
   !              non-exceedance otherwise
   !     X      - annual flows,
   !              sorted in ascending order if ILH > 1
   !              sorted in descending order otherwise
   !              log base 10 tranformation if LOGARH = 1
   !     DEVTYP - plotting device type
   !              1 - display monitor
   !              2 - laser printer
   !              3 - pen plotter
   !              4 - CGM or GKS meta file

   !     + + + PARAMETERS + + +

   !     + + + SAVES + + +

   !     + + + LOCAL VARIABLES + + +
   !kmf $          , DEVCOD

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA i1, ic, filold/1, 7*1, 0/

   !     + + + END SPECIFICATIONS + + +

   t = N
   tzi = Nzi
   tni = t + tzi
   !     get computer type
   i = 1
   CALL anprgt(i, cmptyp)
   !     initialize plotting specs
   !kmf  Dec 07, 2000 - gpinit is already called ~99
   !kmf  CALL GPINIT

   !kmf  set default device to screen, Dec 06 2000
   !kmf  this causes the size and position of the plot to
   !kmf  change when multiple plots are written to a PS file.
   !kmf  I = 39 + DEVTYP
   !kmf  CALL ANPRGT (I, DEVCOD)
   !kmf  CALL GPDEVC (DEVTYP, DEVCOD)
   !kmf  end set default device, kmf, Dec 06 2000
   DO i = 1, N
      fi = float(i)
      IF (Ilh == 1 .OR. Nzi == 0) THEN
         !         for highs w and w/o zeros, plot lows w/o zeros
         sz(i) = fi / (tni + 1.0)
      ELSE
         sz(i) = (fi + tzi) / (tni + 1.0)
      END IF
   END DO

   IF (Ilh > 1) THEN
      !       low flow or month
      CALL ranklw(N, X)
   ELSE
      !       high flow
      CALL rank(N, X)
   END IF
   IF (Nzi > 0) THEN
      CALL fplot(Messfl, Sclu, X, sz, Ccpa, Se, N, Nzi, Ilh, Nmdays, Statn, Devtyp, Logarh, Nsm, &
            & Nem)
   ELSE
      CALL fplot(Messfl, Sclu, X, sz, C, Se, N, Nzi, Ilh, Nmdays, Statn, Devtyp, Logarh, Nsm, Nem)
   END IF
   wsid = 1
   resp2 = 1
   Loop_1_1: DO
      !       option: 1-plot, 2-modify, 3-return
      lpthnm(1) = "S"
      CALL zwnsop(i1, lpthnm)
      sgrp = 20
      CALL qresp(Messfl, Sclu, sgrp, resp2)
      IF (resp2 == 2) THEN
         !         modify options
         wndnam(1) = "Modify"
         wndnam(2) = "SFAM"
         CALL ggatxb(ixtyp)
         CALL proplt(Messfl, ic, wndnam, wndflg)
         CALL ggatxb(xtyp)
         IF (ixtyp/=xtyp) THEN
            !           user changed x axis type so change label
            len = 80
            sgrp = 40 + xtyp
            CALL gettxt(Messfl, Sclu, sgrp, len, cxlab)
            CALL gplbxb(cxlab)
         END IF
         IF (wndflg == 1) THEN
            !           user changed device
            IF (cmptyp/=1) THEN
               !             not pc, close workstation
               iwait = 0
               iclos = 1
               CALL pdnplt(wsid, iclos, iwait)
               CALL ggmtfl(filnew)
               IF (filold/=filnew) THEN
                  !               changed output file
                  IF (filold/=0) THEN
                     !                 free the unit number for the old file
                     keep = 2
                     CALL getfun(keep, filold)
                  END IF
                  filold = filnew
               END IF
            END IF
         END IF
         resp2 = 1
      ELSE IF (resp2 == 1) THEN
         !         generate plot
         iwait = 0
         CALL pstupw(wsid, retcod)
         CALL pltone
         IF (cmptyp == 1) THEN
            iclos = 1
         ELSE
            iclos = 0
         END IF
         CALL pdnplt(wsid, iclos, iwait)
         resp2 = 2
      END IF
      IF (resp2 == 3) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE lgpplt

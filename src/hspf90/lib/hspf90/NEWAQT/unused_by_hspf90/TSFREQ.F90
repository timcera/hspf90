!

SUBROUTINE sgfreq(Messfl, Wdmfl, Dsncnt, Dsnbuf, Igr, Cscenm, Crchnm, Cconst)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dsncnt
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmfl
   INTEGER, INTENT(IN), DIMENSION(Dsncnt) :: Dsnbuf
   INTEGER, INTENT(IN) :: Igr
   CHARACTER(8), INTENT(IN), DIMENSION(Dsncnt) :: Cscenm
   CHARACTER(8), INTENT(IN), DIMENSION(Dsncnt) :: Crchnm
   CHARACTER(8), INTENT(IN), DIMENSION(Dsncnt) :: Cconst
   !
   ! Local variable declarations
   !
   REAL, DIMENSION(13) :: adp, p, q, qnew, ri
   REAL, DIMENSION(27) :: c, ccpa, fk, qcpa, se
   CHARACTER(1), DIMENSION(133) :: cbuf
   CHARACTER(8) :: ccon, cloc, csen, ctmp
   INTEGER :: chgdat, cmptyp, cnum, delfg, devcod, devtyp, drec, dtran, fprt, grpsiz, hilofg, i, &
         & i0, i2, i4, i8, iclos, icnt, idsn, ik, ilh, inum, iplot, iret, iwait, iwdm, iwrt, j, &
         & jlen, ldsn, logarh, lwdmfl, mxln, n, nbyr, nday, nem, neyr, nmdays, nmo, nmone, &
         & nparm, nqs, nsm, ntop, ntot, numons, nzi, odsn, oplen, prevfg, resp, resp2, retc, &
         & retcod, sclu, scnout, sgrp, tcnt, tlen, ts, tu, ugflg, wclu, wndflg, wout, wsid
   INTEGER, DIMENSION(4) :: clen
   CHARACTER(80) :: cstana
   CHARACTER(1), DIMENSION(4) :: ctmp1
   CHARACTER(1), DIMENSION(28) :: ctxt
   INTEGER, DIMENSION(2) :: cval, ival
   REAL :: cvr, dev, fi, fn, scc, seskew, skew, sno, std, sum1, sum2, sum3, sum4, svar, t, tni, &
         & tzi, var, xbar
   INTEGER, DIMENSION(6) :: edate, sdate
   CHARACTER(64) :: flname
   REAL, DIMENSION(27, 35) :: fneg, plus
   REAL, DIMENSION(35) :: gn, gp
   INTEGER, SAVE :: i1
   INTEGER, DIMENSION(7), SAVE :: ic
   CHARACTER(4), DIMENSION(3, 12), SAVE :: imon, smon
   CHARACTER(8), DIMENSION(1) :: lpthnm
   INTEGER, DIMENSION(1) :: msel, opval
   INTEGER, DIMENSION(10), SAVE :: ndur
   CHARACTER(1), DIMENSION(16) :: staid
   CHARACTER(1), DIMENSION(80) :: stanam
   REAL, DIMENSION(120) :: sz, x, xx, y
   CHARACTER(4) :: wdid
   CHARACTER(8), DIMENSION(2) :: wndnam
   EXTERNAL anprgt, calcqp, carvar, cpa193, cvarar, fillgn, fillgp, filln, fillp, fillpl, getfun, &
         & gpdevc, gpinit, intchr, intern, inters, lpinpt, lpwdo1, lpwdo2, lpwdo3, pdnplt, &
         & pltone, pmxtxi, praopt, prntxi, prntxt, proplt, pstupw, q1edit, q1init, qfclos, &
         & qgetco, qgetct, qgeti, qgetop, qresp, qsetco, qsetct, qseti, qsetop, rank, ranklw, &
         & sfplot, tsdsav, tsdspc, tshilo, wch2ud, wddsck, wid2ua, wid2ud, zstcma, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     **** cousin to code in SWSTAT ****
   !     Fit a log Pearson Type III distribution to one or more
   !     sets of input data.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for main message file
   !     WDMFL  - Fortran unit number for users WDM file
   !     DSNCNT - Count of datasets available
   !     DSNBUF - Dataset numbers of available datasets
   !     IGR    - graphics available flag
   !              1 - graphics available, 2 - graphics not available
   !     CSCENM - Name of scenario associated with DSN
   !     CRCHNM - Name of reach associated with DSN
   !     CCONST - Name of constituent associated with DSN

   !     + + + LOCAL VARIABLES + + +
   !     REAL         QQX, QX

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA imon/"Janu", "ary ", "31  ", "Febr", "uary", " 28 ", "Marc", "h 31", "    ", "Apri", &
         &"l 30", "    ", "May ", "31  ", "    ", "June", " 30 ", "    ", "July", " 31 ", "    ", &
         &"Augu", "st 3", "1   ", "Sept", "embe", "r 30", "Octo", "ber ", "31  ", "Nove", "mber", &
         &" 30 ", "Dece", "mber", " 31 "/
   DATA smon/"Janu", "ary ", "1   ", "Febr", "uary", " 1  ", "Marc", "h 1 ", "    ", "Apri", &
         &"l 1 ", "    ", "May ", "1   ", "    ", "June", " 1  ", "    ", "July", " 1  ", "    ", &
         &"Augu", "st 3", "1   ", "Sept", "embe", "r 1 ", "Octo", "ber ", "1   ", "Nove", "mber", &
         &" 1  ", "Dece", "mber", " 1  "/
   DATA i1/1/, ic/7*1/

   !     + + + DATA INITIALIZATIONS + + +
   DATA ndur/1, 2, 3, 7, 10, 30, 60, 90, 183, 365/

   !     + + + END SPECIFICATIONS + + +

   !     NMDAYS - number of days for flow statistic
   !     ILH    - flag for statistic (0-low, 1-high, 0-month or other)
   !     NEM    - end month of season
   !     NMO    - number of months in season or period
   !     NZI    - number of years of zero events
   !     NPARM  - number of non-zero years
   !     LOGARH - log transformation flag, 1-yes, 2-no

   i0 = 0
   i2 = 2
   i4 = 4
   i8 = 8

   CALL filln(fneg)
   CALL fillp(plus)
   CALL fillgn(gn)
   CALL fillgp(gp)
   sclu = 72
   wclu = 153

   !     init output parameters
   CALL getfun(i1, fprt)
   flname = "FRQNCY.OUT"
   OPEN(UNIT = fprt, FILE=flname, STATUS="UNKNOWN")
   wout = 2
   IF (Igr == 1) THEN
      !       init to output graphics
      iplot = 1
      !       get graphics device code
      i = 40
      CALL anprgt(i, devcod)
   ELSE
      !       graphics not available
      iplot = 0
   END IF
   devtyp = 1
   chgdat = 1
   logarh = 1
   scnout = 1
   hilofg = 1
   dtran = 2
   nday = 1

   !       do main menu
   !       set window prefixes
   100 lpthnm(1) = "A"
   CALL zwnsop(i1, lpthnm)
   sgrp = 1
   CALL qresp(Messfl, sclu, sgrp, resp)

   SELECT CASE (resp)
   CASE (1)
   CASE (2)

      !         modify output options
      CALL praopt(Messfl, wclu, Wdmfl, Dsncnt, Dsnbuf, Igr, flname, fprt, iplot, wout, scnout, &
            & chgdat, nbyr, neyr, logarh)
      GOTO 300
   CASE (3)

      !         perform analysis
      icnt = 0
      GOTO 200
   CASE (4)
      GOTO 300
   END SELECT

   !         specify hi or low flows, ndays, trans function
   !         make previous available
   i = 4
   j = 1
   CALL zstcma(i, j)
   sgrp = 10
   CALL q1init(Messfl, sclu, sgrp)
   oplen = 1
   oplen = 1
   msel(1) = 1
   opval(1) = hilofg
   !         set option field for high or low flow
   CALL qsetop(oplen, oplen, msel, msel, opval)
   cnum = 2
   cval(1) = dtran + 1
   cval(2) = nday
   !         set character field for trans function and ndays
   CALL qsetco(cnum, cval)
   CALL q1edit(iret)
   IF (iret == 1) THEN
      !           user wants to continue
      !           read whether user is specifying high or low flows
      CALL qgetop(oplen, opval)
      hilofg = opval(1)
      CALL qgetco(cnum, cval)
      dtran = cval(1) - 1
      nday = cval(2)
   END IF
   !         make previous unavailable
   i = 4
   j = 0
   CALL zstcma(i, j)
   GOTO 300
   !           begin loop for each station
   200 icnt = icnt + 1
   !           make previous available
   i = 4
   j = 1
   CALL zstcma(i, j)
   Loop_1_2: DO
      !             adjust wdm and dsn as needed
      CALL wid2ud(Wdmfl, Dsnbuf(icnt), lwdmfl, ldsn)
      !             get new dsn for output
      sgrp = 20
      CALL q1init(Messfl, sclu, sgrp)
      !             default to next available data set
      odsn = Dsnbuf(icnt)
      CALL tsdsav(odsn)
      CALL wid2ua(i0, odsn, iwdm, idsn, wdid)
      !             find out default scen, loc, const for this data set
      CALL tsdspc(Dsnbuf(icnt), csen, cloc, ctmp, tu, ts, sdate, edate, grpsiz)
      !             set constituent name for n day annual peaks
      CALL intchr(ndur(nday), i4, i0, jlen, ctmp1)
      IF (hilofg == 1) THEN
         !               do for high periods
         ctmp1(1) = "H"
      ELSE IF (hilofg == 2) THEN
         !               do for low periods
         ctmp1(1) = "L"
      END IF
      IF (ndur(nday) < 10) ctmp1(3) = "0"
      IF (ndur(nday) < 100) ctmp1(2) = "0"
      CALL carvar(i4, ctmp1, i4, ccon)
      ccon(5:8) = ctmp(1:4)
      !             fill in values on screen
      inum = 1
      ival(1) = idsn
      CALL qseti(inum, ival)
      cnum = 4
      clen(1) = 4
      clen(2) = 8
      clen(3) = 8
      clen(4) = 8
      tlen = 28
      CALL cvarar(i4, wdid, i4, ctxt(1))
      CALL cvarar(i8, csen, i8, ctxt(5))
      CALL cvarar(i8, cloc, i8, ctxt(13))
      CALL cvarar(i8, ccon, i8, ctxt(21))
      CALL qsetct(cnum, clen, tlen, ctxt)
      !             let user edit screen
      CALL q1edit(iret)
      IF (iret == 1) THEN
         !               user wants to continue
         CALL qgeti(inum, ival)
         idsn = ival(1)
         CALL qgetct(cnum, clen, tlen, ctxt)
         CALL carvar(i4, ctxt(1), i4, wdid)
         CALL carvar(i8, ctxt(5), i8, csen)
         CALL carvar(i8, ctxt(13), i8, cloc)
         CALL carvar(i8, ctxt(21), i8, ccon)
         CALL wch2ud(wdid, iwdm)
         !               check existance of this data set
         CALL wddsck(iwdm, idsn, drec, retc)
         IF (retc < 0) THEN
            !                 data set does not exist, okay to create
            prevfg = 0
            retcod = 0
         ELSE
            !                 tell user cant create
            prevfg = 1
            retcod = 4
            sgrp = 21
            CALL prntxt(Messfl, sclu, sgrp)
         END IF
      ELSE
         !               user wants previous
         prevfg = 1
         retcod = 3
      END IF
      IF (retcod/=4) THEN
         !           make previous unavailable
         i = 4
         j = 0
         CALL zstcma(i, j)

         IF (prevfg == 0) THEN
            CALL tshilo(Messfl, lwdmfl, ldsn, iwdm, idsn, hilofg, dtran, nday, csen, cloc, ccon, &
                  & retcod)
            WRITE(99, *) "out of TSHILO with", retcod
         END IF

         IF (retcod == 0) CALL lpinpt(Messfl, wclu, iwdm, idsn, chgdat, nbyr, neyr, stanam, staid, &
               & nmo, nsm, nem, nparm, nmdays, numons, nzi, ilh, y, retcod)
         IF (retcod == 0) THEN
            !             build stanam from scen, loc, constit
            cstana = Cscenm(icnt) // " " // Cconst(icnt) // " at " // Crchnm(icnt)
            i = 80
            CALL cvarar(i, cstana, i, stanam)

            CALL fillpl(se)
            n = nparm
            IF (logarh == 1) THEN
               WRITE(fprt, 99001)

               !     + + + OUTPUT FORMATS + + +
               99001 FORMAT("1"///"  Log-Pearson Type III Statistics (formerly USGS Program", &
                     &" A193, Jan. 1986)"/ &
                     &"     Note -- Use of Log-Pearson Type III or Pearson-Type III"/ &
                     &"             distributions are for preliminary computations."/ &
                     &"             User is responsible for assessment and "/ &
                     &"             interpretation.")
            ELSE
               WRITE(fprt, 99039)
               99039 FORMAT("1"///"  Pearson Type III Statistics (formerly USGS Program", &
                     &" A193, Jan. 1986"/ &
                     &"    (Note -- Use of Pearson Type III distribution is for"/ &
                     &"             preliminary computations.  User is responsible"/ &
                     &"             for assessment and interpretation.")
            END IF
            WRITE(fprt, 99002) Cscenm(icnt), Cconst(icnt), Crchnm(icnt)
            99002 FORMAT(//2X, a8, 1X, a8, " at ", a8)
            IF (numons > 0) THEN
               WRITE(fprt, 99040) nmo, (smon(i, nsm), i = 1, 3), nbyr, neyr
               99040 FORMAT(//"  Analysis for -- ", i3, " month period"/ &
                     "                    starting " &
                     & , 3A4/"                    ", i4, "-", i4)
            ELSE
               WRITE(fprt, 99003) nmo, (smon(i, nsm), i = 1, 3), (imon(i, nem), i = 1, 3), nbyr, &
                     neyr
               99003 FORMAT(//"  Analysis for -- ", i3, " month period"/ &
                     "                    starting " &
                     & , 3A4/"                    ending   ", 3A4/"                    ", i4, &
                     "-", &
                     & i4)
            END IF
            IF (numons > 0) THEN
               !               monthly statistics
               WRITE(fprt, 99024) numons
               99024 FORMAT(//"  Parameter is", i3, "-month value.")
            ELSE IF (ilh == 1) THEN
               !               n-day high flow
               WRITE(fprt, 99005) nmdays
               99005 FORMAT(//"  Parameter is", i3, "-day high value.")
            ELSE
               !               n-day low flow
               WRITE(fprt, 99006) nmdays
               99006 FORMAT(//"  Parameter is", i3, "-day low value.")
            END IF
            WRITE(fprt, 99004) nzi
            99004 FORMAT(/" ", i5, " zero values in data")
            WRITE(fprt, 99014) n
            99014 FORMAT(/" ", i5, " non-zero values in data")
            WRITE(fprt, 99007)(y(i), i = 1, n)
            99007 FORMAT(5X, 5F12.3)
            WRITE(fprt, 99008)
            99008 FORMAT(//"  The following 7 statistics are based on non-zero", " values.")

            IF (n < 3) THEN
               !               Could not get enough data for dataset &. Skipping analysis.
               sgrp = 12
               CALL pmxtxi(Messfl, wclu, sgrp, i1, i1, i1, i1, Dsnbuf(icnt))
            ELSE
               !               enough data, continue analysis
               IF (scnout == 2) THEN
                  !                 show data set being analyzed
                  sgrp = 13
                  CALL pmxtxi(Messfl, wclu, sgrp, i1, i1, i1, i1, Dsnbuf(icnt))
               ELSE
                  !                 processing data set (print and go)
                  sgrp = 34
                  CALL pmxtxi(Messfl, wclu, sgrp, i1, i1, i1, i1, Dsnbuf(icnt))
               END IF
               ugflg = 0
               sum1 = 0.0
               IF (logarh == 2) THEN
                  !                 compute with no transformations
                  DO i = 1, n
                     x(i) = y(i)
                     sum1 = sum1 + x(i)
                  END DO
               ELSE
                  !                 convert data to logs base 10 and accumulate
                  !                 the sum of the logs for computation of mean
                  DO i = 1, n
                     x(i) = alog10(y(i))
                     sum1 = sum1 + x(i)
                  END DO
               END IF
               !               accumulate sum of squares and cube of deviations from mean
               fn = float(n)
               xbar = sum1 / fn
               IF (logarh == 2) THEN
                  !                 mean
                  WRITE(fprt, 99025) xbar
                  99025 FORMAT(/"  Mean                             ", f14.3)
               ELSE
                  !                 mean of logs
                  WRITE(fprt, 99032) xbar
                  99032 FORMAT(/"  Mean (logs)                             ", f10.3)
               END IF
               sum2 = 0.0
               sum3 = 0.0
               DO i = 1, n
                  dev = x(i) - xbar
                  IF (abs(dev) < 1.0E12) THEN
                     sum2 = sum2 + dev * dev
                     sum3 = sum3 + dev * dev * dev
                  ELSE
                     !                   datum too large
                     WRITE(fprt, 99015) x(i)
                     99015 FORMAT("  *** Datum to large or small to process:", e12.5)
                     ugflg = 1
                  END IF
               END DO
               !               compute the variance
               var = sum2 / (fn - 1.0)
               IF (logarh == 2) THEN
                  WRITE(fprt, 99026) var
                  99026 FORMAT("  Variance                         ", f14.3)
               ELSE
                  WRITE(fprt, 99033) var
                  99033 FORMAT("  Variance (logs)                         ", f10.3)
               END IF

               IF (var > 0.1E-7 .AND. ugflg == 0) THEN
                  !                 compute the standard deviation
                  std = sqrt(var)
                  IF (logarh == 2) THEN
                     WRITE(fprt, 99027) std
                     99027 FORMAT("  Standard Deviation               ", f14.3)
                  ELSE
                     WRITE(fprt, 99034) std
                     99034 FORMAT("  Standard Deviation (logs)               ", f10.3)
                  END IF
                  !                 compute the skewness
                  skew = (fn * sum3) / ((fn - 1.0) * (fn - 2.0) * std * std * std)
                  IF (logarh == 2) THEN
                     WRITE(fprt, 99028) skew
                     99028 FORMAT("  Skewness                         ", f14.3)
                  ELSE
                     WRITE(fprt, 99035) skew
                     99035 FORMAT("  Skewness (logs)                         ", f10.3)
                  END IF
                  !                 compute the standard error of the skewness
                  svar = (6.0 * fn * (fn - 1.0)) / ((fn - 2.0) * (fn + 1.0) * (fn + 3.0))
                  seskew = sqrt(svar)
                  IF (logarh == 2) THEN
                     WRITE(fprt, 99029) seskew
                     99029 FORMAT("  Standard Error of Skewness       ", f14.3)
                  ELSE
                     WRITE(fprt, 99036) seskew
                     99036 FORMAT("  Standard Error of Skewness (logs)       ", f10.3)
                  END IF
                  !                 compute serial correlation and coefficient of variation
                  sum3 = 0.0
                  sno = n - 1
                  nmone = n - 1
                  DO i = 1, nmone
                     xx(i) = x(i) * x(i + 1)
                     sum3 = xx(i) + sum3
                  END DO
                  scc = (sum1 - x(n)) * (sum1 - x(1))
                  scc = (sno * sum3) - scc
                  sum3 = 0.0
                  DO i = 1, n
                     xx(i) = x(i) * x(i)
                     sum3 = xx(i) + sum3
                  END DO
                  sum4 = (sum3 - (x(1) * x(1))) * sno
                  sum3 = (sum3 - (x(n) * x(n))) * sno
                  sum2 = sum1 - x(1)
                  sum1 = sum1 - x(n)
                  sum1 = sum1 * sum1
                  sum2 = sum2 * sum2
                  sum3 = (sum3 - sum1) * (sum4 - sum2)
                  sum3 = sqrt(sum3)
                  scc = scc / sum3
                  cvr = std / xbar
                  IF (logarh == 2) THEN
                     WRITE(fprt, 99030) scc
                     99030 FORMAT("  Serial Correlation Coefficient   ", f14.3)
                     WRITE(fprt, 99031) cvr
                     99031 FORMAT("  Coefficient of Variation         ", f14.3)
                  ELSE
                     WRITE(fprt, 99037) scc
                     99037 FORMAT("  Serial Correlation Coefficient (logs)   ", f10.3)
                     WRITE(fprt, 99038) cvr
                     99038 FORMAT("  Coefficient of Variation (logs)         ", f10.3)
                  END IF
               ELSE
                  WRITE(fprt, 99009)
                  99009 FORMAT(/"  Mean or varance is negative or zero.")
                  WRITE(fprt, 99010)
                  ugflg = 1
               END IF

               IF (ugflg == 0) THEN

                  IF (ilh == 0) THEN
                     CALL ranklw(n, x)
                  ELSE
                     CALL rank(n, x)
                  END IF
                  IF (abs(skew) > 3.30) THEN
                     WRITE(fprt, 99011)
                     99011 FORMAT(/"  Absolute value of skew is greater than 3.3")
                     WRITE(fprt, 99010)
                     ugflg = 1
                  ELSE IF (skew >= 0.0) THEN
                     CALL inters(skew, plus, gp, fk, ik)
                     IF (ik/=0) THEN
                        WRITE(fprt, 99012)
                        WRITE(fprt, 99010)
                        ugflg = 1
                     END IF
                  ELSE
                     CALL intern(skew, fneg, gn, fk, ik)
                     IF (ik/=0) THEN
                        WRITE(fprt, 99012)
                        WRITE(fprt, 99010)
                        ugflg = 1
                     END IF
                  END IF

                  !                   Put attributes on WDM file
                  IF (wout == 2) CALL lpwdo1(lwdmfl, Messfl, wclu, ldsn, logarh, xbar, std, skew, &
                        & nzi, nparm, cbuf, tcnt, retcod)
                  IF (ugflg == 0) THEN
                     !                     Put attributes on WDM file
                     IF (wout == 2) CALL lpwdo1(lwdmfl, Messfl, wclu, ldsn, logarh, xbar, std, &
                           & skew, nzi, nparm, cbuf, tcnt, retcod)
                     DO i = 1, 27
                        c(i) = xbar + fk(i) * std
                     END DO
                     ntop = 0
                     ntot = n + nzi
                     IF (nzi > 0) THEN
                        !                     conditional probability adjustment
                        CALL cpa193(c, ntot, nzi, ntop, ccpa)
                        DO i = 1, 27
                           IF ((abs(ccpa(i)) + 31.0) <= 0.001) THEN
                              qcpa(i) = 0.0
                           ELSE IF (logarh == 1) THEN
                              qcpa(i) = 10.0**ccpa(i)
                           ELSE
                              qcpa(i) = ccpa(i)
                           END IF
                        END DO
                     END IF
                     t = n
                     tzi = nzi
                     tni = t + tzi
                     IF (nzi <= 0) THEN
                        IF (numons > 0) THEN
                           WRITE(fprt, 99041)
                           99041 FORMAT(//"       Non-exceedance      Parameter"/ &
                                 &"        Probability          Value  "/ &
                                 &"        -----------        ---------")
                        ELSE IF (ilh == 1) THEN
                           WRITE(fprt, 99016)
                           99016 FORMAT(// &
                                 "        Exceedence        Recurrence        Parameter"/ &
                                 &"        Probability        Interval           Value  "/ &
                                 &"        -----------       ----------        ---------")
                        ELSE
                           WRITE(fprt, 99017)
                           99017 FORMAT(// &
                                 "       Non-exceedance     Recurrence        Parameter"/ &
                                 &"        Probability        Interval           Value  "/ &
                                 &"        -----------       ----------        ---------")
                        END IF
                     ELSE IF (numons > 0) THEN
                        WRITE(fprt, 99042)
                        99042 FORMAT(//"       Non-                Ajusted Non-   Ajusted "/ &
                              &"    Exceedence   Parameter   Exceedence  Parameter"/ &
                              &"   Probability     Value    Probability    Value  "/ &
                              &"   -----------   ---------  -----------  ---------")
                     ELSE IF (ilh == 1) THEN
                        WRITE(fprt, 99019)
                        99019 FORMAT(//"                                           Ajusted   " // &
                              " Ajusted " &
                              & /"    Exceedence  Recurrence   Parameter   Exceedence " // &
                              " Parameter"/ &
                              &"   Probability   Interval      Value    Probability    Value  "/ &
                              &"   -----------  -----------  ---------  -----------  ---------")
                     ELSE
                        WRITE(fprt, 99020)
                        99020 FORMAT(//"       Non-                            Ajusted Non-  " // &
                              " Ajusted " &
                              & /"    Exceedence   Recurrence  Parameter   Exceedence " // &
                              " Parameter"/ &
                              &"   Probability    Interval     Value    Probability    Value  "/ &
                              &"   -----------  -----------  ---------  -----------  ---------")
                     END IF

                     !                   Compute flow statistics for selected
                     !                   recurrence intervals
                     IF (numons > 0) THEN
                        nqs = 12
                     ELSE
                        !                     n-day stats
                        nqs = 11
                     END IF
                     CALL calcqp(logarh, ilh, c, qcpa, nzi, numons, nqs, se, q, qnew, p)

                     DO i = 1, 11
                        ri(i) = 1.0 / p(i)
                     END DO
                     IF (nzi > 0) THEN
                        IF (ilh == 0) THEN
                           !                       n-day low flow
                           DO i = 1, 11
                              adp(i) = (t / tni) * p(i) + tzi / tni
                           END DO
                        ELSE
                           DO i = 1, 11
                              adp(i) = t / tni * p(i)
                           END DO
                        END IF
                        IF (numons > 0) THEN
                           WRITE(fprt, 99044)(p(i), q(i), adp(i), qnew(i), i = 1, nqs)
                           99044 FORMAT(2X, f12.4, 1X, f11.3, 1X, f12.4, f11.3)
                        ELSE
                           WRITE(fprt, 99021)(p(i), ri(i), q(i), adp(i), qnew(i), i = 1, 11)
                           99021 FORMAT(2X, f12.4, 1X, f12.2, f11.3, 1X, f12.4, f11.3)
                        END IF
                        WRITE(fprt, 99013)
                        99013 FORMAT(/" Note -- Adjusted parameter values include zero values"/ &
                              &"         and correspond with non-exceedance probabilities"/ &
                              &"         in column 1 and recurrence interval in column 2."/ &
                              &"         Parameter values in column 3 are based on", &
                              &" non-zero values.")
                     ELSE IF (numons > 0) THEN
                        WRITE(fprt, 99043)(p(i), q(i), i = 1, nqs)
                        99043 FORMAT(7X, f12.4, 5X, f12.3)
                     ELSE
                        WRITE(fprt, 99018)(p(i), ri(i), q(i), i = 1, 11)
                        99018 FORMAT(7X, f12.4, 5X, f12.2, 5X, f12.3)
                     END IF
                     IF (wout == 2) THEN
                        !                     construct attribute name, find number, put attributute
                        IF (nmdays > 0) THEN
                           !                       for n-day statistics
                           CALL lpwdo2(lwdmfl, Messfl, wclu, ldsn, ilh, nmdays, nzi, ri, qnew, q, &
                                 & scnout, tcnt, cbuf)
                        ELSE
                           !                       for n-month statistics
                           CALL lpwdo3(lwdmfl, Messfl, wclu, ldsn, nzi, nqs, ri, qnew, q, scnout, &
                                 & tcnt, cbuf)
                        END IF
                        IF (tcnt > 0) THEN
                           !                       print out which attributes added
                           WRITE(fprt, 99022) tcnt, ldsn
                           99022 FORMAT(/1X, i5, &
                                 " statistics added as attributes to users WDM file", &
                                 &" on data set", i5)
                           WRITE(fprt, 99023) cbuf
                           99023 FORMAT(10X, 42A1/10X, 42A1/10X, 49A1)
                        END IF
                     END IF

                     IF (iplot == 1) THEN
                        !                     generate output plot
                        !                     initialize plotting specs
                        CALL gpinit
                        DO i = 1, n
                           fi = float(i)
                           IF (ilh == 1 .OR. nzi == 0) THEN
                              !                         for highs w and w/o zeros, plot lows w/o
                              ! zeros
                              sz(i) = fi / (tni + 1.0)
                           ELSE
                              sz(i) = (fi + tzi) / (tni + 1.0)
                           END IF
                        END DO

                        IF (nzi > 0) THEN
                           CALL sfplot(Messfl, wclu, x, sz, ccpa, se, n, nzi, ilh, nmdays, stanam, &
                                 & devtyp, logarh, nsm, nem)
                        ELSE
                           CALL sfplot(Messfl, wclu, x, sz, c, se, n, nzi, ilh, nmdays, stanam, &
                                 & devtyp, logarh, nsm, nem)
                        END IF
                        Loop_2_1: DO
                           !                       do main plot menu
                           lpthnm(1) = "A"
                           CALL zwnsop(i1, lpthnm)
                           sgrp = 20
                           CALL qresp(Messfl, wclu, sgrp, resp2)
                           IF (resp2 == 2) THEN
                              !                         modify options
                              wndnam(1) = "Modify"
                              wndnam(2) = "AFAM"
                              CALL proplt(Messfl, ic, wndnam, wndflg)
                           ELSE IF (resp2 == 1) THEN
                              !                         generate plot
                              wsid = devtyp
                              iwait = 0
                              iclos = 0
                              CALL pstupw(wsid, retcod)
                              CALL pltone
                              CALL pdnplt(wsid, iclos, iwait)
                              !                         reset devtyp to scr. in case changed in
                              ! PROPLT
                              devtyp = 1
                              !                         put device type and code in common block
                              CALL gpdevc(devtyp, devcod)
                           END IF
                           IF (resp2 == 3) EXIT Loop_2_1
                        END DO Loop_2_1
                     END IF
                  END IF
               END IF
            END IF
         ELSE IF (retcod == 2) THEN
            !             skipping dsn &, not annual time series
            sgrp = 17
            CALL prntxi(Messfl, wclu, sgrp, Dsnbuf(icnt))
         ELSE IF (retcod == 1) THEN
            !             Could not get enough data for dataset &. Skipping
            !             analysis.
            sgrp = 16
            CALL prntxi(Messfl, wclu, sgrp, Dsnbuf(icnt))
         ELSE IF (retcod < 0) THEN
            !             user wants to stop all analysis
            !             Could not get data for dsn @. error code @.
            sgrp = 33
            ival(1) = Dsnbuf(icnt)
            ival(2) = retcod
            iwrt = 0
            mxln = 10
            CALL pmxtxi(Messfl, wclu, sgrp, mxln, i1, iwrt, i2, ival)
         END IF
         IF (icnt < Dsncnt .AND. prevfg == 0) GOTO 200
         !         what type computer
         i = 1
         CALL anprgt(i, cmptyp)
         iwait = 0
         IF (cmptyp/=1) THEN
            !           dont close workstation
            iclos = 0
         ELSE
            !           close workstation on pc
            iclos = 1
         END IF
         CALL pdnplt(wsid, iclos, iwait)

         !         return to stats menu
         EXIT Loop_1_2
      END IF
   END DO Loop_1_2

   300 IF (resp/=4) GOTO 100

   delfg = 0
   CALL qfclos(fprt, delfg)
   99010 FORMAT("  No further processing for this data set.")
   99012 FORMAT("  Error occurred in interpolation routine.")

END SUBROUTINE sgfreq


SUBROUTINE tshilo(Messfl, Wdmfl, Idsn, Owdm, Odsn, Hilofg, Dtran, Nday, Csen, Cloc, Ccon, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MXDUR = 10, MXYRS = 100
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Wdmfl
   INTEGER :: Idsn
   INTEGER :: Owdm
   INTEGER :: Odsn
   INTEGER, INTENT(IN) :: Hilofg
   INTEGER :: Dtran
   INTEGER, INTENT(IN) :: Nday
   CHARACTER(8) :: Csen
   CHARACTER(8) :: Cloc
   CHARACTER(8) :: Ccon
   INTEGER, INTENT(INOUT) :: Retcod
   !
   ! Local variable declarations
   !
   REAL, DIMENSION(MXDUR) :: ave, rdur
   CHARACTER(1) :: blnk
   CHARACTER(1), DIMENSION(80, MXDUR) :: buff
   CHARACTER(1), DIMENSION(8) :: ctmp
   CHARACTER(1), DIMENSION(4) :: ctst
   INTEGER, EXTERNAL :: daymon
   INTEGER :: drec, dsnid, dtovwr, emo, errcod, gpflg, i, i0, ik, iline, just, k, l, ntype, nval, &
         & nyr, olen, qflg, saind, salen, sclu, sgrp, smo, ts, tstep, tud, tunits, tuy, tyr
   INTEGER, DIMENSION(1) :: itmp, itmpx, ival
   INTEGER, SAVE :: l1, l256, l257, l4
   INTEGER, DIMENSION(MXDUR), SAVE :: ndur
   REAL, DIMENSION(366) :: q
   REAL, DIMENSION(MXYRS, MXDUR) :: qm
   INTEGER, DIMENSION(6) :: tedate, tsdate
   REAL :: tsfill, zap
   INTEGER, DIMENSION(6), SAVE :: ydate
   EXTERNAL cvarar, intchr, pmxtxi, timdif, tsdsgn, wdbsac, wdbsai, wdbsgi, wdbsgr, wddscl, &
         & wdtget, wdtput, wtfndt, wud2id, zipc, zipr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     **** cousin to NDHILO ****
   !     This routine gets options from the user and determines n-day
   !     high and low flow for each year between a start and end date.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITION + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMFL  - Fortran unit number of users WDM file
   !     IDSN   - Input dataset number
   !     OWDM   - output wdm unit number
   !     ODSN   - Output dataset number
   !     RETCOD - Return code
   !     HILOFG - hi or low flow wanted flag (1-hi,2-lo)
   !     DTRAN  - transformation function
   !     NDAY   - n-day value to use
   !     CSEN   - scenario name
   !     CLOC   - location name
   !     CCON   - constituent name

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA l4/4/, l1/1/, l256/256/, l257/257/
   DATA ndur/1, 2, 3, 7, 10, 30, 60, 90, 183, 365/
   DATA ydate/0, 1, 1, 0, 0, 0/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   tuy = 6
   tud = 4
   just = 0
   dtovwr = 0
   sclu = 72
   ts = 1
   blnk = " "
   i = 80 * MXDUR
   CALL zipc(i, blnk, buff)

   smo = 10
   emo = 9
   !     init to default number of durations
   rdur(Nday) = real(ndur(Nday))
   IF (Hilofg == 1) THEN
      !       do for high periods
      zap = -1.0E20
   ELSE IF (Hilofg == 2) THEN
      !       do for low periods
      zap = 1.0E20
   END IF

   !     get start/end date for each dataset
   gpflg = 1
   CALL wtfndt(Wdmfl, Idsn, gpflg, drec, tsdate, tedate, errcod)
   IF (errcod == 0) THEN
      !       dates found ok
      !         data starts in month after start of season
      !         start analysis in next year (first full year)
      IF (tsdate(2) > smo) tsdate(1) = tsdate(1) + 1
      tsdate(2) = smo
      !         data ends in month before end of season
      !         end analysis in previous year (last full year)
      IF (tedate(2) < emo) tedate(1) = tedate(1) - 1
      tedate(2) = emo
      tedate(3) = daymon(tedate(1), tedate(2))
   END IF
   IF (errcod == 0) THEN
      !       get number of years
      IF (emo > smo) THEN
         !         period within one year
         tyr = tedate(1) - tsdate(1) + 1
         ydate(1) = tsdate(1)
      ELSE
         !         period spans two years
         tyr = tedate(1) - tsdate(1)
         ydate(1) = tsdate(1) + 1
      END IF
      IF (tyr > MXYRS) tyr = MXYRS

      nyr = 1
      tedate(1) = tsdate(1)
      IF (emo < smo) tedate(1) = tedate(1) + 1
      CALL timdif(tsdate, tedate, tud, ts, nval)
      l = Nday * MXYRS
      CALL zipr(l, zap, qm)

      !       get TSFILL attribute for check of missing data
      saind = 32
      salen = 1
      CALL wdbsgr(Wdmfl, Idsn, saind, salen, tsfill, Retcod)
      !         set TSFILL
      IF (Retcod/=0) tsfill = -999.0
      !       get time step
      saind = 33
      CALL wdbsgi(Wdmfl, Idsn, saind, salen, tstep, Retcod)
      !         set time step to default of one
      IF (Retcod/=0) tstep = 1
      !       get time units
      saind = 17
      CALL wdbsgi(Wdmfl, Idsn, saind, salen, tunits, errcod)
      !         set default time units to days
      IF (errcod/=0) tunits = 4
   END IF

   IF (errcod == 0) THEN
      !       everything ok so far, processing input dataset n
      sgrp = 12
      itmpx(1) = Idsn
      CALL pmxtxi(Messfl, sclu, sgrp, l1, l1, l1, l1, itmpx)
      !       keep track of lines output so buffer doesn't blow out
      iline = 1
      Loop_1_1: DO
         !         get year of data from WDM
         qflg = 30
         CALL wdtget(Wdmfl, Idsn, ts, tsdate, nval, Dtran, qflg, tud, q, Retcod)
         IF (Retcod == 0) THEN
            !           check for bad values
            DO i = 1, nval
               !               bad data value
               IF (q(i) <= tsfill + 1.0E-9) Retcod = 1
            END DO
            IF (Retcod == 0) THEN
               !             compute statistics
               DO i = 1, nval
                  IF (i >= ndur(Nday)) THEN
                     !                 cumulate enough to check
                     ave(Nday) = 0.0
                     DO k = 1, ndur(Nday)
                        ik = i + 1 - k
                        ave(Nday) = ave(Nday) + q(ik)
                     END DO
                     IF (Hilofg == 1) THEN
                        !                   high period
                        IF (ave(Nday) > qm(nyr, Nday)) qm(nyr, Nday) = ave(Nday)
                     ELSE IF (Hilofg == 2) THEN
                        !                   low period
                        IF (ave(Nday) < qm(nyr, Nday)) qm(nyr, Nday) = ave(Nday)
                     END IF
                  END IF
               END DO
               qm(nyr, Nday) = qm(nyr, Nday) / rdur(Nday)
            ELSE
               !             year beginning & has bad values, skipped analysis
               IF (iline < 49) THEN
                  !               still room in buffer to write message
                  sgrp = 13
                  itmpx(1) = tsdate(1)
                  CALL pmxtxi(Messfl, sclu, sgrp, l1, -l1, l1, l1, itmpx)
                  !               update number of lines output so far
                  iline = iline + 1
               END IF
               qm(nyr, Nday) = tsfill
            END IF
         ELSE
            !           data read error, values set to -999
            IF (iline < 49) THEN
               !             still room in buffer to write message
               sgrp = 14
               CALL pmxtxi(Messfl, sclu, sgrp, l1, -l1, l1, l1, itmp)
               Retcod = itmp(1)
               !             update number of lines output so far
               iline = iline + 3
            END IF
            qm(nyr, Nday) = -999.0
         END IF
         nyr = nyr + 1
         IF (mod(nyr, 10) == 0) THEN
            !           _ years processed
            IF (iline < 49) THEN
               !             still room in buffer to write message
               sgrp = 15
               itmp(1) = nyr
               CALL pmxtxi(Messfl, sclu, sgrp, l1, -l1, l1, l1, itmp)
               !             update number of lines output so far
               iline = iline + 1
            END IF
         END IF
         tedate(1) = tedate(1) + 1
         tsdate(1) = tsdate(1) + 1
         CALL timdif(tsdate, tedate, tud, ts, nval)
         IF (nyr > tyr) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

   IF (errcod == 0) THEN
      !       put temp annual time-series on WDM file
      !       create a new dataset and copy attributes
      !       assume same data set type
      ntype = 0
      CALL wddscl(Wdmfl, Idsn, Owdm, Odsn, ntype, Retcod)
      IF (Retcod == 0) THEN
         !         set base year
         saind = 27
         ival(1) = 1800
         CALL wdbsai(Owdm, Odsn, Messfl, saind, l1, ival, Retcod)
         !         set time for group pointers
         saind = 34
         ival(1) = 7
         CALL wdbsai(Owdm, Odsn, Messfl, saind, l1, ival, Retcod)
         !         set time units
         saind = 17
         ival(1) = 6
         CALL wdbsai(Owdm, Odsn, Messfl, saind, l1, ival, Retcod)
         !         uniform time step
         saind = 85
         ival(1) = 1
         CALL wdbsai(Owdm, Odsn, Messfl, saind, l1, ival, Retcod)
         !         time series form
         saind = 84
         ival(1) = 1
         CALL wdbsai(Owdm, Odsn, Messfl, saind, l1, ival, Retcod)
         !         time step
         saind = 33
         ival(1) = 1
         CALL wdbsai(Owdm, Odsn, Messfl, saind, l1, ival, Retcod)
         !         set type of time-series
         CALL intchr(ndur(Nday), l4, just, olen, ctst)
         IF (Hilofg == 1) THEN
            !           do for high periods
            ctst(1) = "H"
         ELSE IF (Hilofg == 2) THEN
            !           do for low periods
            ctst(1) = "L"
         END IF
         IF (ndur(Nday) < 10) ctst(3) = "0"
         IF (ndur(Nday) < 100) ctst(2) = "0"
         !         store season
         ival(1) = smo
         CALL wdbsai(Owdm, Odsn, Messfl, l256, l1, ival, Retcod)
         ival(1) = emo
         CALL wdbsai(Owdm, Odsn, Messfl, l257, l1, ival, Retcod)
         CALL wdbsac(Owdm, Odsn, Messfl, l1, l4, ctst, Retcod)
         !         put attribute for scenario name
         saind = 288
         salen = 8
         CALL cvarar(salen, Csen, salen, ctmp)
         CALL wdbsac(Owdm, Odsn, Messfl, saind, salen, ctmp, Retcod)
         !         put attribute for constituent name
         saind = 289
         salen = 8
         CALL cvarar(salen, Ccon, salen, ctmp)
         CALL wdbsac(Owdm, Odsn, Messfl, saind, salen, ctmp, Retcod)
         !         put attribute for location name
         saind = 290
         salen = 8
         CALL cvarar(salen, Cloc, salen, ctmp)
         CALL wdbsac(Owdm, Odsn, Messfl, saind, salen, ctmp, Retcod)
         !         let time series directory know this dsn exists
         CALL wud2id(Owdm, Odsn, dsnid)
         IF (dsnid == Odsn) THEN
            !           only one wdm file or first wdm file
            CALL tsdsgn(Owdm, Odsn)
         ELSE
            !           mult wdm files
            CALL tsdsgn(i0, dsnid)
         END IF
      END IF

      qflg = 0
      CALL wdtput(Owdm, Odsn, ts, ydate, tyr, dtovwr, qflg, tuy, qm(1, Nday), Retcod)
      IF (Retcod/=0) THEN
         !         Return was &.
         IF (iline < 49) THEN
            !           still room in buffer to write message
            sgrp = 14
            itmpx(1) = Retcod
            CALL pmxtxi(Messfl, sclu, sgrp, l1, -l1, l1, l1, itmpx)
            !           update number of lines output so far
            iline = iline + 3
         END IF
      END IF
   END IF

END SUBROUTINE tshilo


SUBROUTINE stfrpl(Messfl, Wdmfl, Ndsn, Adsn, Nbyr, Neyr, Titl, Arhlog, Nsm, Nem, Lcolor, Window, &
      & Cmptyp, Clab)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MXDSN = 5
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ndsn
   INTEGER :: Messfl
   INTEGER :: Wdmfl
   INTEGER, DIMENSION(Ndsn) :: Adsn
   INTEGER :: Nbyr
   INTEGER :: Neyr
   CHARACTER(240), INTENT(IN) :: Titl
   INTEGER :: Arhlog
   INTEGER :: Nsm
   INTEGER :: Nem
   INTEGER, DIMENSION(*) :: Lcolor
   INTEGER :: Window
   INTEGER :: Cmptyp
   CHARACTER(20), DIMENSION(*) :: Clab
   !
   ! Local variable declarations
   !
   REAL, DIMENSION(27, MXDSN) :: c, ccpa
   INTEGER, EXTERNAL :: chrint
   CHARACTER(8) :: ctlab
   CHARACTER(1), DIMENSION(80) :: cx, cy
   CHARACTER(80) :: cy80
   REAL :: dev, fi, fn, skew, std, sum1, sum2, sum3, t, tni, tzi, var, xbar
   INTEGER :: drec, dtran, gpflg, i, i1, i4, idsn, ik, ilen, jlen, l3, l7, len, nparm, ntop, ntot, &
         & qflg, retcod, saind, salen, sclu, sgrp, tsstep, tunits, ugflg, wclu
   INTEGER, DIMENSION(6) :: edate, sdate
   REAL, DIMENSION(27) :: fk, se
   REAL, DIMENSION(27, 35) :: fneg, plus
   CHARACTER(1), DIMENSION(20, 2, MXDSN) :: glb
   REAL, DIMENSION(35) :: gn, gp
   CHARACTER(1), DIMENSION(240) :: gtitl
   INTEGER, SAVE :: i240, l20, l80
   INTEGER, DIMENSION(MXDSN) :: ilh, n, nzi
   INTEGER, EXTERNAL :: lenstr
   REAL, DIMENSION(120, MXDSN) :: sz, x
   CHARACTER(1), DIMENSION(20) :: tmplab
   CHARACTER(240) :: tmtitl
   CHARACTER(1), DIMENSION(4) :: tstype
   REAL, DIMENSION(120) :: y
   EXTERNAL carvar, copyc, cpa193, cvarar, fillgn, fillgp, filln, fillp, fillpl, gettxt, intchr, &
         & intern, inters, prntxt, qtfrpl, rank, ranklw, timdif, wdbsgc, wdtget, wtfndt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine sets up a frequency plot for specified data sets.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     WDMFL  - Fortran unit number of users WDM file
   !     NDSN   - no of WDM datasets for analysis
   !     ADSN   - WDM dataset numbers for analysis
   !     NBYR   - begin year for analysis
   !     NEYR   - end year for analysis
   !     ARHLOG - arith or log flag
   !     NSM    - starting month
   !     NEM    - ending month
   !     TITL   - title of plot
   !     LCOLOR - color of each line in plot
   !     WINDOW - window to plot in
   !     CMPTYP - computer type
   !     CLAB   - label for each data set

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATION + + +
   DATA i240/240/
   DATA l20, l80/20, 80/

   !     + + + END SPECIFICATIONS + + +

   i1 = 1
   i4 = 4
   l7 = 7
   l3 = 3
   sclu = 72
   wclu = 153
   ugflg = 0
   idsn = 0

   CALL filln(fneg)
   CALL fillp(plus)
   CALL fillgn(gn)
   CALL fillgp(gp)
   tunits = 6
   tsstep = 1
   gpflg = 0
   drec = 0
   Loop_1_1: DO

      !       loop to do plot for each data set selected
      idsn = idsn + 1

      !       get available dates
      CALL wtfndt(Wdmfl, Adsn(idsn), gpflg, drec, sdate, edate, retcod)
      nparm = 0
      nzi(idsn) = 0
      !       get type of flow statistic
      saind = 1
      salen = 4
      CALL wdbsgc(Wdmfl, Adsn(idsn), saind, salen, tstype, retcod)
      IF (tstype(1) == "H") THEN
         ilh(idsn) = 1
         cy80 = "   -DAY HIGH VALUE"
         CALL carvar(l3, tstype(2), l3, cy80)
         CALL cvarar(l80, cy80, l80, cy)
      ELSE IF (tstype(1) == "L") THEN
         ilh(idsn) = 0
         cy80 = "   -DAY LOW VALUE"
         CALL carvar(l3, tstype(2), l3, cy80)
         CALL cvarar(l80, cy80, l80, cy)
      ELSE
         !         problem, this is not the right kind of data set
         retcod = 2
      END IF
      IF (cy(1) == "0") THEN
         !         remove leading zero
         cy(1) = " "
         !           remove another leading zero
         IF (cy(2) == "0") cy(2) = " "
      END IF
      IF (retcod == 0) THEN
         !         set start and end year
         sdate(1) = Nbyr
         edate(1) = Neyr
         CALL timdif(sdate, edate, tunits, tsstep, n(idsn))

         IF (n(idsn) <= 3) THEN
            !           not enough data values
            retcod = 1
         ELSE
            !           get data
            dtran = 0
            qflg = 31
            CALL wdtget(Wdmfl, Adsn(idsn), tsstep, sdate, n(idsn), dtran, qflg, tunits, y, retcod)
            IF (retcod == 0) THEN
               !             get number of good years and non-zero years
               DO i = 1, n(idsn)
                  IF (y(i) >= 1.0E-9) THEN
                     nparm = nparm + 1
                     y(nparm) = y(i)
                  ELSE IF (y(i) > -1.0E-9) THEN
                     !                 zero defined as between -1.0E-9 and 1.0E-9
                     nzi(idsn) = nzi(idsn) + 1
                  END IF
                  !               negative values ignored
               END DO
            END IF
         END IF
      END IF
      IF (retcod == 0) THEN
         CALL fillpl(se)
         n(idsn) = nparm

         sum1 = 0.0
         IF (Arhlog == 1) THEN
            !           compute with no transformations
            DO i = 1, n(idsn)
               x(i, idsn) = y(i)
               sum1 = sum1 + x(i, idsn)
            END DO
         ELSE
            !           convert data to logs base 10 and accumulate
            !           the sum of the logs for computation of mean
            DO i = 1, n(idsn)
               x(i, idsn) = alog10(y(i))
               sum1 = sum1 + x(i, idsn)
            END DO
         END IF
         !         accumulate sum of squares and cube of deviations from mean
         fn = float(n(idsn))
         xbar = sum1 / fn
         sum2 = 0.0
         sum3 = 0.0
         DO i = 1, n(idsn)
            dev = x(i, idsn) - xbar
            IF (abs(dev) < 1.0E12) THEN
               sum2 = sum2 + dev * dev
               sum3 = sum3 + dev * dev * dev
            ELSE
               !             datum too large
               ugflg = 1
            END IF
         END DO
         !         compute the variance
         var = sum2 / (fn - 1.0)

         IF (var > 0.1E-7 .AND. ugflg == 0) THEN
            !           compute the standard deviation
            std = sqrt(var)
            !           compute the skewness
            skew = (fn * sum3) / ((fn - 1.0) * (fn - 2.0) * std * std * std)
         ELSE
            ugflg = 1
         END IF

         IF (ugflg == 0) THEN
            IF (ilh(idsn) == 0) THEN
               CALL ranklw(n(idsn), x(1, idsn))
            ELSE
               CALL rank(n(idsn), x(1, idsn))
            END IF
            IF (abs(skew) > 3.30) THEN
               ugflg = 1
            ELSE IF (skew >= 0.0) THEN
               CALL inters(skew, plus, gp, fk, ik)
               IF (ik/=0) ugflg = 1
            ELSE
               CALL intern(skew, fneg, gn, fk, ik)
               IF (ik/=0) ugflg = 1
            END IF

            IF (ugflg == 0) THEN
               DO i = 1, 27
                  c(i, idsn) = xbar + fk(i) * std
               END DO
               ntop = 0
               ntot = n(idsn) + nzi(idsn)
               !               conditional probability adjustment
               IF (nzi(idsn) > 0) CALL cpa193(c(1, idsn), ntot, nzi(idsn), ntop, ccpa(1, idsn))

               t = n(idsn)
               tzi = nzi(idsn)
               tni = t + tzi
               DO i = 1, n(idsn)
                  fi = float(i)
                  IF (ilh(idsn) == 1 .OR. nzi(idsn) == 0) THEN
                     !                 for highs w and w/o zeros, plot lows w/o zeros
                     sz(i, idsn) = fi / (tni + 1.0)
                  ELSE
                     sz(i, idsn) = (fi + tzi) / (tni + 1.0)
                  END IF
               END DO
            END IF
         END IF
      END IF
      !         problem in computations, dont plot
      IF (ugflg/=0) retcod = 3

      !       set specs for curves
      !       Log-Pearson Type III
      sgrp = 25
      len = 80
      CALL gettxt(Messfl, wclu, sgrp, len, glb(1, 1, idsn))
      !         delete Log- if not Log-Pearson analysis
      IF (Arhlog == 1) CALL copyc(l20, glb(5, 2, idsn), glb(1, 2, idsn))
      !       set name of data set (scen/loc/const)
      CALL cvarar(l20, Clab(idsn), l20, tmplab)
      ilen = lenstr(l20, tmplab)
      CALL cvarar(l20, Clab(idsn), l20, glb(1, 1, idsn))
      IF (ilen < 14) THEN
         !         room to add 'points'
         ctlab = " Points "
         ilen = ilen + 1
         CALL cvarar(l7, ctlab, l7, glb(ilen, 1, idsn))
      END IF
      !       see if another data set to do
      IF (retcod/=0 .OR. idsn >= Ndsn .OR. idsn >= MXDSN) THEN

         IF (Titl(1:8) == "Analysis") THEN
            !       remove first 36 characters
            tmtitl = " "
            tmtitl = Titl(37:240)
         ELSE
            !       remove first 18 characters
            tmtitl = " "
            tmtitl = Titl(19:240)
         END IF
         CALL cvarar(i240, tmtitl, i240, gtitl)
         !     add dates to title
         ilen = lenstr(i240, gtitl)
         tmtitl = ",      through      "
         CALL cvarar(l20, tmtitl, l20, gtitl(ilen + 1))
         CALL intchr(Nbyr, i4, i1, jlen, gtitl(ilen + 3))
         CALL intchr(Neyr, i4, i1, jlen, gtitl(ilen + 16))
         !     label for x and y axes
         IF (ilh(idsn) == 1) THEN
            !       for high flow
            sgrp = 46
         ELSE
            sgrp = 43
         END IF
         len = 80
         CALL gettxt(Messfl, wclu, sgrp, len, cx)

         IF (retcod == 0) THEN
            !       go ahead and do plot
            CALL qtfrpl(idsn, Arhlog, Window, ilh, Cmptyp, glb, cy, cx, gtitl, Lcolor, nzi, ccpa, &
                  & c, sz, se, x, n)
         ELSE IF (retcod == 1) THEN
            !       not enough data values
            sgrp = 31
            CALL prntxt(Messfl, sclu, sgrp)
         ELSE IF (retcod == 2) THEN
            !       this is not the right kind of data set
            sgrp = 32
            CALL prntxt(Messfl, sclu, sgrp)
         ELSE IF (retcod == 3) THEN
            !       problem in computations
            sgrp = 33
            CALL prntxt(Messfl, sclu, sgrp)
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE stfrpl


SUBROUTINE sfplot(Messfl, Sclu, X, Sz, C, Se, N, Nz, Ilh, Nmdays, Statn, Gdevty, Logarh, Nsm, Nem)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   REAL, INTENT(IN), DIMENSION(120) :: X
   REAL, DIMENSION(120) :: Sz
   REAL, INTENT(IN), DIMENSION(27) :: C
   REAL, DIMENSION(27) :: Se
   INTEGER, INTENT(IN) :: N
   INTEGER, INTENT(IN) :: Nz
   INTEGER, INTENT(IN) :: Ilh
   INTEGER :: Nmdays
   CHARACTER(1), DIMENSION(80) :: Statn
   INTEGER :: Gdevty
   INTEGER, INTENT(IN) :: Logarh
   INTEGER, INTENT(IN) :: Nsm
   INTEGER, INTENT(IN) :: Nem
   !
   ! Local variable declarations
   !
   CHARACTER(1), SAVE :: blnk
   CHARACTER(1), DIMENSION(5), SAVE :: cd, ch
   CHARACTER(1), DIMENSION(80) :: cdum, cx, cy
   CHARACTER(1), DIMENSION(4), SAVE :: cl
   CHARACTER(80) :: cx80, cy80
   REAL, EXTERNAL :: gausex, srmax, srmin
   INTEGER, DIMENSION(4), SAVE :: gbvalf, gtics
   INTEGER, DIMENSION(2), SAVE :: gcl, gcv, gln, gpt, gsy
   INTEGER :: gdevcd, i, iimax, iimin, imax, imin, ind, ipos, just, len, loc, lx, np, nzp, olen, &
         & retcod, sgrp
   CHARACTER(1), DIMENSION(20, 4) :: glb
   REAL, DIMENSION(2) :: gloc
   REAL, DIMENSION(4) :: gplmn, gplmx, vmax, vmin
   REAL, SAVE :: gsizel, gxlen, gxpage, gxphys, gylen, gypage, gyphys, r0
   CHARACTER(1), DIMENSION(240) :: gtitl
   INTEGER, DIMENSION(4) :: gtran, which
   INTEGER, SAVE :: i1, i2, i240, i3, i4, i5, i80, l20
   INTEGER, DIMENSION(2) :: ll
   CHARACTER(1), DIMENSION(12, 3), SAVE :: mc
   REAL, DIMENSION(120) :: tmp
   REAL :: xmax, xmin, ymax, ymin, z
   EXTERNAL anprgt, carvar, chrchr, copyi, cvarar, gettxt, gpcurv, gpdata, gpdevc, gplabl, gplbxb, &
         & gpledg, gpncrv, gpscle, gpsize, gpvar, gpwcxy, intchr, scalit, zipc
   !
   ! End of declarations
   !

   !     + +  PURPOSE + + +
   !     Fill graphics common block with default values for
   !     Log-Pearson type plot, cousin to fplot in awstat

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     X      - log of peak flows base 10
   !     SZ     - probabilities as a fraction
   !     C      - log of computed flow base 10
   !     SE     - probabilities of computed flows
   !     N      - number of measured peak flows
   !     NZ     - number of zero peak flows
   !     ILH    - flag for statistic (0-low, 1-high, 0-month or other)
   !     NMDAYS - number of days for flow statistic
   !     STATN  - station number and name
   !     GDEVTY - device type
   !              1 - display monitor
   !              2 - laser printer
   !              3 - pen plotter
   !              4 - CGM or GKS meta file
   !     LOGARH - log transformation flag, 1-yes, 2-no
   !     NSM    - start month of season
   !     NEM    - end month of season

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATION + + +
   DATA i1, i2, i3, i4, i5, i80, i240, blnk, r0/1, 2, 3, 4, 5, 80, 240, " ", 0.0/
   DATA gcv/6, 6/, gln/0, 1/, gsy/4, 0/, gpt/0, 0/, gcl/1, 1/, l20/20/
   DATA cl/"l", "o", "w", " "/, ch/"h", "i", "g", "h", " "/cd/"-", "d", "a", "y", " "/
   DATA gbvalf, gtics/4*1, 4*10/
   DATA gsizel, gxpage, gypage, gxphys, gyphys, gxlen, gylen/0.11, 10.0, 8.0, 1.5, 1.5, 7.5, 5.0/
   DATA mc/"J", "a", "n", "F", "e", "b", "M", "a", "r", "A", "p", "r", "M", "a", "y", "J", "u", &
         &"n", "J", "u", "l", "A", "u", "g", "S", "e", "p", "O", "c", "t", "N", "o", "v", "D", "e",&
         &"c"/

   !     + + + END SPECIFICATIONS + + +

   np = N
   IF (np > 120) np = 120
   nzp = Nz
   IF (nzp > 120) nzp = 120

   !     set default device
   ind = 39 + Gdevty
   CALL anprgt(ind, gdevcd)
   CALL gpdevc(Gdevty, gdevcd)
   !     number of curves and variables
   CALL gpncrv(i2, i4)
   !     data to plot
   ipos = 1
   DO i = 1, np
      tmp(i) = gausex(Sz(i))
   END DO
   z = abs(tmp(1))
   IF (z < abs(tmp(np))) z = abs(tmp(np))
   vmin(1) = -z
   vmax(1) = z
   which(1) = 4
   CALL gpdata(i1, np, tmp, retcod)

   ipos = ipos + np
   DO i = 1, np
      IF (Logarh == 1) THEN
         tmp(i) = 10.0**X(i)
      ELSE
         tmp(i) = X(i)
      END IF
   END DO
   vmin(2) = srmin(np, tmp)
   vmax(2) = srmax(np, tmp)
   which(2) = 1
   CALL gpdata(i2, np, tmp, retcod)

   ipos = ipos + np
   DO i = 1, 27
      tmp(i) = gausex(Se(i))
   END DO
   IF (Ilh == 1) THEN
      !       for high flows
      DO i = 1, 27
         IF (tmp(i) < -z) imin = i
         IF (tmp(i) < z) imax = i
      END DO
      imin = imin + 1
      vmin(3) = tmp(imin)
      vmax(3) = tmp(imax)
   ELSE
      !       for low flows
      DO i = 1, 27
         IF (tmp(i) > -z) imax = i
         IF (tmp(i) > z) imin = i
      END DO
      imin = imin + 1
      vmin(3) = tmp(imax)
      vmax(3) = tmp(imin)
   END IF
   len = abs(imax - imin) + 1
   which(3) = 4
   !     drop any zero flows if analysis with logs
   IF (Logarh == 1) THEN
      !       values in C are logs when LOGARH = 1
      iimin = imin
      iimax = imax
      DO i = imin, imax
         IF (C(i) < -10.0) iimin = i + 1
      END DO
      !       reset IMIN and LEN
      len = abs(iimax - iimin) + 1
      imin = iimin
      imax = iimax
   END IF
   CALL gpdata(i3, len, tmp(imin), retcod)

   ipos = ipos + len
   DO i = imin, imax
      IF (Logarh == 1) THEN
         tmp(i) = 10.0**C(i)
      ELSE
         tmp(i) = C(i)
      END IF
   END DO
   vmin(4) = srmin(len, tmp(imin))
   vmax(4) = srmax(len, tmp(imin))
   which(4) = 1
   CALL gpdata(i4, len, tmp(imin), retcod)

   !     set which variable for each curve
   CALL gpwcxy(i1, i2, i1)
   CALL gpwcxy(i2, i4, i3)

   !     labels and axis type
   CALL zipc(i80, blnk, cdum)
   !     select log or arith for left y-axis
   !     if LOGARH = 1, LL = 2,   if LOGARH = 2, LL = 1
   ll(1) = 3 - Logarh
   ll(2) = 0
   !     label for x and y axes
   IF (Ilh == 1) THEN
      !       for high flow
      sgrp = 46
      lx = 3
   ELSE
      sgrp = 43
      lx = 3
   END IF
   len = 80
   CALL gettxt(Messfl, Sclu, sgrp, len, cx)

   IF (Ilh == 1) THEN
      cy80 = "   -DAY HIGH VALUE"
      CALL cvarar(i80, cy80, i80, cy)
      just = 0
      CALL intchr(Nmdays, i3, just, i, cy)
   ELSE
      cy80 = "   -DAY LOW VALUE"
      CALL cvarar(i80, cy80, i80, cy)
      just = 0
      CALL intchr(Nmdays, i3, just, i, cy)
   END IF

   CALL zipc(i240, blnk, gtitl)
   len = 80
   CALL chrchr(len, Statn, gtitl)
   CALL gplabl(lx, ll, r0, cy, cx, cdum, gtitl)
   !     also x-axis label
   CALL carvar(i80, cx, i80, cx80)
   CALL gplbxb(cx80)
   !     determine default x-axis scale based on min/max values
   IF (vmin(1) < vmin(3)) THEN
      xmin = vmin(1)
   ELSE
      xmin = vmin(3)
   END IF
   IF (vmax(1) > vmax(3)) THEN
      xmax = vmax(1)
   ELSE
      xmax = vmax(3)
   END IF
   CALL scalit(lx, xmin, xmax, gplmn(4), gplmx(4))
   !     determine default y-axis scale based on min/max values
   IF (vmin(2) < vmin(4)) THEN
      ymin = vmin(2)
   ELSE
      ymin = vmin(4)
   END IF
   IF (vmax(2) > vmax(4)) THEN
      ymax = vmax(2)
   ELSE
      ymax = vmax(4)
   END IF
   CALL scalit(ll(1), ymin, ymax, gplmn(1), gplmx(1))
   !     set scale for axes
   gplmn(2) = 0.0
   gplmn(3) = 0.0
   gplmx(2) = 0.0
   gplmx(3) = 0.0
   CALL gpscle(gplmn, gplmx, gtics, gbvalf)
   !     location of legend
   IF (Ilh == 1) THEN
      gloc(1) = 0.05
   ELSE
      gloc(1) = 0.5
   END IF
   gloc(2) = 0.9
   CALL gpledg(gloc)
   !     get variable names and set min/max for each variable
   !     Assigned std deviates, Observed flow, Calc std deviates,
   !     Estimated flow
   sgrp = 24
   len = 80
   CALL gettxt(Messfl, Sclu, sgrp, len, glb)
   !     set transformations flags
   gtran(1) = 1
   gtran(2) = ll(1)
   gtran(3) = 1
   gtran(4) = ll(1)
   CALL gpvar(vmin, vmax, which, gtran, glb)
   !     set specs for curves
   !     Observed    Log-Pearson Type III
   sgrp = 25
   len = 80
   CALL gettxt(Messfl, Sclu, sgrp, len, glb)

   !       delete Log- if not Log-Pearson analysis
   IF (Logarh == 2) CALL copyi(l20, glb(5, 2), glb(1, 2))
   !     construct label for flow statistic
   IF (Ilh >= 0) THEN
      !       n-day (high/low) flow
      loc = 1
      len = 5
      CALL intchr(Nmdays, len, i1, olen, glb(loc, 1))
      loc = loc + olen
      CALL chrchr(i5, cd, glb(loc, 1))
      loc = loc + i5
      IF (Ilh == 0) THEN
         CALL chrchr(i4, cl, glb(loc, 1))
         loc = loc + i4
      ELSE
         CALL chrchr(i5, ch, glb(loc, 1))
         loc = loc + i5
      END IF
   ELSE
      !       month-to month flow
      loc = 1
      len = 3
      CALL chrchr(len, mc(Nsm, 1), glb(loc, 1))
      glb(4, 1) = "-"
      loc = 5
      CALL chrchr(len, mc(Nem, 1), glb(loc, 1))
      loc = 9
   END IF

   CALL gpcurv(gcv, gln, gsy, gcl, gpt, glb)
   !     set plot sizes
   CALL gpsize(gsizel, gxpage, gypage, gxphys, gyphys, gxlen, gylen, r0)

END SUBROUTINE sfplot

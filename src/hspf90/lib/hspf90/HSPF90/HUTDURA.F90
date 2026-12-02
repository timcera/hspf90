SUBROUTINE pduran(Ndelt, Sdatim, Edatim, Ndamon, Emfg, Maxosv, Osvkey)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv2_ecount, &
         file => crinv2_file, &
         opno => crinv2_opno, &
         opntab => crinv2_opntab, &
         optno => crinv2_optno, &
         outlev => crinv2_outlev
   USE hspf_scratch_cdura, ONLY: datim, &
         datime, &
         datims, &
         delt, &
         durano, &
         durat, &
         gendat, &
         lcconc, &
         lcnum, &
         level, &
         m, &
         messu, &
         msgfl, &
         nday, &
         ndur, &
         nlev, &
         pivl, &
         pivlno, &
         punit, &
         pyrend, &
         season, &
         sesone, &
         sesons, &
         uunits
   USE hspf_scratch_state, ONLY: &
         ipad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process the input for the duranl module

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ndelt
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(5) :: Edatim
   INTEGER, INTENT(IN), DIMENSION(12) :: Ndamon
   INTEGER, INTENT(IN) :: Emfg
   INTEGER, INTENT(IN) :: Maxosv
   INTEGER, INTENT(INOUT) :: Osvkey

   !  + + + ARGUMENT DEFINITIONS + + +
   !     NDELT  - simulation time interval in minutes
   !     SDATIM - starting date/time
   !     EDATIM - ending date/time
   !     NDAMON - no. of days in each month of calendar year
   !     EMFG   - english/metric units flag (english-1,metric-2)
   !     MAXOSV - maximum size of osv
   !     OSVKEY - last osv file record written

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION DURANL1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: fgerr, i, i1, i10, i16, i2, i3, i4, i5, j, osvknd, osvkst, osvrec, sclu, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL endate, hsckfl, itable, omsg, omstr, putosv, rtable, stdate

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 372

   !     initialize the entire osv
   DO i = 1, 6000
      IPad(i) = -999
   END DO

   MEssu = FIle(1)
   MSgfl = FIle(15)
   i1 = 1
   i2 = 2
   i3 = 3
   i4 = 4
   i5 = 5
   i10 = 10
   i16 = 16

   IF (OUtlev > 0) THEN
      WRITE(MEssu, 99001) OPtno, Ndelt

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " ", 132("+"), /, &
            " PROCESSING INPUT FOR DURATION ANALYSIS OPERATION NO. ", i5, &
            &"   TIME INTERVAL= ", i5, " MINS")
   END IF

   !     incorporate information from global and opn sequence blocks
   DO i = 1, 5
      DAtim(i) = Sdatim(i)
      DAtims(i) = Sdatim(i)
      DAtime(i) = Edatim(i)
   END DO
   DO i = 1, 12
      NDay(i) = Ndamon(i)
   END DO

   UUnits = Emfg
   DUrano = OPtno
   DElt = Ndelt
   PIvlno = 0
   PIvl = 1
   PYrend = 1

   !     get general data - table-type gen-durdata
   CALL itable(i1, i1, i16, i1, GEndat)
   M = NLev + 2

   !     check output file - if not open,
   !     then open it with a standard name
   IF (PUnit > 0) CALL hsckfl(PUnit)

   !     get analysis season - table-type season
   CALL itable(i2, i1, i10, i1, SEason)

   !     check that starting mo/day/hr/min are valid and convert to
   !     internal format
   CALL stdate(Ndamon, MEssu, MSgfl, ECount, SEsons)

   !     check that ending mo/day/hr/min are valid and convert to
   !     internal format
   CALL endate(Ndamon, MEssu, MSgfl, ECount, SEsone)

   !     get and check durations to be analyzed - durations
   CALL itable(i3, i1, NDur, i1, DUrat)

   !     get the "levels" - table-type levels
   CALL rtable(i4, i1, NLev, i1, LEvel(2))
   LEvel(1) = -1.0E30
   LEvel(M) = +1.0E30
   fgerr = 0
   DO i = 1, NLev
      IF (LEvel(i + 1) >= LEvel(i + 2)) fgerr = 1
   END DO

   IF (fgerr == 1) THEN
      !       error - levels are not in ascending order
      CALL omstr(LEvel(2))
      CALL omstr(LEvel(3))
      CALL omstr(LEvel(4))
      CALL omstr(LEvel(5))
      CALL omstr(LEvel(6))
      CALL omstr(LEvel(7))
      CALL omstr(LEvel(8))
      CALL omstr(LEvel(9))
      sgrp = 11
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
   END IF

   IF (LCnum > 0) THEN
      !       input lc curves
      DO i = 1, LCnum
         j = i
         CALL rtable(i5, j, NDur, i1, LCconc(1, j))
      END DO
   END IF

   !     number of records required for osv
   osvrec = 7

   !     write the osv to disc and record the keys in opntab
   osvkst = Osvkey + 1
   osvknd = Osvkey + osvrec
   CALL putosv(osvkst, osvknd, Maxosv, IPad)
   OPntab(7, OPno) = osvkst
   OPntab(8, OPno) = osvknd
   Osvkey = osvknd

   IF (OUtlev > 0) THEN
      WRITE(MEssu, 99002) OPtno
      99002 FORMAT(/, " FINISHED PROCESSING DURATION ANALYSIS OPERATION NO. ", i5, /, " ", 132( &
            "+"))
   END IF

END SUBROUTINE pduran


SUBROUTINE duranl(Stivl, Width, Fstcal, Lstcal)
   USE hspf_scratch_cdura, ONLY: curneg, &
         curpos, &
         datim, &
         datime, &
         datims, &
         delt, &
         dsfp, &
         durano, &
         durat, &
         frqneg, &
         frqnw, &
         frqpos, &
         ivl, &
         ivl1, &
         lasneg, &
         laspos, &
         lcconc, &
         lclev, &
         lcnum, &
         lcout, &
         lctiml, &
         lctsct, &
         lctsto, &
         level, &
         lgtneg, &
         lgtnw1, &
         lgtpos, &
         m, &
         max, &
         mean, &
         messu, &
         minim, &
         mneg, &
         mnw, &
         mpos, &
         msgfl, &
         nday, &
         ndur, &
         nlev, &
         num, &
         pivl, &
         pivlno, &
         prfg, &
         pt1neg, &
         pt1nw, &
         pt1pos, &
         ptneg, &
         ptnw, &
         ptpos, &
         punit, &
         pyrend, &
         sesfg, &
         sesone, &
         sesons, &
         sneg, &
         snw, &
         spos, &
         sqneg, &
         sqnw, &
         sqpos, &
         sum, &
         sumsq, &
         title
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     perform duration analysis on a time series

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Stivl
   INTEGER, INTENT(IN) :: Width
   INTEGER, INTENT(IN) :: Fstcal
   INTEGER, INTENT(IN) :: Lstcal

   !  + + + ARGUMENT DEFINITIONS + + +
   !     STIVL  - in inpad row
   !     WIDTH  - of inpad row
   !     FSTCAL - flag indicating first interval of run
   !     LSTCAL - flag indicating last interval of run

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCK- SCRTCH, VERSION DURANL2 + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: optyp
   INTEGER, DIMENSION(2), SAVE :: tssub

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(6) :: dumnam, tsnam
   INTEGER :: finfg, flgval, idelt, idum1, idum2, idum3, idum4, idum5, idum6, idum7, lcgtlt, &
         & mxdur, mxlc, mxlev, reqfg, stafg
   REAL, DIMENSION(10, 22) :: frevng, frevps
   REAL, DIMENSION(10) :: frevnw
   REAL :: value

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA tssub/1, 1/
   DATA optyp/"DURANL"/

   !  + + + EXTERNALS + + +
   EXTERNAL addtim, durclc, hreqts

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IVl = Stivl - 1
   IVl1 = Stivl
   idelt = INT(DElt, KIND=KIND(idelt))
   mxlev = 22
   mxdur = 10
   mxlc = 5
   !     hspf only looks for lethality greater than
   lcgtlt = 1

   DO IVl = 1, Width
      IVl1 = IVl1 + 1
      !       increment time and set time-related flags
      CALL addtim(idelt, NDay, PIvl, PYrend, DAtim, PIvlno, idum1, idum2, idum3, idum4, idum5, &
            & idum6, idum7)
      !THJ        VALUE= PAD(DSFP+IVL1)
      reqfg = 1
      tsnam = "TIMSER"
      CALL hreqts(DSfp, IVl1, reqfg, MEssu, MSgfl, DAtim, optyp, DUrano, tsnam, tssub, dumnam, &
            & dumnam, dumnam, flgval, value)

      IF ((Fstcal == 1) .AND. (IVl == 1)) THEN
         !         first time of first call
         stafg = 1
      ELSE
         !         not first
         stafg = 0
      END IF

      IF ((Lstcal == 1) .AND. (IVl == Width)) THEN
         !         last time of last call
         finfg = 1
      ELSE
         !         not last
         finfg = 0
      END IF
      !       make duration calculations
      CALL durclc(mxlev, M, NLev, mxdur, NDur, mxlc, LCnum, stafg, finfg, LCout, PUnit, PRfg, &
            & TItle, DElt, DUrano, DAtim, value, DUrat, LEvel, LClev, LCconc, lcgtlt, DAtims, &
            & DAtime, SEsfg, SEsons, SEsone, CUrpos, CUrneg, LAspos, LAsneg, LGtnw1, LGtpos, &
            & LGtneg, NUm, SUm, SUmsq, MAx, MInim, FRqnw, SNw, SQnw, FRqpos, SPos, SQpos, &
            & FRqneg, SNeg, SQneg, LCtiml, LCtsct, LCtsto, MNw, MPos, MNeg, PTnw, PTpos, &
            & PTneg, PT1nw, PT1pos, PT1neg, frevnw, frevps, frevng, MEan)

   END DO

END SUBROUTINE duranl


SUBROUTINE durclc(Mxlev, M, Nlev, Mxdur, Ndur, Mxlc, Lcnum, Stafg, Finfg, Lcout, Punit, Prfg, &
      & Title, Delt, Durano, Datim, Value, Durat, Level, Lclev, Lcconc, Lcgtlt, Datims, &
      & Datime, Sesfg, Sesons, Sesone, Curpos, Curneg, Laspos, Lasneg, Lgtnw1, Lgtpos, &
      & Lgtneg, Num, Sum, Sumsq, Max, Minim, Frqnw, Snw, Sqnw, Frqpos, Spos, Sqpos, &
      & Frqneg, Sneg, Sqneg, Lctiml, Lctsct, Lctsto, Mnw, Mpos, Mneg, Ptnw, Ptpos, &
      & Ptneg, Pt1nw, Pt1pos, Pt1neg, Frevnw, Frevps, Frevng, Mean)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     make duration analysis calculations

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Mxlev
   INTEGER, INTENT(IN) :: M
   INTEGER, INTENT(IN) :: Nlev
   INTEGER, INTENT(IN) :: Mxdur
   INTEGER, INTENT(IN) :: Ndur
   INTEGER, INTENT(IN) :: Mxlc
   INTEGER, INTENT(IN) :: Lcnum
   INTEGER, INTENT(IN) :: Stafg
   INTEGER, INTENT(IN) :: Finfg
   INTEGER, INTENT(IN) :: Lcout
   INTEGER, INTENT(IN) :: Punit
   INTEGER, INTENT(IN) :: Prfg
   INTEGER, INTENT(IN), DIMENSION(10) :: Title
   REAL, INTENT(IN) :: Delt
   INTEGER, INTENT(IN) :: Durano
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   REAL, INTENT(IN) :: Value
   INTEGER, INTENT(IN), DIMENSION(Mxdur) :: Durat
   REAL, INTENT(IN), DIMENSION(Mxlev) :: Level
   INTEGER, INTENT(INOUT), DIMENSION(Mxdur, Mxlc) :: Lclev
   REAL, INTENT(IN), DIMENSION(Mxdur, Mxlc) :: Lcconc
   INTEGER, INTENT(IN) :: Lcgtlt
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Datims
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Datime
   INTEGER, INTENT(INOUT) :: Sesfg
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Sesons
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Sesone
   INTEGER, INTENT(INOUT) :: Curpos
   INTEGER, INTENT(INOUT) :: Curneg
   INTEGER, INTENT(INOUT) :: Laspos
   INTEGER, INTENT(INOUT) :: Lasneg
   INTEGER, INTENT(INOUT), DIMENSION(1) :: Lgtnw1
   INTEGER, INTENT(INOUT), DIMENSION(Mxlev) :: Lgtpos
   INTEGER, INTENT(INOUT), DIMENSION(Mxlev) :: Lgtneg
   INTEGER, INTENT(INOUT) :: Num
   REAL, INTENT(INOUT) :: Sum
   REAL, INTENT(INOUT) :: Sumsq
   REAL, INTENT(INOUT) :: Max
   REAL, INTENT(INOUT) :: Minim
   REAL, INTENT(INOUT), DIMENSION(Mxdur) :: Frqnw
   REAL, INTENT(INOUT), DIMENSION(Mxdur) :: Snw
   REAL, INTENT(INOUT), DIMENSION(Mxdur) :: Sqnw
   REAL, INTENT(INOUT), DIMENSION(Mxdur, Mxlev) :: Frqpos
   REAL, INTENT(INOUT), DIMENSION(Mxdur, Mxlev) :: Spos
   REAL, INTENT(INOUT), DIMENSION(Mxdur, Mxlev) :: Sqpos
   REAL, INTENT(INOUT), DIMENSION(Mxdur, Mxlev) :: Frqneg
   REAL, INTENT(INOUT), DIMENSION(Mxdur, Mxlev) :: Sneg
   REAL, INTENT(INOUT), DIMENSION(Mxdur, Mxlev) :: Sqneg
   INTEGER, INTENT(INOUT), DIMENSION(Mxdur, Mxlc) :: Lctiml
   INTEGER, INTENT(INOUT), DIMENSION(Mxdur, Mxlc) :: Lctsct
   INTEGER, INTENT(INOUT), DIMENSION(Mxlc) :: Lctsto
   REAL, INTENT(INOUT), DIMENSION(Mxdur) :: Mnw
   REAL, INTENT(INOUT), DIMENSION(Mxdur, Mxlev) :: Mpos
   REAL, INTENT(INOUT), DIMENSION(Mxdur, Mxlev) :: Mneg
   REAL, INTENT(INOUT), DIMENSION(Mxdur) :: Ptnw
   REAL, INTENT(INOUT), DIMENSION(Mxdur, Mxlev) :: Ptpos
   REAL, INTENT(OUT), DIMENSION(Mxdur, Mxlev) :: Ptneg
   REAL, INTENT(INOUT), DIMENSION(Mxdur) :: Pt1nw
   REAL, INTENT(INOUT), DIMENSION(Mxdur, Mxlev) :: Pt1pos
   REAL, INTENT(INOUT), DIMENSION(Mxdur, Mxlev) :: Pt1neg
   REAL, INTENT(INOUT), DIMENSION(Mxdur) :: Frevnw
   REAL, INTENT(INOUT), DIMENSION(Mxdur, Mxlev) :: Frevps
   REAL, INTENT(INOUT), DIMENSION(Mxdur, Mxlev) :: Frevng
   REAL, INTENT(INOUT) :: Mean

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MXLEV  - maximum number of levels allowed
   !     M      - number of levels + 2 (low and high buckets)
   !     NLEV   - number of levels in use
   !     MXDUR  - maximum number of durations allowed
   !     NDUR   - number of durations in use
   !     MXLC   - maximum number of lethal conc curves allowed
   !     LCNUM  - number of lethal conc curves in use
   !     STAFG  - flag indicating first interval of first call
   !     FINFG  - flag indicating last interval in last call
   !     LCOUT  - lethal conc output flag
   !     PUNIT  - print file unit number
   !     PRFG   - print output level
   !     TITLE  - heading title for output
   !     DELT   - time interval of data in minutes
   !     DURANO - duration id number
   !     DATIM  - current date (yr,mo,dy,hr,mn)
   !     VALUE  - current data value
   !     DURAT  - values for each duration
   !     LEVEL  - values for each level
   !     LCLEV  - lethal concentration levels
   !     LCCONC - lethal concentrations
   !     LCGTLT - lethal greater than(1) or less than(2) flag
   !     DATIMS - starting date/time
   !     DATIME - ending date/time
   !     SESFG  - season flag
   !     SESONS - season start date/time
   !     SESONS - season end date/time
   !     CURPOS - current positive level
   !     CURNEG - current negative level
   !     LASPOS - last positive level
   !     LASNEG - last negative level
   !     LGTNW1 - number of intervals with no water
   !     LGTPOS - number of intervals less
   !     LGTNEG - number of intervals less
   !     NUM    - number of valid values
   !     SUM    - sum of valid values
   !     SUMSQ  - sum of valid values squared
   !     MAX    - maximum valid value
   !     MINIM  - minimum valid value
   !     FRQNW  - number of no water events for each duration
   !     SNW    - length of no water events for each duration
   !     SQNW   - stand dev of len of no water events for each duration
   !     FRQPOS - number of pos events for each duration at each level
   !     SPOS   - length of positive events for each duration at each level
   !     SQPOS  - stand dev of len of pos events for each dur at each level
   !     FRQNEG - number of neg events for each duration at each level
   !     SNEG   - length of negative events for each duration at each level
   !     SQNEG  - stand dev of len of neg events for each dur at each level
   !     LCTIML - amount of time in lethal events at each level
   !     LCTSCT - amount of time in potential lethal event
   !     LCTSTO - amout of time spent in lethal events
   !     MNW    - ave len of no water events for each duration
   !     MPOS   - ave len of pos events for each duration for each level
   !     MNEG   - ave len of neg events for each duration for each level
   !     PTNW   - frac of time in no water events for each dur
   !     PTPOS  - frac of time in pos events for each dur for each level
   !     PTNEG  - frac of time in neg events for each dur for each level
   !     PT1NW  - frac time in nw events/frac time in dur1 for each dur
   !     PT1POS - frac time in pos events/frac time in dur1 for each dur & lev
   !     PT1NEG - frac time in neg events/frac time in dur1 for each dur & lev
   !     FREVNW - frac nw events/frac nw events in dur1 for each dur
   !     FREVPS - frac pos events/frac pos events in dur1 for each dur & lev
   !     FREVNG - frac neg events/frac neg events in dur1 for each dur & lev
   !     MEAN   - mean of valid values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dif, difs, i1, jj, lca, lcchk, lclevn, lclevo, lctemp, lcx, lcy, lcz
   INTEGER, DIMENSION(5) :: exdat

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL durdmp, durfin, durini, exdate, tdifx

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1

   !       first time, need to initialize
   IF (Stafg == 1) CALL durini(Mxlev, Mxdur, Mxlc, M, Level, Datim, Lcnum, Sesons, Sesone, Laspos, &
         & Lasneg, Lgtnw1, Lgtpos, Lgtneg, Frqnw, Snw, Sqnw, Frqpos, Frqneg, &
         & Spos, Sneg, Sqpos, Sqneg, Num, Sum, Sumsq, Mean, Max, Minim, Sesfg, &
         & Lclev, Lctiml, Lctsct, Lctsto)

   IF (Sesfg < 2) THEN
      !       we are doing a seasonal analysis
      CALL tdifx(Datim(1), Datim, difs)
      IF (Sesfg == 0) THEN
         !         we have been outside the analysis season - find out if
         !         we're now in it
         CALL tdifx(Datim(1), Sesons, dif)
         IF (difs > dif) THEN
            !           we're in - update date/time for start of next season
            !           WRITE(*,*) 'into   season:',DIFS,DIF,DATIM
            Sesfg = 1
            Sesons(1) = Sesons(1) + 1
         END IF
      ELSE
         !         we have been inside the analysis season - find out if
         !         we've moved outside
         CALL tdifx(Datim(1), Sesone, dif)
         IF (difs > dif) THEN
            !           we're out - update date/time for end of next season
            !           WRITE(*,*) 'out of season:',DIFS,DIF,DATIM
            Sesfg = 0
            Sesone(1) = Sesone(1) + 1
         END IF
      END IF
   END IF

   IF (Sesfg > 0) THEN
      !       we are in the analysis season
      IF (Value < -1.0E10) THEN
         !         invalid value
         Curpos = 1
         Curneg = M
         Lgtnw1(1) = Lgtnw1(1) + 1
      ELSE
         !         valid value
         Num = Num + 1
         Sum = Sum + Value
         Sumsq = Sumsq + Value * Value
         !           new max value
         IF (Value > Max) Max = Value
         !           new min value
         IF (Value < Minim) Minim = Value
         CALL durdmp(i1, i1, i1, Lgtnw1, Ndur, Durat, Frqnw, Snw, Sqnw)

         jj = 1
         Loop_1_1: DO
            IF (Level(jj) <= Value) THEN
               !             try next level
               Curpos = jj
               jj = jj + 1
            ELSE
               !             this is it
               jj = 0
            END IF
            IF (jj <= 0) THEN

               Curneg = Curpos + 1

               jj = 1
               DO
                  IF (jj <= Curpos) THEN
                     Lgtpos(jj) = Lgtpos(jj) + 1
                     jj = jj + 1
                  ELSE
                     jj = 0
                  END IF
                  IF (jj <= 0) THEN

                     jj = Curneg
                     DO
                        IF (jj <= M) THEN
                           Lgtneg(jj) = Lgtneg(jj) + 1
                           jj = jj + 1
                        ELSE
                           jj = 0
                        END IF
                        IF (jj <= 0) THEN

                           jj = Curpos + 1
                           CALL durdmp(jj, Laspos, Mxlev, Lgtpos, Ndur, Durat, Frqpos, Spos, &
                                 & Sqpos)
                           jj = Curneg - 1
                           CALL durdmp(Lasneg, jj, Mxlev, Lgtneg, Ndur, Durat, Frqneg, Sneg, &
                                 & Sqneg)
                           Laspos = Curpos
                           Lasneg = Curneg

                           IF (Lcnum > 0) THEN
                              !           lethal concentration analysis
                              DO lca = 1, Lcnum
                                 lctemp = 0
                                 lcz = Ndur + 1
                                 DO lcx = 1, Ndur
                                    lclevo = Lclev(lcx, lca)
                                    lclevn = 1
                                    IF (Lcgtlt == 1) THEN
                                       !                 looking for greater than
                                       IF (Value >= Lcconc(lcx, lca)) THEN
                                          lcchk = 1
                                       ELSE
                                          lcchk = 0
                                       END IF
                                    ELSE IF (Lcgtlt == 2) THEN
                                       !                 looking for less than
                                       IF (Value <= Lcconc(lcx, lca)) THEN
                                          lcchk = 1
                                       ELSE
                                          lcchk = 0
                                       END IF
                                    END IF

                                    IF (lcchk == 1) THEN
                                       !                 possibly a lethal event at this duration
                                       lclevn = 2
                                       Lctsct(lcx, lca) = Lctsct(lcx, lca) + 1
                                       IF (Lctsct(lcx, lca) >= Durat(lcx)) THEN
                                          !                   lethal event at this duration
                                          lclevn = 3
                                          lctemp = Lctsct(lcx, lca) - Lctiml(lcx, lca)
                                          !                   lethal at this interval for the first
                                          ! time
                                          !                   pick up earlier times now known to be
                                          ! lethal
                                          IF (lclevo == 3) lctemp = 1
                                          !                   lethal last time too-no time to pick
                                          ! up
                                          DO lcy = 1, lcx
                                             Lctiml(lcx, lca) = 0
                                          END DO
                                          lcz = lcx + 1
                                       END IF
                                       !                 this is not a lethal event at this duration
                                    ELSE IF (lclevo/=1) THEN
                                       !                   might have been lethal last time
                                       IF (lclevo/=2 .AND. Lcout > 0 .AND. Punit > 0) THEN
                                          !                     it was, summarize it
                                          CALL exdate(Datim, exdat)
                                          WRITE(Punit, 99001) exdat, lca, Lctsct(lcx, lca), &
                                                & Lcconc(lcx, lca)

                                          !     + + + OUTPUT FORMATS + + +
                                          99001 FORMAT(5X, i4, "/", i2, "/", i2, " ", i2, ":", i2, &
                                                5X, &
                                                &"LC CURVE #", i2, 3X, " # INTERVALS ", i5, 3X, &
                                                &" CONC LEVEL ", g10.4)
                                       END IF
                                       Lctsct(lcx, lca) = 0
                                       Lctiml(lcx, lca) = 0
                                    END IF
                                    Lclev(lcx, lca) = lclevn
                                 END DO
                                 Lctsto(lca) = Lctsto(lca) + lctemp
                                 IF (lcz <= Ndur) THEN
                                    DO lcx = lcz, Ndur
                                       Lctiml(lcx, lca) = Lctiml(lcx, lca) + lctemp
                                    END DO
                                 END IF
                              END DO
                           END IF
                           EXIT Loop_1_1
                        END IF
                     END DO
                  END IF
               END DO
            END IF
         END DO Loop_1_1
      END IF
   END IF

   IF (Finfg == 1) THEN
      !       final processing
      CALL durdmp(i1, i1, i1, Lgtnw1, Ndur, Durat, Frqnw, Snw, Sqnw)
      CALL durdmp(i1, M, Mxlev, Lgtpos, Ndur, Durat, Frqpos, Spos, Sqpos)
      CALL durdmp(i1, M, Mxlev, Lgtneg, Ndur, Durat, Frqneg, Sneg, Sqneg)
      !       compute final results
      CALL durfin(Mxdur, Mxlc, Ndur, Mxlev, Nlev, M, Punit, Prfg, Num, Snw, Spos, Sneg, Level, &
            & Durat, Title, Delt, Durano, Max, Minim, Lcnum, Lctsto, Datims, Datime, Sesons, &
            & Sesone, Frqnw, Frqpos, Frqneg, Sqnw, Sqpos, Sqneg, Mean, Sum, Sumsq, Mnw, Mpos, &
            & Mneg, Ptnw, Ptpos, Ptneg, Pt1nw, Pt1pos, Pt1neg, Frevnw, Frevps, Frevng)
   END IF

END SUBROUTINE durclc


SUBROUTINE durini(Mxlev, Mxdur, Mxlc, M, Level, Datim, Lcnum, Sesons, Sesone, Laspos, Lasneg, &
      & Lgtnw1, Lgtpos, Lgtneg, Frqnw, Snw, Sqnw, Frqpos, Frqneg, Spos, Sneg, Sqpos, &
      & Sqneg, Num, Sum, Sumsq, Mean, Max, Minim, Sesfg, Lclev, Lctiml, Lctsct, Lctsto)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     initialize duration internal variables

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Mxlev
   INTEGER, INTENT(IN) :: Mxdur
   INTEGER, INTENT(IN) :: Mxlc
   INTEGER, INTENT(IN) :: M
   REAL, INTENT(IN), DIMENSION(Mxlev) :: Level
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   INTEGER, INTENT(IN) :: Lcnum
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Sesons
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Sesone
   INTEGER, INTENT(OUT) :: Laspos
   INTEGER, INTENT(OUT) :: Lasneg
   INTEGER, INTENT(OUT), DIMENSION(1) :: Lgtnw1
   INTEGER, INTENT(OUT), DIMENSION(Mxlev) :: Lgtpos
   INTEGER, INTENT(OUT), DIMENSION(Mxlev) :: Lgtneg
   REAL, INTENT(OUT), DIMENSION(Mxdur) :: Frqnw
   REAL, INTENT(OUT), DIMENSION(Mxdur) :: Snw
   REAL, INTENT(OUT), DIMENSION(Mxdur) :: Sqnw
   REAL, INTENT(OUT), DIMENSION(Mxdur, Mxlev) :: Frqpos
   REAL, INTENT(OUT), DIMENSION(Mxdur, Mxlev) :: Frqneg
   REAL, INTENT(OUT), DIMENSION(Mxdur, Mxlev) :: Spos
   REAL, INTENT(OUT), DIMENSION(Mxdur, Mxlev) :: Sneg
   REAL, INTENT(OUT), DIMENSION(Mxdur, Mxlev) :: Sqpos
   REAL, INTENT(OUT), DIMENSION(Mxdur, Mxlev) :: Sqneg
   INTEGER, INTENT(OUT) :: Num
   REAL, INTENT(OUT) :: Sum
   REAL, INTENT(OUT) :: Sumsq
   REAL, INTENT(OUT) :: Mean
   REAL, INTENT(OUT) :: Max
   REAL, INTENT(OUT) :: Minim
   INTEGER, INTENT(OUT) :: Sesfg
   INTEGER, INTENT(OUT), DIMENSION(Mxdur, Mxlc) :: Lclev
   INTEGER, INTENT(OUT), DIMENSION(Mxdur, Mxlc) :: Lctiml
   INTEGER, INTENT(OUT), DIMENSION(Mxdur, Mxlc) :: Lctsct
   INTEGER, INTENT(OUT), DIMENSION(Mxlc) :: Lctsto

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MXLEV  - maximum number of levels allowed
   !     MXDUR  - maximum number of durations allowed
   !     MXLC   - maximum number of lethal conc curves allowed
   !     M      - number of levels + 2 (low and high buckets)
   !     LEVEL  - values for each level
   !     DATIM  - current date (yr,mo,dy,hr,mn)
   !     LCNUM  - number of lethal conc curves in use
   !     SESONS - season start date/time
   !     SESONS - season end date/time
   !     LASPOS - last positive level
   !     LASNEG - last negative level
   !     LGTNW1 - number of intervals with no water
   !     LGTPOS - number of intervals less
   !     LGTNEG - number of intervals less
   !     FRQNW  - number of no water events for each duration
   !     SNW    - length of no water events for each duration
   !     SQNW   - stand dev of len of no water events for each duration
   !     FRQPOS - number of pos events for each duration at each level
   !     FRQNEG - number of neg events for each duration at each level
   !     SPOS   - length of positive events for each duration at each level
   !     SNEG   - length of negative events for each duration at each level
   !     SQPOS  - stand dev of len of pos events for each dur at each level
   !     SQNEG  - stand dev of len of neg events for each dur at each level
   !     NUM    - number of valid values
   !     SUM    - sum of valid values
   !     SUMSQ  - sum of valid values squared
   !     MEAN   - mean of valid values
   !     MAX    - maximum valid value
   !     MINIM  - minimum valid value
   !     SESFG  - season flag
   !     LCLEV  - lethal concentration levels
   !     LCTIML - amount of time in lethal events at each level
   !     LCTSCT - amount of time in potential lethal event
   !     LCTSTO - amount of time spent in lethal events

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dife, difs, difx, i, j, yr

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL tdifx

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   yr = Datim(1)

   !     initialize pointers and counters
   Laspos = 1
   Lasneg = M
   Lgtnw1(1) = 0
   DO j = 1, Mxlev
      Lgtpos(j) = 0
      Lgtneg(j) = 0
   END DO

   DO i = 1, Mxdur
      Frqnw(i) = 0.0
      Snw(i) = 0.0
      Sqnw(i) = 0.0
   END DO

   DO j = 1, Mxlev
      DO i = 1, Mxdur
         Frqpos(i, j) = 0.0
         Frqneg(i, j) = 0.0
         Spos(i, j) = 0.0
         Sneg(i, j) = 0.0
         Sqpos(i, j) = 0.0
         Sqneg(i, j) = 0.0
      END DO
   END DO

   !     initialize statistical data
   Num = 0
   Sum = 0.0
   Sumsq = 0.0
   Mean = 0.0
   Max = Level(1)
   Minim = Level(M)
   !     find out whether or not we are starting in the analysis season
   !     set sesfg to 1 if we are
   CALL tdifx(yr, Datim, difx)

   Sesons(1) = yr
   CALL tdifx(yr, Sesons, difs)
   difs = difs - difx

   Sesone(1) = yr
   CALL tdifx(yr, Sesone, dife)
   dife = dife - difx

   !     WRITE(*,*) DATIM
   !     WRITE(*,*) SESONS
   !     WRITE(*,*) SESONE
   !     WRITE(*,*) DIFX,DIFS,DIFE

   IF (difs == dife) THEN
      !       no seasonal analysis
      Sesfg = 2
   ELSE
      Sesfg = 0
      IF (difs < 0) THEN
         !         start of season is < than present
         IF (dife < 0 .AND. dife <= difs) Sesfg = 1
         IF (dife >= 0) Sesfg = 1
         !         start of season is >= present
      ELSE IF (dife >= 0 .AND. dife <= difs) THEN
         Sesfg = 1
      END IF

      !       find out whether next encounter with start & end will be
      !       this year or next
      IF (difs < 0) Sesons(1) = yr + 1
      IF (dife < 0) Sesone(1) = yr + 1
   END IF

   IF (Lcnum > 0) THEN
      !       initialize arrays related to lc calc
      DO j = 1, Mxlc
         DO i = 1, Mxdur
            Lclev(i, j) = 1
            Lctiml(i, j) = 0
            Lctsct(i, j) = 0
         END DO
         Lctsto(j) = 0
      END DO
   END IF

END SUBROUTINE durini


SUBROUTINE durdmp(J1, J2, K, Lgth, Ndur, Durat, Freq, S, Sq)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Dump results of duration analysis.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: J1
   INTEGER, INTENT(IN) :: J2
   INTEGER, INTENT(IN) :: K
   INTEGER, INTENT(INOUT), DIMENSION(K) :: Lgth
   INTEGER, INTENT(IN) :: Ndur
   INTEGER, INTENT(IN), DIMENSION(10) :: Durat
   REAL, INTENT(INOUT), DIMENSION(10, K) :: Freq
   REAL, INTENT(INOUT), DIMENSION(10, K) :: S
   REAL, INTENT(INOUT), DIMENSION(10, K) :: Sq

   !  + + + ARGUMENT DEFINITIONS + + +
   !     J1     - first level
   !     J2     - last level
   !     K      - max level
   !     LGTH   - length to process
   !     NDUR   - number of durations
   !     DURAT  - array of duration values
   !     FREQ   - count
   !     S      - sum
   !     SQ     - sum*sum

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, iflg, j, jflg

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   j = J1
   Loop_1_2: DO
      jflg = 1
      IF (j <= J2) THEN
         i = 1
         Loop_2_1: DO
            iflg = 1
            IF ((Durat(i) <= Lgth(j)) .AND. (i <= Ndur)) THEN
               Freq(i, j) = Freq(i, j) + 1
               S(i, j) = S(i, j) + Lgth(j)
               Sq(i, j) = Sq(i, j) + Lgth(j) * Lgth(j)
               i = i + 1
            ELSE
               !             kick out of 20 loop
               iflg = 0
            END IF
            IF (iflg <= 0) THEN
               Lgth(j) = 0
               j = j + 1
               EXIT Loop_2_1
            END IF
         END DO Loop_2_1
      ELSE
         !         kick out of 10 loop
         jflg = 0
      END IF
      IF (jflg <= 0) EXIT Loop_1_2
   END DO Loop_1_2

END SUBROUTINE durdmp


!     4.2(14).2

SUBROUTINE durfin(Mxdur, Mxlc, Ndur, Mxlev, Nlev, M, Punit, Prfg, Num, Snw, Spos, Sneg, Level, &
      & Durat, Title, Delt, Durano, Max, Minim, Lcnum, Lctsto, Datims, Datime, Sesons, &
      & Sesone, Frqnw, Frqpos, Frqneg, Sqnw, Sqpos, Sqneg, Mean, Sum, Sumsq, Mnw, Mpos, &
      & Mneg, Ptnw, Ptpos, Ptneg, Pt1nw, Pt1pos, Pt1neg, Frevnw, Frevps, Frevng)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     compute duration analysis results

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Mxdur
   INTEGER, INTENT(IN) :: Mxlc
   INTEGER, INTENT(IN) :: Ndur
   INTEGER, INTENT(IN) :: Mxlev
   INTEGER, INTENT(IN) :: Nlev
   INTEGER, INTENT(IN) :: M
   INTEGER, INTENT(IN) :: Punit
   INTEGER, INTENT(IN) :: Prfg
   INTEGER, INTENT(IN) :: Num
   REAL, INTENT(IN), DIMENSION(Mxdur) :: Snw
   REAL, INTENT(IN), DIMENSION(Mxdur, Mxlev) :: Spos
   REAL, INTENT(IN), DIMENSION(Mxdur, Mxlev) :: Sneg
   REAL, INTENT(IN), DIMENSION(Mxlev) :: Level
   INTEGER, INTENT(IN), DIMENSION(Mxdur) :: Durat
   INTEGER, INTENT(IN), DIMENSION(10) :: Title
   REAL, INTENT(IN) :: Delt
   INTEGER, INTENT(IN) :: Durano
   REAL, INTENT(IN) :: Max
   REAL, INTENT(IN) :: Minim
   INTEGER, INTENT(IN) :: Lcnum
   INTEGER, INTENT(IN), DIMENSION(Mxlc) :: Lctsto
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Datims
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Datime
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Sesons
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Sesone
   REAL, INTENT(IN), DIMENSION(Mxdur) :: Frqnw
   REAL, INTENT(IN), DIMENSION(Mxdur, Mxlev) :: Frqpos
   REAL, INTENT(IN), DIMENSION(Mxdur, Mxlev) :: Frqneg
   REAL, INTENT(INOUT), DIMENSION(Mxdur) :: Sqnw
   REAL, INTENT(INOUT), DIMENSION(Mxdur, Mxlev) :: Sqpos
   REAL, INTENT(INOUT), DIMENSION(Mxdur, Mxlev) :: Sqneg
   REAL, INTENT(INOUT) :: Mean
   REAL, INTENT(IN) :: Sum
   REAL, INTENT(INOUT) :: Sumsq
   REAL, INTENT(INOUT), DIMENSION(Mxdur) :: Mnw
   REAL, INTENT(INOUT), DIMENSION(Mxdur, Mxlev) :: Mpos
   REAL, INTENT(INOUT), DIMENSION(Mxdur, Mxlev) :: Mneg
   REAL, INTENT(INOUT), DIMENSION(Mxdur) :: Ptnw
   REAL, INTENT(INOUT), DIMENSION(Mxdur, Mxlev) :: Ptpos
   REAL, INTENT(OUT), DIMENSION(Mxdur, Mxlev) :: Ptneg
   REAL, INTENT(INOUT), DIMENSION(Mxdur) :: Pt1nw
   REAL, INTENT(INOUT), DIMENSION(Mxdur, Mxlev) :: Pt1pos
   REAL, INTENT(INOUT), DIMENSION(Mxdur, Mxlev) :: Pt1neg
   REAL, INTENT(INOUT), DIMENSION(Mxdur) :: Frevnw
   REAL, INTENT(INOUT), DIMENSION(Mxdur, Mxlev) :: Frevps
   REAL, INTENT(INOUT), DIMENSION(Mxdur, Mxlev) :: Frevng

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MXDUR  - maximum number of durations allowed
   !     NDUR   - number of durations in use
   !     MXLEV  - maximum number of levels allowed
   !     NLEV   - number of levels in use
   !     M      - number of levels + 2 (low and high buckets)
   !     PUNIT  - print file unit number
   !     PRFG   - print output level
   !     NUM    - number of valid values
   !     SNW    - length of no water events for each duration
   !     SPOS   - length of positive events for each duration at each level
   !     SNEG   - length of negative events for each duration at each level
   !     LEVEL  - values for each level
   !     DURAT  - values for each duration
   !     TITLE  - heading title for output
   !     DELT   - time interval of data in minutes
   !     DURANO - duration id number
   !     MAX    - maximum valid value
   !     MINIM  - minimum valid value
   !     LCNUM  - number of lethal conc curves in use
   !     LCTSTO - amount of time spent in lethal events
   !     DATIMS - starting date/time
   !     DATIME - ending date/time
   !     SESONS - season start date/time
   !     SESONS - season end date/time
   !     FRQNW  - number of no water events for each duration
   !     FRQPOS - number of pos events for each duration at each level
   !     FRQNEG - number of neg events for each duration at each level
   !     SQNW   - stand dev of len of no water events for each duration
   !     SQPOS  - stand dev of len of pos events for each dur at each level
   !     SQNEG  - stand dev of len of neg events for each dur at each level
   !     MEAN   - mean of valid values
   !     SUM    - sum of valid values
   !     SUMSQ  - sum of valid values squared
   !     MNW    - ave len of no water events for each duration
   !     MPOS   - ave len of pos events for each duration for each level
   !     MNEG   - ave len of neg events for each duration for each level
   !     PTNW   - frac of time in no water events for each dur
   !     PTPOS  - frac of time in pos events for each dur for each level
   !     PTNEG  - frac of time in neg events for each dur for each level
   !     PT1NW  - frac time in nw events/frac time in dur1 for each dur
   !     PT1POS - frac time in pos events/frac time in dur1 for each dur & lev
   !     PT1NEG - frac time in neg events/frac time in dur1 for each dur & lev
   !     FREVNW - frac nw events/frac nw events in dur1 for each dur
   !     FREVPS - frac pos events/frac pos events in dur1 for each dur & lev
   !     FREVNG - frac neg events/frac neg events in dur1 for each dur & lev

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j
   REAL :: s

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL durput

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     initialize output tables
   DO i = 1, Mxdur
      Mnw(i) = 0.0
      Ptnw(i) = 0.0
      Pt1nw(i) = 0.0
      Frevnw(i) = 0.0
   END DO

   DO j = 1, Mxlev
      DO i = 1, Mxdur
         Mpos(i, j) = 0.0
         Mneg(i, j) = 0.0
         Ptpos(i, j) = 0.0
         Ptneg(i, j) = 0.0
         Pt1pos(i, j) = 0.0
         Pt1neg(i, j) = 0.0
         Frevps(i, j) = 0.0
         Frevng(i, j) = 0.0
      END DO
   END DO

   !     compute table and summary information
   DO i = 1, Ndur
      j = 2
      Loop_2_1: DO
         IF (Spos(i, 1) > 0.0) Ptpos(i, j) = Spos(i, j) / Spos(i, 1)
         IF (Sneg(i, M) > 0.0) Ptneg(i, j) = Sneg(i, j) / Sneg(i, M)
         IF (Spos(1, j) > 0.0) Pt1pos(i, j) = Spos(i, j) / Spos(1, j)
         IF (Sneg(1, j) > 0.0) Pt1neg(i, j) = Sneg(i, j) / Sneg(1, j)
         IF (Frqpos(i, j) > 0.0) THEN
            s = Sqpos(i, j) - (Spos(i, j)**2 / Frqpos(i, j))
            IF (s >= 0.0) THEN
               Sqpos(i, j) = sqrt(s / Frqpos(i, j))
            ELSE
               IF (Punit/=0) THEN
                  WRITE(Punit, 99001) Sqpos(i, j), Spos(i, j), Frqpos(i, j), i, j
                  99001 FORMAT(" ", 80("*"), //, " REPORT TO", " EPA", /, " DEBUG,DUR", 3G12.5, 2I5&
                        , /)
               END IF
               Sqpos(i, j) = 1.0E30
            END IF
            Mpos(i, j) = Spos(i, j) / Frqpos(i, j)
         END IF
         IF (Frqpos(1, j) > 0.0) Frevps(i, j) = Frqpos(i, j) / Frqpos(1, j)

         IF (Frqneg(i, j) > 0.0) THEN
            s = Sqneg(i, j) - (Sneg(i, j)**2 / Frqneg(i, j))
            Mneg(i, j) = Sneg(i, j) / Frqneg(i, j)
            IF (s >= 0.0) THEN
               Sqneg(i, j) = sqrt(s / Frqneg(i, j))
            ELSE
               Sqneg(i, j) = 1.0E30
            END IF
         END IF

         IF (Frqneg(1, j) > 0.0) Frevng(i, j) = Frqneg(i, j) / Frqneg(1, j)

         j = j + 1
         IF (j > Nlev + 1) THEN

            IF (Spos(1, 1) > 0.0) Ptnw(i) = Snw(i) / Spos(1, 1)
            IF (Snw(1) > 0.0) Pt1nw(i) = Snw(i) / Snw(1)
            IF (Frqnw(i) > 0.0) THEN
               s = Sqnw(i) - (Snw(i)**2 / Frqnw(i))
               Mnw(i) = Snw(i) / Frqnw(i)
               IF (s >= 0.0) THEN
                  Sqnw(i) = sqrt(s / Frqnw(i))
               ELSE
                  Sqnw(i) = 1.0E30
               END IF
            END IF
            IF (Frqnw(1) > 0.0) Frevnw(i) = Frqnw(i) / Frqnw(1)
            EXIT Loop_2_1
         END IF
      END DO Loop_2_1
   END DO

   IF (Num > 0) THEN
      s = Sumsq - (Sum * Sum / Num)
      Mean = Sum / Num
      IF (s >= 0.0) THEN
         Sumsq = sqrt(s / Num)
      ELSE
         Sumsq = 1.0E30
      END IF
   END IF

   !       output final results to file
   IF (Punit > 0) CALL durput(Mxdur, Mxlc, Ndur, Mxlev, Nlev, Durano, Title, Punit, Prfg, Level, &
         & Durat, Delt, Num, Max, Minim, Mean, Sumsq, Lcnum, Lctsto, Ptpos, &
         & Ptneg, Ptnw, Pt1pos, Pt1neg, Pt1nw, Spos, Sneg, Snw, Frqpos, Frqneg, &
         & Frqnw, Mpos, Mneg, Mnw, Sqpos, Sqneg, Sqnw, Frevps, Frevng, Frevnw, &
         & Datims, Datime, Sesons, Sesone)

END SUBROUTINE durfin


SUBROUTINE durput(Mxdur, Mxlc, Ndur, Mxlev, Nlev, Durano, Title, Punit, Prfg, Level, Durat, Delt, &
      & Num, Max, Minim, Mean, Sumsq, Lcnum, Lctsto, Ptpos, Ptneg, Ptnw, Pt1pos, Pt1neg, &
      & Pt1nw, Spos, Sneg, Snw, Frqpos, Frqneg, Frqnw, Mpos, Mneg, Mnw, Sqpos, Sqneg, &
      & Sqnw, Frevps, Frevng, Frevnw, Datims, Datime, Sesons, Sesone)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     output duration analysis results

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Mxdur
   INTEGER, INTENT(IN) :: Mxlc
   INTEGER, INTENT(IN) :: Ndur
   INTEGER, INTENT(IN) :: Mxlev
   INTEGER, INTENT(IN) :: Nlev
   INTEGER, INTENT(IN) :: Durano
   INTEGER, INTENT(IN), DIMENSION(10) :: Title
   INTEGER, INTENT(IN) :: Punit
   INTEGER, INTENT(IN) :: Prfg
   REAL, INTENT(IN), DIMENSION(Mxlev) :: Level
   INTEGER, INTENT(IN), DIMENSION(Mxdur) :: Durat
   REAL, INTENT(IN) :: Delt
   INTEGER, INTENT(IN) :: Num
   REAL, INTENT(IN) :: Max
   REAL, INTENT(IN) :: Minim
   REAL, INTENT(IN) :: Mean
   REAL, INTENT(IN) :: Sumsq
   INTEGER, INTENT(IN) :: Lcnum
   INTEGER, INTENT(IN), DIMENSION(Mxlc) :: Lctsto
   REAL, INTENT(IN), DIMENSION(Mxdur, Mxlev) :: Ptpos
   REAL, INTENT(IN), DIMENSION(Mxdur, Mxlev) :: Ptneg
   REAL, INTENT(IN), DIMENSION(Mxdur) :: Ptnw
   REAL, INTENT(IN), DIMENSION(Mxdur, Mxlev) :: Pt1pos
   REAL, INTENT(IN), DIMENSION(Mxdur, Mxlev) :: Pt1neg
   REAL, INTENT(IN), DIMENSION(Mxdur) :: Pt1nw
   REAL, INTENT(IN), DIMENSION(Mxdur, Mxlev) :: Spos
   REAL, INTENT(IN), DIMENSION(Mxdur, Mxlev) :: Sneg
   REAL, INTENT(IN), DIMENSION(Mxdur) :: Snw
   REAL, INTENT(IN), DIMENSION(Mxdur, Mxlev) :: Frqpos
   REAL, INTENT(IN), DIMENSION(Mxdur, Mxlev) :: Frqneg
   REAL, INTENT(IN), DIMENSION(Mxdur) :: Frqnw
   REAL, INTENT(IN), DIMENSION(Mxdur, Mxlev) :: Mpos
   REAL, INTENT(IN), DIMENSION(Mxdur, Mxlev) :: Mneg
   REAL, INTENT(IN), DIMENSION(Mxdur) :: Mnw
   REAL, INTENT(IN), DIMENSION(Mxdur, Mxlev) :: Sqpos
   REAL, INTENT(IN), DIMENSION(Mxdur, Mxlev) :: Sqneg
   REAL, INTENT(IN), DIMENSION(Mxdur) :: Sqnw
   REAL, INTENT(IN), DIMENSION(Mxdur, Mxlev) :: Frevps
   REAL, INTENT(IN), DIMENSION(Mxdur, Mxlev) :: Frevng
   REAL, INTENT(IN), DIMENSION(Mxdur) :: Frevnw
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Datims
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Datime
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Sesons
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Sesone

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MXDUR  - maximum number of durations allowed
   !     NDUR   - number of durations in use
   !     MXLEV  - maximum number of levels allowed
   !     NLEV   - number of levels in use
   !     DURANO - duration id number
   !     TITLE  - heading title for output
   !     PUNIT  - print file unit number
   !     PRFG   - print output level
   !     LEVEL  - values for each level
   !     DURAT  - values for each duration
   !     DELT   - time interval of data in minutes
   !     NUM    - number of valid values
   !     MAX    - maximum valid value
   !     MINIM  - minimum valid value
   !     MEAN   - mean of valid values
   !     SUMSQ  - sum of valid values squared
   !     LCNUM  - number of lethal conc curves in use
   !     LCTSTO - amount of time spent in lethal events
   !     PTPOS  - frac of time in pos events for each dur for each level
   !     PTNEG  - frac of time in neg events for each dur for each level
   !     PTNW   - frac of time in no water events for each dur
   !     PT1POS - frac time in pos events/frac time in dur1 for each dur & lev
   !     PT1NEG - frac time in neg events/frac time in dur1 for each dur & lev
   !     PT1NW  - frac time in nw events/frac time in dur1 for each dur
   !     SPOS   - length of positive events for each duration at each level
   !     SNEG   - length of negative events for each duration at each level
   !     SNW    - length of no water events for each duration
   !     FRQPOS - number of pos events for each duration at each level
   !     FRQNEG - number of neg events for each duration at each level
   !     FRQNW  - number of no water events for each duration
   !     MPOS   - ave len of pos events for each duration for each level
   !     MNEG   - ave len of neg events for each duration for each level
   !     MNW    - ave len of no water events for each duration
   !     SQPOS  - stand dev of len of pos events for each dur at each level
   !     SQNEG  - stand dev of len of neg events for each dur at each level
   !     SQNW   - stand dev of len of no water events for each duration
   !     FREVPS - frac pos events/frac pos events in dur1 for each dur & lev
   !     FREVNG - frac neg events/frac neg events in dur1 for each dur & lev
   !     FREVNW - frac nw events/frac nw events in dur1 for each dur
   !     DATIMS - starting date/time
   !     DATIME - ending date/time
   !     SESONS - season start date/time
   !     SESONS - season end date/time

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: dum
   INTEGER :: i, pid

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL durout, exdate

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     convert dates and times to external format
   CALL exdate(Datims, Datims)
   CALL exdate(Datime, Datime)
   WRITE(Punit, 99001) Durano

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT("1", ///, " Duration analysis operation no. ", i5)
   WRITE(Punit, 99002) Title
   99002 FORMAT(/, " ", 10A4)
   WRITE(Punit, 99003) Datims, Datime
   99003 FORMAT(/, " Start date: ", i4, 2("/", i2), i3, ":", i2, "  End date: ", i4, 2("/", i2), i3&
         , &
         &":", i2)
   CALL exdate(Sesons, Sesons)
   CALL exdate(Sesone, Sesone)
   WRITE(Punit, 99004)(Sesons(i), i = 2, 5), (Sesone(i), i = 2, 5)
   99004 FORMAT(/, " Analysis season starts: ", i2, "/", i2, 1X, i2, ":", i2, "  Ends: ", i2, &
         "/", &
         & i2, 1X, i2, ":", i2)

   !     output tables (always basic)
   pid = 1
   CALL durout(Punit, Mxlev, Nlev, Level, Mxdur, Ndur, Durat, Ptpos, Ptneg, Ptnw, pid)
   IF (Prfg >= 2) THEN
      pid = pid + 1
      CALL durout(Punit, Mxlev, Nlev, Level, Mxdur, Ndur, Durat, Pt1pos, Pt1neg, Pt1nw, pid)
      IF (Prfg >= 3) THEN
         pid = pid + 1
         CALL durout(Punit, Mxlev, Nlev, Level, Mxdur, Ndur, Durat, Spos, Sneg, Snw, pid)
         IF (Prfg >= 4) THEN
            pid = pid + 1
            CALL durout(Punit, Mxlev, Nlev, Level, Mxdur, Ndur, Durat, Frqpos, Frqneg, Frqnw, pid)
            IF (Prfg >= 5) THEN
               pid = pid + 1
               CALL durout(Punit, Mxlev, Nlev, Level, Mxdur, Ndur, Durat, Mpos, Mneg, Mnw, pid)
               IF (Prfg >= 6) THEN
                  pid = pid + 1
                  CALL durout(Punit, Mxlev, Nlev, Level, Mxdur, Ndur, Durat, Sqpos, Sqneg, Sqnw, &
                        & pid)
                  IF (Prfg >= 7) THEN
                     pid = pid + 1
                     CALL durout(Punit, Mxlev, Nlev, Level, Mxdur, Ndur, Durat, Frevps, Frevng, &
                           & Frevnw, pid)
                  END IF
               END IF
            END IF
         END IF
      END IF
   END IF

   !     output summary information
   WRITE(Punit, 99005)
   99005 FORMAT("1", ///, "     SUMMARY")
   WRITE(Punit, 99006) Spos(1, 1)
   99006 FORMAT(/, "     TOTAL LENGTH OF DEFINED EVENTS:   ", f10.0, " INTERVALS")
   WRITE(Punit, 99007) Snw(1)
   99007 FORMAT(/, "     TOTAL LENGTH OF UNDEFINED EVENTS: ", f10.0, " INTERVALS")
   !     dum is length of analysis in days here
   dum = Spos(1, 1) * Delt / 1440
   WRITE(Punit, 99008) dum
   99008 FORMAT(/, "     TOTAL LENGTH OF ANALYSIS: ", f10.2, " DAYS")
   WRITE(Punit, 99009) Num
   99009 FORMAT(/, "     SAMPLE SIZE: ", i8)
   WRITE(Punit, 99010) Max
   99010 FORMAT(/, "     SAMPLE MAXIMUM: ", g12.6)
   WRITE(Punit, 99011) Minim
   99011 FORMAT(/, "     SAMPLE MINIMUM: ", g12.6)
   WRITE(Punit, 99012) Mean
   99012 FORMAT(/, "     SAMPLE MEAN: ", g12.6)
   WRITE(Punit, 99013) Sumsq
   99013 FORMAT(/, "     SAMPLE STANDARD DEVIATION: ", g12.6)

   IF (Lcnum > 0) THEN
      !       lethality output
      WRITE(Punit, 99014)
      99014 FORMAT(/, " ", ///, "     LETHAL LEVEL EXCEEDANCE SUMMARY ", //, &
            "     CURVE NUMBER", &
            &"   FRACTION EXCEEDED")
      DO i = 1, Lcnum
         dum = Lctsto(i)
         dum = dum / Num
         WRITE(Punit, 99015) i, dum
         99015 FORMAT(/, "             ", i4, 10X, g12.6)
      END DO
   END IF

END SUBROUTINE durput


SUBROUTINE durout(Punit, Mxlev, Nlev, Level, Mxdur, Ndur, Durat, Pos, Neg, Nw, Pid)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     general output of summary tables

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Punit
   INTEGER, INTENT(IN) :: Mxlev
   INTEGER, INTENT(IN) :: Nlev
   REAL, INTENT(IN), DIMENSION(Mxlev) :: Level
   INTEGER, INTENT(IN) :: Mxdur
   INTEGER, INTENT(IN) :: Ndur
   INTEGER, INTENT(IN), DIMENSION(Mxdur) :: Durat
   REAL, INTENT(IN), DIMENSION(Mxdur, Mxlev) :: Pos
   REAL, INTENT(IN), DIMENSION(Mxdur, Mxlev) :: Neg
   REAL, INTENT(IN), DIMENSION(Mxdur) :: Nw
   INTEGER, INTENT(IN) :: Pid

   !  + + + ARGUMENT DEFINITIONS + + +
   !     PUNIT  - print file unit number
   !     MXLEV  - maximum number of levels allowed
   !     NLEV   - number of levels in use
   !     LEVEL  - values for each level
   !     MXDUR  - maximum number of durations allowed
   !     NDUR   - number of durations in use
   !     DURAT  - values for each duration
   !     POS    - positive excursion array
   !     NEG    - negative excursion array
   !     NW     - no water array
   !     PID    - print table id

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

   IF (Pid == 1) THEN
      WRITE(Punit, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT("1", ///, " FRACTION OF TIME EACH LEVEL EQUALED OR EXCEEDED ", &
            &"WITH DURATION >= THE SPECIFIED DURATIONS", /, &
            &" FRACTION IS RELATIVE TO TOTAL TIME SPAN")
   ELSE IF (Pid == 2) THEN
      WRITE(Punit, 99002)
      99002 FORMAT("1", ///, " FRACTION OF TIME SPENT IN EVENTS AT EACH ", &
            &"LEVEL WITH DURATION >= THE SPECIFIED DURATIONS", /, &
            &" FRACTION IS RELATIVE TO THE TIME SPENT IN ", "EVENTS AT EACH LEVEL")
   ELSE IF (Pid == 3) THEN
      WRITE(Punit, 99003)
      99003 FORMAT("1", ///, " TIME SPENT IN EVENTS AT EACH LEVEL WITH ", &
            &"DURATION >= THE SPECIFIED DURATIONS")
   ELSE IF (Pid == 4) THEN
      WRITE(Punit, 99004)
      99004 FORMAT("1", ///, " NUMBER OF EVENTS AT EACH LEVEL WITH DURATION ", &
            &">= THE SPECIFIED DURATIONS")
   ELSE IF (Pid == 5) THEN
      WRITE(Punit, 99005)
      99005 FORMAT("1", ///, " AVERAGE DURATION OF EVENTS AT EACH LEVEL GIVEN ", &
            &"THAT THE DURATION >= THE SPECIFIED DURATIONS")
   ELSE IF (Pid == 6) THEN
      WRITE(Punit, 99006)
      99006 FORMAT("1", ///, " STANDARD DEVIATION OF DURATION OF EVENTS AT EACH ", &
            &"LEVEL GIVEN THAT THE DURATION >= THE SPECIFIED ", "DURATIONS")
   ELSE IF (Pid == 7) THEN
      WRITE(Punit, 99007)
      99007 FORMAT("1", ///, " FRACTION OF EVENTS WITH DURATION N WITH RESPECT ", &
            &"TO THE TOTAL NUMBER OF EXCURSIONS (DURATION 1)", "FOR EACH LEVEL")
   END IF

   WRITE(Punit, 99008)

   99008 FORMAT(" ", ///, " EVENTS GREATER THAN")
   WRITE(Punit, 99009)
   WRITE(Punit, 99010)(Durat(i), i = 1, Ndur)
   WRITE(Punit, 99011)

   DO j = 1, Nlev
      WRITE(Punit, 99012) Level(j + 1), (Pos(i, j + 1), i = 1, Ndur)
   END DO

   WRITE(Punit, 99013)
   99013 FORMAT(" ", ///, " EVENTS LESS THAN   ")
   WRITE(Punit, 99009)
   WRITE(Punit, 99010)(Durat(i), i = 1, Ndur)
   WRITE(Punit, 99011)

   DO j = 1, Nlev
      WRITE(Punit, 99012) Level(j + 1), (Neg(i, j + 1), i = 1, Ndur)
   END DO

   WRITE(Punit, 99014)
   99014 FORMAT(" ", ///, " UNDEFINED EVENTS (NO WATER)")
   WRITE(Punit, 99009)
   WRITE(Punit, 99010)(Durat(i), i = 1, Ndur)
   WRITE(Punit, 99015)(Nw(i), i = 1, Ndur)
   99015 FORMAT("            ", 10(1X, g10.4))
   99009 FORMAT(/, "                       DURATIONS")
   99010 FORMAT("            ", 10(1X, i10))
   99011 FORMAT(" LEVELS")
   99012 FORMAT(" ", 11(1X, g10.4))

END SUBROUTINE durout

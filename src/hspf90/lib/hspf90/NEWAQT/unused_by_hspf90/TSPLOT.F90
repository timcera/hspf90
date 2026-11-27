!

SUBROUTINE sgplot(Messfl, Wdmsfl, Ndsn, Adsn, Cscenm, Clocnm, Cconnm, Grpmax, Lntyp, Color, &
      & Pattrn, Symbol, Tu, Ts, Sdate, Edate, Dtran, Pltdev, Arhlog)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMAXD.INC'
   INCLUDE 'PBFMAX.INC'
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'PMXWIN.INC'
   INCLUDE 'CPLOTB.INC'
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MXSTRM = 50
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ndsn
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN), DIMENSION(Ndsn) :: Adsn
   CHARACTER(8), INTENT(IN), DIMENSION(Ndsn) :: Cscenm
   CHARACTER(8), INTENT(IN), DIMENSION(Ndsn) :: Clocnm
   CHARACTER(8), INTENT(IN), DIMENSION(Ndsn) :: Cconnm
   INTEGER, INTENT(IN) :: Grpmax
   INTEGER, INTENT(INOUT), DIMENSION(*) :: Lntyp
   INTEGER, INTENT(INOUT), DIMENSION(*) :: Color
   INTEGER, INTENT(INOUT), DIMENSION(*) :: Pattrn
   INTEGER, INTENT(INOUT), DIMENSION(*) :: Symbol
   INTEGER, INTENT(IN) :: Tu
   INTEGER, INTENT(IN) :: Ts
   INTEGER, INTENT(IN), DIMENSION(6) :: Sdate
   INTEGER, INTENT(IN), DIMENSION(6) :: Edate
   INTEGER, INTENT(IN) :: Dtran
   INTEGER, INTENT(IN) :: Pltdev
   INTEGER, INTENT(INOUT), DIMENSION(2) :: Arhlog
   !
   ! Local variable declarations
   !
   REAL :: acoef, bcoef, r0, rsquar, rval
   INTEGER :: act, cmptyp, cntcon, cntloc, cntsen, cnum, cstrm, devcod, devfil, i, i0, i1, i2, &
         & i20, i4, i6, i7, i8, ilen, im1, ipos, iret, isub, ival, jtmp, k, l, len1, len2, &
         & lincnt, lplt, lts, ltu, mapwin, mnltzo, newdt, npts, nvals, nwin, pltcnt, plttyp, &
         & pltwin, prevfg, probfg, qflag, reglin, resp, retcod, sclu, sgrp, storms, strmfg, &
         & tclu, tcol, tdty, tlnt, tpat, tsym, ttyp, twhi, winact
   CHARACTER(80) :: alab, tpxlab, tpylab, xlab, yllab, yrlab
   REAL, DIMENSION(1) :: arpcsc, rstrmp, rtemp
   REAL, DIMENSION(MXSTRM) :: avstv1, avstv2, strmp1, strmp2, trstr1, trstr2
   CHARACTER(7) :: ccolor, cline, cpatrn, csymbl, tmpstr
   CHARACTER(8) :: cdsid, ctran, ctunit
   CHARACTER(20), DIMENSION(MAXD) :: clab
   CHARACTER(1), DIMENSION(20) :: clab1, clab2
   INTEGER, DIMENSION(2) :: cleng, itmp2, sedate, ssdate
   INTEGER, DIMENSION(6, 3, MAXD) :: cval
   CHARACTER(1), DIMENSION(40) :: cval1
   INTEGER, DIMENSION(1, MXSTRM) :: cval2
   INTEGER, DIMENSION(12) :: dtype, which
   INTEGER, DIMENSION(6) :: enddt, start
   INTEGER, DIMENSION(6, MXSTRM) :: enstrm, ival2, ststrm
   INTEGER, DIMENSION(BUFMAX) :: indx
   INTEGER, DIMENSION(1) :: istrmm, pekvol, tlntyp, tsymbl
   INTEGER, EXTERNAL :: lenstr
   REAL, DIMENSION(2) :: ll
   INTEGER, DIMENSION(MAXD) :: lpat, typind
   INTEGER, DIMENSION(3) :: msel, opval
   CHARACTER(8), DIMENSION(1) :: pthnam
   REAL, DIMENSION(4, MXSTRM) :: rval2
   CHARACTER(80), DIMENSION(MAXD) :: tbuf80
   CHARACTER(1), DIMENSION(80, MAXD) :: tbuff
   CHARACTER(20) :: tcla
   CHARACTER(240) :: titl, tptitl
   CHARACTER(1), DIMENSION(7) :: tmpst1
   REAL, DIMENSION(BUFMAX) :: tmpyx
   CHARACTER(1), DIMENSION(240) :: tpttl1
   REAL, DIMENSION(4, MXWIN) :: windim
   INTEGER, DIMENSION(MXWIN) :: wipeit, wtype
   CHARACTER(48) :: wndnam
   EXTERNAL anprgt, chrchr, cmstrm, copyr, cvarar, dtact, dtadd, dtget, dtput, fitlin, getwin, &
         & ggtglv, gpledg, matstm, pdnplt, pltxxx, pmxcnw, pmxtxa, prntxi, prntxt, q1edit, &
         & q1init, q2edit, q2gtco, q2init, q2seti, q2setr, q2stco, qdbrpl, qdfdpl, qdtmpl, &
         & qdxypt, qdxyrg, qgetco, qgeti, qgetop, qgetr, qrescx, qresp, qsetco, qseti, qsetop, &
         & qsetr, sgdate, sglabl, stfrpl, timdif, tsbget, tsbtim, tsbwds, wswloc, zgtret, zipi, &
         & zipr, zmnsst, zstcma, zwnset
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     plot data at requested stations for requested time

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     WDMSFL - Fortran unit number for daily data file
   !     MESSFL - Fortran unit number for message file
   !     NDSN   - Number of datasets to plot
   !     ADSN   - Datasets to plot
   !     CSCENM - Scenario name assoc with data in dataset
   !     CLOCNM - Location name assoc with data in dataset
   !     CCONNM - Constituent name assoc with data in dataset
   !     GRPMAX - Max group size
   !     LNTYP  - line type for plot
   !     COLOR  - color of line on plot
   !     PATTRN - fill pattern for plot
   !     SYMBOL - symbol type for plot
   !     TU     - Default timeunits
   !     TS     - Default timestep
   !     SDATE  - Default start date
   !     EDATE  - Default end date
   !     ARHLOG - arith or log scale
   !     PLTDEV - plotting device
   !     DTRAN  - time series transformation flag

   !     + + + PARAMETERS + + +

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(tbuf80, tbuff), (tmpstr, tmpst1), (tptitl, tpttl1)

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   im1 = -1
   i0 = 0
   i1 = 1
   i2 = 2
   i4 = 4
   i6 = 6
   i7 = 7
   i8 = 8
   i20 = 20
   r0 = 0.0
   devfil = 0
   qflag = 31
   plttyp = 1
   !     get window dimensions
   CALL getwin(MXWIN, wipeit, mapwin, pltwin, wtype, nwin, windim)

   CALL zipi(MAXD, i1, dtype)
   WRITE(99, *) Tu, Ts, Grpmax
   WRITE(99, *) Sdate
   WRITE(99, *) Edate

   arpcsc(1) = 100.0
   !     do routine to make labels for plots
   CALL sglabl(Ndsn, Cscenm, Clocnm, Cconnm, Tu, Dtran, which, typind, cntcon, cntsen, cntloc, &
         & alab, yrlab, yllab, titl, clab, ctran, ctunit)
   !     set default for regression line and no storms
   reglin = 1
   storms = 2
   pekvol(1) = 1
   rstrmp(1) = 99.0
   istrmm(1) = 50

   sclu = 71
   resp = 1

   !       plot option loop
   100 sgrp = 1
   CALL qresp(Messfl, sclu, sgrp, resp)
   SELECT CASE (resp)
   CASE (1)
   CASE (2)

      !         time units and span
      pthnam(1) = "AG"
      tclu = 64
      CALL sgdate(Messfl, tclu, pthnam)
      !         get dates for current active date set in case they changed
      CALL dtact(i)
      CALL dtget(i, act, cdsid, Sdate, Edate, ssdate, sedate, Tu, Ts, Dtran)
      !         update labels for plots
      CALL sglabl(Ndsn, Cscenm, Clocnm, Cconnm, Tu, Dtran, which, typind, cntcon, cntsen, cntloc, &
            & alab, yrlab, yllab, titl, clab, ctran, ctunit)
      GOTO 200
   CASE (3)

      !         plot specs
      sgrp = 31

      DO i = 1, Ndsn
         !           increment curve variables by 1 to account for 'none' option
         Lntyp(i) = Lntyp(i) + 1
         Color(i) = Color(i) + 1
         Pattrn(i) = Pattrn(i) + 1
         Symbol(i) = Symbol(i) + 1
      END DO

      !         make previous available
      i = 4
      CALL zstcma(i, i1)

      cnum = 6
      !         initialize character buffer
      CALL zipi(18 * Ndsn, i0, cval)
      DO i = 1, Ndsn
         tmpstr = "?LINETY"
         CALL ggtglv(i7, Lntyp(i), tmpst1, ilen)
         cline = tmpstr
         tmpstr = "?COLOR"
         CALL ggtglv(i7, Color(i), tmpst1, ilen)
         ccolor = tmpstr
         tmpstr = "?FILL"
         CALL ggtglv(i7, Pattrn(i), tmpst1, ilen)
         cpatrn = tmpstr
         tmpstr = "?SYMBOL"
         CALL ggtglv(i7, Symbol(i), tmpst1, ilen)
         csymbl = tmpstr
         WRITE(tbuf80(i), 99001) clab(i), cline, ccolor, cpatrn, csymbl

         !     + + + OUTPUT FORMATS + + +
         99001 FORMAT(a20, 4A7)
         cval(2, 1, i) = Lntyp(i)
         cval(3, 1, i) = Color(i)
         cval(4, 1, i) = Pattrn(i)
         cval(5, 1, i) = Symbol(i)
         cval(6, 1, i) = which(i)
      END DO
      CALL qrescx(Messfl, sclu, sgrp, i1, i1, cnum, Ndsn, i1, ival, rval, cval, tbuff)
      !         how did user exit
      CALL zgtret(i)
      IF (i == 1) THEN
         !           with accept
         DO i = 1, Ndsn
            Lntyp(i) = cval(2, 1, i)
            Color(i) = cval(3, 1, i)
            Pattrn(i) = cval(4, 1, i)
            Symbol(i) = cval(5, 1, i)
            which(i) = cval(6, 1, i)
            IF (which(i) == 3) THEN
               alab = Cconnm(i)
            ELSE IF (which(i) == 2) THEN
               yrlab = Cconnm(i)
            END IF
         END DO
      END IF

      DO i = 1, Ndsn
         !           decrement curve variables by 1 to account for 'none' option
         Lntyp(i) = Lntyp(i) - 1
         Color(i) = Color(i) - 1
         Pattrn(i) = Pattrn(i) - 1
         Symbol(i) = Symbol(i) - 1
      END DO

      !         make previous unavailable
      i = 4
      CALL zstcma(i, i0)
      GOTO 200
   CASE (4)

      !         set current window
      !         what type computer
      CALL anprgt(i1, cmptyp)
      !         do window screen
      pthnam(1) = "AG"
      IF (cmptyp/=1) THEN
         !           not a pc, go ahead
         CALL wswloc(Messfl, pthnam)
         !           get current map window specs
         CALL getwin(MXWIN, wipeit, mapwin, pltwin, wtype, nwin, windim)
      ELSE
         !           pc, multiple windows not supported
         !           set prefix to window names
         wndnam = "Windows (AGW)"
         CALL zwnset(wndnam)
         sgrp = 57
         CALL prntxt(Messfl, sclu, sgrp)
      END IF
      GOTO 200
   CASE (5)

      !         edit axis type and scale for plot
      !         make previous command available
      CALL zstcma(i4, i1)
      sgrp = 61
      CALL q1init(Messfl, sclu, sgrp)
      !         percent scale
      CALL qsetr(i1, arpcsc)
      !         axis type
      msel(1) = 1
      msel(2) = 1
      opval(1) = Arhlog(1)
      opval(2) = Arhlog(2)
      CALL qsetop(i2, i2, msel, msel, opval)
      !         let user make changes
      CALL q1edit(iret)
      IF (iret == 1) THEN
         !           get users changes
         CALL qgetr(i1, arpcsc)
         CALL qgetop(i2, opval)
         Arhlog(1) = opval(1)
         Arhlog(2) = opval(2)
         !           WRITE(99,*) 'edit ARHLOG,ARPCSC:',ARPCSC(1),ARHLOG(1)
      END IF
      !         turn off previous command
      CALL zstcma(i4, i0)
      GOTO 200
   CASE (6)
      DO

         !         which type of plot?
         sgrp = 71
         prevfg = 0
         !           make previous command available
         CALL zstcma(i4, i1)
         ival = plttyp
         CALL qresp(Messfl, sclu, sgrp, ival)
         !           turn off previous command
         CALL zstcma(i4, i0)
         CALL zgtret(iret)
         IF (iret == 1) THEN
            !             user wants to continue
            plttyp = ival
            IF (plttyp == 7) THEN
               !               need to do screen to see if regression line wanted
               !               storm or specified time units, peaks or volumes
               !               make previous command available
               CALL zstcma(i4, i1)
               sgrp = 72
               CALL q1init(Messfl, sclu, sgrp)
               !               regression line?
               msel(1) = 1
               msel(2) = 1
               opval(1) = reglin
               opval(2) = storms
               CALL qsetop(i2, i2, msel, msel, opval)
               CALL qsetr(i1, rstrmp)
               CALL qseti(i1, istrmm)
               CALL qsetco(i1, pekvol)
               !               let user make changes
               CALL q1edit(iret)
               IF (iret == 1) THEN
                  !                 get users changes
                  CALL qgetop(i2, opval)
                  reglin = opval(1)
                  storms = opval(2)
                  CALL qgetr(i1, rstrmp)
                  CALL qgeti(i1, istrmm)
                  CALL qgetco(i1, pekvol)
               ELSE IF (iret == 2) THEN
                  !                 user wants previous
                  prevfg = 1
               END IF
               !               turn off previous command
               CALL zstcma(i4, i0)
            END IF
         END IF
         IF (prevfg/=1) GOTO 200
      END DO
   CASE (7)

      !         produce the plot
      IF (wipeit(pltwin) == 1 .AND. Pltdev == 1) THEN
         !           window size has been modified, window needs to disappear
         CALL pdnplt(pltwin, i1, i0)
         wipeit(pltwin) = 0
      END IF
      !         device details
      CALL pltxxx(Pltdev, pltwin, windim(1, pltwin), devfil, devcod, cmptyp, winact, pltcnt)
      !         retrieving data message
      sgrp = 40
      CALL pmxcnw(Messfl, sclu, sgrp, i1, i1, i1, lincnt)
      IF (plttyp/=5) THEN
         !           want timeseries or xy plot, continue
         lts = Ts
         ltu = Tu
      ELSE
         !           want flow/duration plot, how many points?
         ltu = 4
         lts = 1
      END IF
      !         how many points
      WRITE(99, *) "pl start:", Sdate, ltu, lts
      WRITE(99, *) "     end:", Edate
      CALL timdif(Sdate, Edate, ltu, lts, npts)
      WRITE(99, *) "    npts:", npts
      !         set time unit parameters for plotting
      CALL tsbtim(ltu, lts, Dtran, qflag)
      IF (npts <= 0) THEN
         !           no points to plot, tell user
         sgrp = 47
         CALL prntxt(Messfl, sclu, sgrp)
         retcod = 1
      ELSE
         !           we have some points, continue
         DO k = 1, Ndsn
            !             get data
            jtmp = (k - 1) * npts + 1
            IF (jtmp + npts > BUFMAX) THEN
               !               oops,will blow out buffer
               WRITE(99, *) "too many points to plot"
               sgrp = 46
               CALL prntxt(Messfl, sclu, sgrp)
               retcod = 1
            ELSE
               !               get data for plot
               !               WRITE(99,*) 'b4g data:',I,K,JTMP,ADSN(K)
               !               WRITE(99,*) '         ',YX(JTMP),YX(JTMP+NPTS-1)
               !               WRITE(99,*) '         ',SDATE
               !               CALL WDTGET (WDMSFL,ADSN(K),LTS,SDATE,
               !    I                       NPTS,DTRAN,QFLAG,LTU,
               !    O                       YX(JTMP),RETCOD)
               !               WRITE(99,*) 'aft data:',RETCOD
               !               WRITE(99,*) '         ',YX(JTMP),YX(JTMP+NPTS-1)
               CALL tsbwds(Wdmsfl, Adsn(k))
               CALL tsbget(Sdate, npts, YX(jtmp), retcod)
               IF (retcod < 0) THEN
                  !                 could not retrieve data
                  sgrp = 41
                  CALL prntxi(Messfl, sclu, sgrp, Adsn(k))
                  retcod = 1
               END IF
            END IF
         END DO
      END IF

      IF (retcod == 0) THEN
         !           continue with plot, set title
         !           set legend location upper left
         ll(1) = -1.0
         ll(2) = -1.0
         CALL gpledg(ll)
         IF (Pltdev > 1) THEN
            sgrp = 45
            CALL pmxcnw(Messfl, sclu, sgrp, i1, i1, i1, lincnt)
         END IF
         IF (plttyp == 1) THEN
            !             do standard timeseries plot
            mnltzo = 0
            CALL qdtmpl(winact, Arhlog, mnltzo, arpcsc, Ndsn, which, npts, MAXD, BUFMAX, YX, &
                  & Sdate, lts, ltu, dtype, typind, Lntyp, Color, Pattrn, Symbol, clab, yllab, &
                  & yrlab, alab, titl, cmptyp)
         ELSE IF (plttyp == 2) THEN
            !             do residual timeseries plot
            IF (Ndsn > 1) THEN
               !               need 2 data sets for this type of plot
               mnltzo = 3
               !               data needs to be calculated
               DO k = 1, npts
                  tmpyx(k) = YX(k + npts) - YX(k)
               END DO
               !               build title for this plot
               CALL cvarar(i20, clab(1), i20, clab1)
               CALL cvarar(i20, clab(2), i20, clab2)
               len1 = lenstr(i20, clab1)
               len2 = lenstr(i20, clab2)
               tptitl = "Residual Time Series Plot ("
               ipos = 28
               CALL chrchr(len2, clab2, tpttl1(ipos))
               ipos = ipos + len2 + 1
               tpttl1(ipos) = "-"
               ipos = ipos + 2
               CALL chrchr(len1, clab1, tpttl1(ipos))
               ipos = ipos + len1
               tpttl1(ipos) = ")"
               ipos = ipos + 2
               !               add tu, dtran
               tpttl1(ipos) = "f"
               ipos = ipos + 1
               tpttl1(ipos) = "o"
               ipos = ipos + 1
               tpttl1(ipos) = "r"
               ipos = ipos + 2
               CALL cvarar(i8, ctran, i8, tpttl1(ipos))
               ipos = ipos + 9
               CALL cvarar(i8, ctunit, i8, tpttl1(ipos))
               ipos = ipos + 9
               IF (cntsen == 1) THEN
                  !                 locn and con vary, add scen to title
                  CALL cvarar(i8, Cscenm(1), i8, tpttl1(ipos))
                  ipos = ipos + 9
               END IF
               IF (cntcon == 1) THEN
                  !                 scen and loc vary, add constit to title
                  CALL cvarar(i8, Cconnm(1), i8, tpttl1(ipos))
                  ipos = ipos + 9
               END IF
               IF (cntloc == 1) THEN
                  !                 scen and con vary, add location to title
                  tpttl1(ipos) = "a"
                  ipos = ipos + 1
                  tpttl1(ipos) = "t"
                  ipos = ipos + 2
                  CALL cvarar(i8, Clocnm(1), i8, tpttl1(ipos))
                  ipos = ipos + 9
               END IF
               !               don't allow fills or less than 100 percent of scale
               CALL zipi(MAXD, i0, lpat)
               rtemp(1) = 100.0
               CALL qdtmpl(winact, Arhlog, mnltzo, rtemp, i1, which, npts, MAXD, BUFMAX, tmpyx, &
                     & Sdate, lts, ltu, dtype, typind, Lntyp, Color, lpat, Symbol, clab, &
                     & yllab, yrlab, alab, tptitl, cmptyp)
            ELSE
               !               tell user not enough data sets
               sgrp = 50
               CALL prntxt(Messfl, sclu, sgrp)
            END IF
         ELSE IF (plttyp == 3) THEN
            !             do cumulative differences timeseries plot
            IF (Ndsn > 1) THEN
               !               need 2 data sets for this type of plot
               mnltzo = 3
               !               data needs to be calculated
               tmpyx(1) = YX(1 + npts) - YX(1)
               DO k = 2, npts
                  tmpyx(k) = (YX(k + npts) - YX(k)) + tmpyx(k - 1)
               END DO
               !               build title for this plot
               CALL cvarar(i20, clab(1), i20, clab1)
               CALL cvarar(i20, clab(2), i20, clab2)
               len1 = lenstr(i20, clab1)
               len2 = lenstr(i20, clab2)
               tptitl = "Cumulative Differences Time Series Plot ("
               ipos = 42
               CALL chrchr(len2, clab2, tpttl1(ipos))
               ipos = ipos + len2 + 1
               tpttl1(ipos) = "-"
               ipos = ipos + 2
               CALL chrchr(len1, clab1, tpttl1(ipos))
               ipos = ipos + len1
               tpttl1(ipos) = ")"
               ipos = ipos + 1
               tpttl1(ipos) = "&"
               ipos = ipos + 2
               !               add tu, dtran
               tpttl1(ipos) = "f"
               ipos = ipos + 1
               tpttl1(ipos) = "o"
               ipos = ipos + 1
               tpttl1(ipos) = "r"
               ipos = ipos + 2
               CALL cvarar(i8, ctran, i8, tpttl1(ipos))
               ipos = ipos + 9
               CALL cvarar(i8, ctunit, i8, tpttl1(ipos))
               ipos = ipos + 9
               IF (cntsen == 1) THEN
                  !                 locn and con vary, add scen to title
                  CALL cvarar(i8, Cscenm(1), i8, tpttl1(ipos))
                  ipos = ipos + 9
               END IF
               IF (cntcon == 1) THEN
                  !                 scen and loc vary, add constit to title
                  CALL cvarar(i8, Cconnm(1), i8, tpttl1(ipos))
                  ipos = ipos + 9
               END IF
               IF (cntloc == 1) THEN
                  !                 scen and con vary, add location to title
                  tpttl1(ipos) = "a"
                  ipos = ipos + 1
                  tpttl1(ipos) = "t"
                  ipos = ipos + 2
                  CALL cvarar(i8, Clocnm(1), i8, tpttl1(ipos))
                  ipos = ipos + 9
               END IF
               !               don't allow fills
               CALL zipi(MAXD, i0, lpat)
               rtemp(1) = 100.0
               CALL qdtmpl(winact, Arhlog, mnltzo, rtemp, i1, which, npts, MAXD, BUFMAX, tmpyx, &
                     & Sdate, lts, ltu, dtype, typind, Lntyp, Color, lpat, Symbol, clab, &
                     & yllab, yrlab, alab, tptitl, cmptyp)
            ELSE
               !               tell user not enough data sets
               sgrp = 52
               CALL prntxt(Messfl, sclu, sgrp)
            END IF
         ELSE IF (plttyp == 4) THEN
            !             do bar chart timeseries plot
            mnltzo = 0
            !             force arithmetic
            itmp2(1) = 1
            itmp2(2) = 1
            !             initialize temp buffer
            CALL zipr(BUFMAX, r0, tmpyx)
            !             data needs to be arranged in buffer with spacing
            probfg = 0
            DO l = 1, Ndsn
               DO k = 1, npts
                  isub = l + ((k - 1) * (Ndsn + 1)) + (npts * (Ndsn + 1) * (l - 1))
                  IF (isub <= BUFMAX) THEN
                     !                   room to add to buffer
                     tmpyx(isub) = YX(k + ((l - 1) * npts))
                  ELSE
                     !                   problem, too many points
                     probfg = 1
                  END IF
               END DO
            END DO
            npts = (Ndsn + 1) * npts
            IF (probfg == 1) THEN
               !               tell user too many points
               sgrp = 53
               CALL prntxt(Messfl, sclu, sgrp)
            END IF
            !             set specs for blank 'spacing' data set
            !             save current user's specs for this set
            ttyp = typind(Ndsn + 1)
            tsym = Symbol(Ndsn + 1)
            tlnt = Lntyp(Ndsn + 1)
            tcol = Color(Ndsn + 1)
            tpat = Pattrn(Ndsn + 1)
            twhi = which(Ndsn + 1)
            tdty = dtype(Ndsn + 1)
            tcla = clab(Ndsn + 1)
            !             now set spacing data set specs
            typind(Ndsn + 1) = Ndsn + 1
            Symbol(Ndsn + 1) = 0
            Lntyp(Ndsn + 1) = 1
            Color(Ndsn + 1) = 1
            Pattrn(Ndsn + 1) = 0
            which(Ndsn + 1) = 1
            dtype(Ndsn + 1) = 1
            clab(Ndsn + 1) = " "
            !             do plot
            CALL qdbrpl(winact, itmp2, mnltzo, arpcsc, Ndsn + 1, which, npts, MAXD, BUFMAX, tmpyx, &
                  & Sdate, lts, ltu, dtype, typind, Lntyp, Color, Pattrn, Symbol, clab, yllab, &
                  & yrlab, alab, titl, cmptyp)
            !             put current user's specs back for this set
            typind(Ndsn + 1) = ttyp
            Symbol(Ndsn + 1) = tsym
            Lntyp(Ndsn + 1) = tlnt
            Color(Ndsn + 1) = tcol
            Pattrn(Ndsn + 1) = tpat
            which(Ndsn + 1) = twhi
            dtype(Ndsn + 1) = tdty
            clab(Ndsn + 1) = tcla
         ELSE IF (plttyp == 5) THEN
            !             do flow/duration plot
            xlab = "Percent chance flow exceeded"
            lplt = 8
            CALL qdfdpl(lplt, i2, winact, npts, BUFMAX, MAXD, Ndsn, typind, Color, Lntyp, clab, &
                  & xlab, yllab, yrlab, titl, i1, devcod, cmptyp, YX)
         ELSE IF (plttyp == 6) THEN
            !             do difference xy plot
            IF (Ndsn > 1) THEN
               !               need 2 data sets for this type of plot
               !               data needs to be calculated
               DO k = 1, npts
                  !                 calculate sim - measured
                  tmpyx(k) = YX(k + npts) - YX(k)
               END DO
               DO k = 1, npts
                  !                 fill in measured
                  tmpyx(k + npts) = YX(k)
               END DO
               !               build title for this plot
               CALL cvarar(i20, clab(1), i20, clab1)
               CALL cvarar(i20, clab(2), i20, clab2)
               len1 = lenstr(i20, clab1)
               len2 = lenstr(i20, clab2)
               tptitl = "Difference Plot ("
               ipos = 18
               CALL chrchr(len2, clab2, tpttl1(ipos))
               ipos = ipos + len2 + 1
               tpttl1(ipos) = "-"
               ipos = ipos + 2
               CALL chrchr(len1, clab1, tpttl1(ipos))
               ipos = ipos + len1 + 1
               tpttl1(ipos) = "v"
               ipos = ipos + 1
               tpttl1(ipos) = "s"
               ipos = ipos + 1
               tpttl1(ipos) = "."
               ipos = ipos + 2
               CALL chrchr(len1, clab1, tpttl1(ipos))
               ipos = ipos + len1
               tpttl1(ipos) = ")"
               ipos = ipos + 1
               tpttl1(ipos) = "&"
               ipos = ipos + 2
               !               add tu, dtran
               tpttl1(ipos) = "f"
               ipos = ipos + 1
               tpttl1(ipos) = "o"
               ipos = ipos + 1
               tpttl1(ipos) = "r"
               ipos = ipos + 2
               CALL cvarar(i8, ctran, i8, tpttl1(ipos))
               ipos = ipos + 9
               CALL cvarar(i8, ctunit, i8, tpttl1(ipos))
               ipos = ipos + 9
               IF (cntsen == 1) THEN
                  !                 locn and con vary, add scen to title
                  CALL cvarar(i8, Cscenm(1), i8, tpttl1(ipos))
                  ipos = ipos + 9
               END IF
               IF (cntcon == 1) THEN
                  !                 scen and loc vary, add constit to title
                  CALL cvarar(i8, Cconnm(1), i8, tpttl1(ipos))
                  ipos = ipos + 9
               END IF
               IF (cntloc == 1) THEN
                  !                 scen and con vary, add location to title
                  tpttl1(ipos) = "a"
                  ipos = ipos + 1
                  tpttl1(ipos) = "t"
                  ipos = ipos + 2
                  CALL cvarar(i8, Clocnm(1), i8, tpttl1(ipos))
                  ipos = ipos + 9
               END IF
               lplt = 1
               tpylab = "DIFFERENCE"
               tpxlab = clab(1)
               itmp2(1) = 1
               itmp2(2) = 1
               tsymbl(1) = Symbol(1)
               tlntyp(1) = 0
               !                 need a symbol, default to one
               IF (Symbol(1) == 0) tsymbl(1) = 1
               CALL qdxypt(lplt, itmp2, winact, npts, i2, BUFMAX, tmpyx, clab, tpxlab, tpylab, &
                     & yrlab, tptitl, i1, devcod, tsymbl, Color, tlntyp, cmptyp)
            ELSE
               !               tell user not enough data sets
               sgrp = 54
               CALL prntxt(Messfl, sclu, sgrp)
            END IF
         ELSE IF (plttyp == 7) THEN
            !             do xy plot
            IF (Ndsn < 2) THEN
               !               tell user not enough data sets
               sgrp = 54
               CALL prntxt(Messfl, sclu, sgrp)
            ELSE
               !               have 2 data sets for this type of plot
               !               build title for this plot
               CALL cvarar(i20, clab(1), i20, clab1)
               CALL cvarar(i20, clab(2), i20, clab2)
               len1 = lenstr(i20, clab1)
               len2 = lenstr(i20, clab2)
               IF (pekvol(1) == 1 .AND. storms == 1) THEN
                  !                 do title for storm peaks plot
                  tptitl = "Storm Peaks Plot ("
                  ipos = 19
               ELSE IF (pekvol(1) == 2 .AND. storms == 1) THEN
                  tptitl = "Storm Volume Plot ("
                  ipos = 20
               ELSE IF (storms == 2) THEN
                  tptitl = "XY Plot ("
                  ipos = 10
               END IF
               CALL chrchr(len1, clab1, tpttl1(ipos))
               ipos = ipos + len1 + 1
               tpttl1(ipos) = "v"
               ipos = ipos + 1
               tpttl1(ipos) = "s"
               ipos = ipos + 1
               tpttl1(ipos) = "."
               ipos = ipos + 2
               CALL chrchr(len2, clab2, tpttl1(ipos))
               ipos = ipos + len2
               tpttl1(ipos) = ")"
               ipos = ipos + 1
               tpttl1(ipos) = "&"
               ipos = ipos + 2
               !               add tu, dtran
               tpttl1(ipos) = "f"
               ipos = ipos + 1
               tpttl1(ipos) = "o"
               ipos = ipos + 1
               tpttl1(ipos) = "r"
               ipos = ipos + 2
               CALL cvarar(i8, ctran, i8, tpttl1(ipos))
               ipos = ipos + 9
               CALL cvarar(i8, ctunit, i8, tpttl1(ipos))
               ipos = ipos + 9
               IF (cntsen == 1) THEN
                  !                 locn and con vary, add scen to title
                  CALL cvarar(i8, Cscenm(1), i8, tpttl1(ipos))
                  ipos = ipos + 9
               END IF
               IF (cntcon == 1) THEN
                  !                 scen and loc vary, add constit to title
                  CALL cvarar(i8, Cconnm(1), i8, tpttl1(ipos))
                  ipos = ipos + 9
               END IF
               IF (cntloc == 1) THEN
                  !                 scen and con vary, add location to title
                  tpttl1(ipos) = "a"
                  ipos = ipos + 1
                  tpttl1(ipos) = "t"
                  ipos = ipos + 2
                  CALL cvarar(i8, Clocnm(1), i8, tpttl1(ipos))
                  ipos = ipos + 9
               END IF
               strmfg = 0
               IF (storms == 1) THEN
                  !                 user wants storm plot, begin to find them
                  CALL timdif(Sdate, Edate, Tu, Ts, nvals)
                  !                 must have at least 100 points to find 1 percent of points
                  IF (nvals < 100) THEN
                     !                   not enough points to search, tell user
                     sgrp = 56
                     CALL prntxt(Messfl, sclu, sgrp)
                     strmfg = 2
                  ELSE
                     !                   enough values, continue
                     strmfg = 1
                     !                   find storms for first data set
                     CALL cmstrm(Sdate, Edate, istrmm(1), istrmm(1), rstrmp(1), BUFMAX, YX, Ts, &
                           & Tu, nvals, indx, cstrm, ststrm, enstrm, trstr1, strmp1, avstv1)
                     npts = cstrm
                     !                   find storm runoff for second data set for matching days
                     CALL matstm(Wdmsfl, Adsn(2), cstrm, ststrm, enstrm, istrmm(1), BUFMAX, tmpyx, &
                           & trstr2, strmp2, avstv2, retcod)
                     DO i = 1, cstrm
                        !                     build storm table screen
                        cval2(1, i) = 1
                        rval2(1, i) = avstv1(i)
                        rval2(2, i) = strmp1(i)
                        rval2(3, i) = avstv2(i)
                        rval2(4, i) = strmp2(i)
                        ival2(1, i) = ststrm(1, i)
                        ival2(2, i) = ststrm(2, i)
                        ival2(3, i) = ststrm(3, i)
                        ival2(4, i) = enstrm(1, i)
                        ival2(5, i) = enstrm(2, i)
                        ival2(6, i) = enstrm(3, i)
                     END DO
                     !                   build first header line
                     sgrp = 62
                     cleng(1) = 20
                     ipos = 1
                     CALL chrchr(cleng(1), clab1, cval1(ipos))
                     ipos = 21
                     cleng(2) = 20
                     CALL chrchr(cleng(2), clab2, cval1(ipos))
                     CALL pmxtxa(Messfl, sclu, sgrp, i1, i1, im1, i2, cleng, cval1)
                     CALL zmnsst
                     !                   build second header line
                     sgrp = 63
                     CALL pmxcnw(Messfl, sclu, sgrp, i1, i1, im1, lincnt)
                     CALL zmnsst
                     sgrp = 59
                     CALL q2init(Messfl, sclu, sgrp)
                     CALL q2stco(i1, cstrm, cval2)
                     CALL q2setr(i4, cstrm, rval2)
                     CALL q2seti(i6, cstrm, ival2)
                     CALL q2edit(cstrm, iret)
                     IF (iret == 1) THEN
                        !                     accept, do we want to add any date sets
                        CALL q2gtco(i1, cstrm, cval2)
                        DO i = 1, cstrm
                           IF (cval2(1, i) == 2) THEN
                              !                         user wants to add this as a date set
                              !                         get number of date sets
                              CALL dtadd(i1, newdt)
                              cdsid = "<STORM>"
                              ssdate(1) = ststrm(2, i)
                              ssdate(2) = ststrm(3, i)
                              sedate(1) = enstrm(2, i)
                              sedate(2) = enstrm(3, i)
                              start(1) = ststrm(1, i)
                              start(2) = ststrm(2, i)
                              start(3) = ststrm(3, i)
                              start(4) = ststrm(4, i)
                              start(5) = ststrm(5, i)
                              start(6) = ststrm(6, i)
                              enddt(1) = enstrm(1, i)
                              enddt(2) = enstrm(2, i)
                              enddt(3) = enstrm(3, i)
                              enddt(4) = enstrm(4, i)
                              enddt(5) = enstrm(5, i)
                              enddt(6) = enstrm(6, i)
                              CALL dtput(newdt, i0, cdsid, start, enddt, ssdate, sedate, Tu, Ts, &
                                    & Dtran)
                           END IF
                        END DO
                     END IF
                     !                   now put storm peaks or volumes in xy buffer
                     IF (pekvol(1) == 1) THEN
                        !                     want storm peaks plot
                        CALL copyr(npts, strmp1, tmpyx(1))
                        CALL copyr(npts, strmp2, tmpyx(npts + 1))
                     ELSE
                        !                     want average storm volumes plot
                        CALL copyr(npts, avstv1, tmpyx(1))
                        CALL copyr(npts, avstv2, tmpyx(npts + 1))
                     END IF
                  END IF
               END IF
               lplt = 1
               tpylab = clab(1)
               tpxlab = clab(2)
               itmp2(1) = 1
               itmp2(2) = 1
               tsymbl(1) = Symbol(1)
               tlntyp(1) = 0
               !                 need a symbol, default to one
               IF (Symbol(1) == 0) tsymbl(1) = 1
               IF (strmfg == 1) THEN
                  !                 do storm plot
                  IF (reglin == 1 .AND. npts > 2) THEN
                     !                   want 45 degree line and regression line on plot
                     CALL fitlin(npts, BUFMAX, tmpyx, acoef, bcoef, rsquar)
                     WRITE(99, *) "REGRESSION: ", acoef, bcoef, rsquar
                     !                   set legend location so it wont appear
                     ll(1) = -2.0
                     ll(2) = -2.0
                     CALL gpledg(ll)
                     CALL qdxyrg(lplt, itmp2, winact, npts, i2, BUFMAX, tmpyx, clab, tpxlab, &
                           & tpylab, yrlab, tptitl, i1, devcod, tsymbl, Color(1), cmptyp, &
                           & acoef, bcoef, rsquar)
                     !                   set legend location back to upper left
                     ll(1) = -1.0
                     ll(2) = -1.0
                     CALL gpledg(ll)
                  ELSE
                     !                   no regression line
                     CALL qdxypt(lplt, itmp2, winact, npts, i2, BUFMAX, tmpyx, clab, tpxlab, &
                           & tpylab, yrlab, tptitl, i1, devcod, tsymbl, Color, tlntyp, cmptyp)
                  END IF
               ELSE IF (strmfg == 0) THEN
                  !                 no storms, regular time period
                  IF (reglin == 1 .AND. npts > 2) THEN
                     !                   want 45 degree line and regression line on plot
                     CALL fitlin(npts, BUFMAX, YX, acoef, bcoef, rsquar)
                     WRITE(99, *) "REGRESSION: ", acoef, bcoef, rsquar
                     !                   set legend location so it wont appear
                     ll(1) = -2.0
                     ll(2) = -2.0
                     CALL gpledg(ll)
                     CALL qdxyrg(lplt, itmp2, winact, npts, i2, BUFMAX, YX, clab, tpxlab, tpylab, &
                           & yrlab, tptitl, i1, devcod, tsymbl, Color(1), cmptyp, acoef, &
                           & bcoef, rsquar)
                     !                   set legend location back to upper left
                     ll(1) = -1.0
                     ll(2) = -1.0
                     CALL gpledg(ll)
                  ELSE
                     !                   no regression line
                     CALL qdxypt(lplt, itmp2, winact, npts, i2, BUFMAX, YX, clab, tpxlab, tpylab, &
                           & yrlab, tptitl, i1, devcod, tsymbl, Color(1), tlntyp, cmptyp)
                  END IF
               END IF
            END IF
         ELSE IF (plttyp == 8) THEN
            !             do frequency plot
            CALL stfrpl(Messfl, Wdmsfl, Ndsn, Adsn, Sdate(1), Edate(1), titl, Arhlog(1), ssdate(1) &
                  & , sedate(1), Color, winact, cmptyp, clab)
         END IF
      END IF

      IF (Pltdev >= 2 .AND. cmptyp == 5) THEN
         !           close print file on aviion
         CLOSE(UNIT = devfil)
         !           close workstation
         CALL pdnplt(winact, i1, i0)
         !           graph put on file 'gksplt.out//n'
         IF (plttyp < 5) THEN
            sgrp = 43
         ELSE IF (plttyp == 5) THEN
            sgrp = 44
         ELSE IF (plttyp == 6 .OR. plttyp == 7) THEN
            sgrp = 48
         END IF
         CALL prntxi(Messfl, sclu, sgrp, pltcnt)
      END IF

      !         return
      GOTO 200
   CASE (8)
      GOTO 200
   END SELECT

   !         plot device
   sgrp = 11
   CALL qresp(Messfl, sclu, sgrp, Pltdev)

   200 IF (resp/=8) GOTO 100

END SUBROUTINE sgplot


SUBROUTINE matstm(Wdmsfl, Dsn, Cstrm, Ststrm, Enstrm, Nstrm, Bufmax, Tmpyx, Trstrm, Strmpk, &
      & Avstvl, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nstrm
   INTEGER, INTENT(IN) :: Bufmax
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER, INTENT(IN) :: Cstrm
   INTEGER, INTENT(IN), DIMENSION(6, Nstrm) :: Ststrm
   INTEGER, INTENT(IN), DIMENSION(6, Nstrm) :: Enstrm
   REAL, DIMENSION(Bufmax) :: Tmpyx
   REAL, INTENT(INOUT), DIMENSION(Nstrm) :: Trstrm
   REAL, INTENT(INOUT), DIMENSION(Nstrm) :: Strmpk
   REAL, INTENT(OUT), DIMENSION(Nstrm) :: Avstvl
   INTEGER :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: dtran, i, j, nvals, qflg, ts, tu
   INTEGER, DIMENSION(6) :: enddt, start
   REAL :: rcnt
   EXTERNAL timdif, wdtget
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     computes storm runoffs for multiple sets of dates

   !     + + + DUMMY ARGUENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMSFL - Fortran unit number of WDM file
   !     DSN    - Dataset number to calculate stats on
   !     NSTRM  - Max number of storms to find
   !     CSTRM  - Number of storms to find
   !     STSTRM - Start date of storms
   !     ENSTRM - End date of storms
   !     TRSTRM - Total runoff for each storm
   !     RETCOD - Return code
   !     BUFMAX - maximum number of values to in storm period
   !     TMPYX  - array of values in storm period
   !     STRMPK - array of storm peaks
   !     AVSTVL - array of average storm volumes

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   ts = 1
   tu = 4
   qflg = 30
   dtran = 0

   DO i = 1, Cstrm
      !       get number of values
      start(1) = Ststrm(1, i)
      start(2) = Ststrm(2, i)
      start(3) = Ststrm(3, i)
      start(4) = Ststrm(4, i)
      start(5) = Ststrm(5, i)
      start(6) = Ststrm(6, i)
      enddt(1) = Enstrm(1, i)
      enddt(2) = Enstrm(2, i)
      enddt(3) = Enstrm(3, i)
      enddt(4) = Enstrm(4, i)
      enddt(5) = Enstrm(5, i)
      enddt(6) = Enstrm(6, i)
      CALL timdif(start, enddt, tu, ts, nvals)

      !         can only read so much data
      IF (nvals > 1000) nvals = 1000

      WRITE(99, *) "number of days:", nvals

      !       get data
      CALL wdtget(Wdmsfl, Dsn, ts, start, nvals, dtran, qflg, tu, Tmpyx, Retcod)
      WRITE(99, *) "just got data:", Retcod

      Trstrm(i) = 0.0
      !       initialize storm peak values
      Strmpk(i) = Tmpyx(1)
      rcnt = 0.0
      DO j = 1, nvals
         !         sum runoff values for these storm dates
         Trstrm(i) = Trstrm(i) + Tmpyx(j)
         rcnt = rcnt + 1.0
         !           new storm peak
         IF (Tmpyx(j) > Strmpk(i)) Strmpk(i) = Tmpyx(j)
      END DO
      !       compute average storm volume
      Avstvl(i) = Trstrm(i) / rcnt

   END DO

END SUBROUTINE matstm

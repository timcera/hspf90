!

SUBROUTINE prwplt(Wdmsfl, Messfl, Concur, Connam, Nloc, Lcstat, Lcname, Nsen, Nsenon, Senact, &
      & Sennam, Windim, Window, Pltdev, Tu, Ts, Sdate, Edate, Dtran, Qflag, Arhlog, &
      & Which, Dtype, Clab, Yllab, Yrlab, Alab, Titl, Lntyp, Color, Pattrn, Symbol, &
      & Wipeit)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXSEN.INC'
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MXBUF = 10000
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Concur
   CHARACTER(16), INTENT(IN) :: Connam
   INTEGER, INTENT(IN) :: Nloc
   INTEGER, INTENT(IN), DIMENSION(*) :: Lcstat
   CHARACTER(40), INTENT(IN), DIMENSION(*) :: Lcname
   INTEGER, INTENT(IN) :: Nsen
   INTEGER, INTENT(IN) :: Nsenon
   INTEGER, INTENT(IN), DIMENSION(*) :: Senact
   CHARACTER(10), INTENT(IN), DIMENSION(*) :: Sennam
   REAL, INTENT(IN), DIMENSION(4, 7) :: Windim
   INTEGER, INTENT(INOUT), DIMENSION(1) :: Window
   INTEGER, INTENT(IN) :: Pltdev
   INTEGER, INTENT(INOUT) :: Tu
   INTEGER, INTENT(IN) :: Ts
   INTEGER, INTENT(OUT), DIMENSION(6) :: Sdate
   INTEGER, INTENT(OUT), DIMENSION(6) :: Edate
   INTEGER, INTENT(IN) :: Dtran
   INTEGER, INTENT(IN) :: Qflag
   INTEGER, INTENT(IN), DIMENSION(1) :: Arhlog
   INTEGER, INTENT(IN), DIMENSION(5) :: Which
   INTEGER, INTENT(IN), DIMENSION(5) :: Dtype
   CHARACTER(20), INTENT(OUT), DIMENSION(*) :: Clab
   CHARACTER(80), INTENT(IN) :: Yllab
   CHARACTER(80), INTENT(IN) :: Yrlab
   CHARACTER(80), INTENT(IN) :: Alab
   CHARACTER(240), INTENT(OUT) :: Titl
   INTEGER, INTENT(INOUT), DIMENSION(*) :: Lntyp
   INTEGER, INTENT(INOUT), DIMENSION(*) :: Color
   INTEGER, INTENT(INOUT), DIMENSION(*) :: Pattrn
   INTEGER, INTENT(INOUT), DIMENSION(*) :: Symbol
   INTEGER, INTENT(INOUT), DIMENSION(7) :: Wipeit
   !
   ! Local variable declarations
   !
   INTEGER :: aloc, cmptyp, cnum, devcod, devfil, dsn, i, i0, i1, i2, i4, i7, ibas, ii, ilen, &
         & inum, iplt, iret, isen, ival, j, jtmp, k, lincnt, lplt, lsen, lts, ltu, mnltzo, &
         & mxcrv, npts, pltcnt, pltflg, resp, retcod, saind, salen, sclu, sgrp, tnvar, winact
   REAL, DIMENSION(1) :: arpcsc
   CHARACTER(7) :: ccolor, cline, cpatrn, csymbl, tmpstr
   INTEGER, DIMENSION(5, 3, MXSEN) :: cval
   INTEGER, DIMENSION(1) :: itmp, msel
   REAL, DIMENSION(2) :: ll
   REAL :: r0, rval
   CHARACTER(40) :: stanam
   CHARACTER(80), DIMENSION(MXSEN) :: tbuf80
   CHARACTER(1), DIMENSION(80, MXSEN) :: tbuff
   CHARACTER(1), DIMENSION(7) :: tmpst1
   INTEGER, DIMENSION(MXSEN) :: typind
   CHARACTER(80) :: xlab
   REAL, DIMENSION(MXBUF) :: yx
   EXTERNAL ggtglv, gpledg, layplt, pdnplt, pltxxx, pmxcnw, prntxi, prntxt, q1edit, q1init, &
         & qdfdpl, qdtmpl, qgetco, qgeti, qgetib, qgetop, qgetr, qrescx, qresp, qsetco, qseti, &
         & qsetib, qsetop, qsetr, timdif, tsdsm, tsespc, wdtget, zgtret, zipi, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     plot data at requested stations for requested time

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     WDMSFL - Fortran unit number for daily data file
   !     MESSFL - Fortran unit number for message file
   !     CONCUR - ID number of current constituent
   !     CONNAM - name of current constituent
   !     NLOC   - Number of available locations
   !     LCSTAT - Location status 1-yes, 2-no
   !     LCNAME - Location name
   !     NSEN   - Number of available scenarios
   !     NSENON - Number of scenarios on
   !     SENACT - scenario active flag
   !     SENNAM - names of scenarios
   !     PLTDEV - Plot output device (1-display,2-printer,3-plotter)
   !     TS     - time step in TU units
   !     TU     - time units (1-sec, 2-min, 3-hour, 4-day....)
   !     SDATE  - start of plot (yr,mo,dy,hr,mn,sec)
   !     EDATE  - end of plot (yr,mo,dy,hr,mn,sec)
   !     DTRAN  - transformation function
   !     QFLAG  - allowed quality flag
   !     ARHLOG - type of axis - 1- arith, 2-log
   !     WHICH  - for each line,
   !              1 - left y-axis
   !              2 - right y-axis
   !              3 - auxiliary axis
   !     DTYPE  - data type (1 - mean, 2 - point)
   !     CLAB   - array of legends for curves
   !     YLLAB  - left axis label
   !     YRLAB  - right axis label
   !     ALAB   - auxillary axis label
   !     TITL   - title of plot
   !     LNTYP  - line type for plot
   !     COLOR  - color of line on plot
   !     PATTRN - fill pattern for plot
   !     SYMBOL - symbol type for plot
   !     WINDOW - currently active plot window on screen
   !     WINDIM - window dimension array
   !     WIPEIT - array of flags indicating if window sizes have been changed

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(tbuf80, tbuff), (tmpstr, tmpst1)

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   i4 = 4
   i7 = 7
   r0 = 0.0
   devfil = 0
   mxcrv = 5

   sclu = 51
   resp = 1
   saind = 45
   salen = 48

   arpcsc(1) = 100.0

   !     determine how many locations are on
   aloc = 0
   DO i = 1, Nloc
      IF (Lcstat(i) == 1) THEN
         !         location is on, add to counter
         aloc = aloc + 1
         WRITE(99, *) "prwplt,active loc", i, aloc
      END IF
   END DO

   !       plot option loop
   100 IF (Nsenon > 1) THEN
      !         mult scenarios
      tnvar = Nsenon
   ELSE
      !         number of locations
      tnvar = aloc
   END IF

   sgrp = 1
   CALL qresp(Messfl, sclu, sgrp, resp)
   SELECT CASE (resp)
   CASE (1)
   CASE (2)

      !         make previous available
      i = 4
      CALL zstcma(i, i1)
      !         query for time changes
      sgrp = 21
      CALL q1init(Messfl, sclu, sgrp)
      inum = 3
      CALL qseti(inum, Sdate)
      ibas = 4
      CALL qsetib(inum, ibas, Edate)
      itmp(1) = Tu - 2
      CALL qsetco(i1, itmp(1))
      !         interact with user
      CALL q1edit(iret)
      IF (iret/=2) THEN
         CALL qgeti(inum, Sdate)
         CALL qgetib(inum, ibas, Edate)
         CALL qgetco(i1, itmp(1))
         Tu = itmp(1) + 2
         IF (Tu == 6) THEN
            !             annual, adjust to years
            Sdate(2) = 1
            Edate(2) = 12
         END IF
      END IF
      !         make previous unavailable
      i = 4
      CALL zstcma(i, i0)

      GOTO 300
   CASE (3)

      !         plot specs
      sgrp = 31

      DO i = 1, Nsen
         !           increment curve variables by 1 to account for 'none' option
         Lntyp(i) = Lntyp(i) + 1
         Pattrn(i) = Pattrn(i) + 1
         Symbol(i) = Symbol(i) + 1
      END DO

      !         make previous available
      i = 4
      CALL zstcma(i, i1)

      cnum = 5
      !         initialize character buffer
      CALL zipi(15 * Nsen, i0, cval)
      DO i = 1, Nsen
         tmpstr = "?LINETY"
         CALL ggtglv(i7, Lntyp(i), tmpst1, ilen)
         cline = tmpstr
         tmpstr = "?COLOR"
         CALL ggtglv(i7, Color(i) + 1, tmpst1, ilen)
         ccolor = tmpstr
         tmpstr = "?FILL"
         CALL ggtglv(i7, Pattrn(i), tmpst1, ilen)
         cpatrn = tmpstr
         tmpstr = "?SYMBOL"
         CALL ggtglv(i7, Symbol(i), tmpst1, ilen)
         csymbl = tmpstr
         WRITE(tbuf80(i), 99001) Sennam(i), cline, ccolor, cpatrn, csymbl

         !     + + + OUTPUT FORMATS + + +
         99001 FORMAT(a10, 4A7)
         cval(2, 1, i) = Lntyp(i)
         cval(3, 1, i) = Color(i) + 1
         cval(4, 1, i) = Pattrn(i)
         cval(5, 1, i) = Symbol(i)
      END DO
      CALL qrescx(Messfl, sclu, sgrp, i1, i1, cnum, Nsen, i1, ival, rval, cval, tbuff)
      !         how did user exit
      CALL zgtret(i)
      IF (i == 1) THEN
         !           with accept
         DO i = 1, Nsen
            Lntyp(i) = cval(2, 1, i)
            Color(i) = cval(3, 1, i) - 1
            Pattrn(i) = cval(4, 1, i)
            Symbol(i) = cval(5, 1, i)
         END DO
      END IF

      DO i = 1, Nsen
         !           decrement curve variables by 1 to account for 'none' option
         Lntyp(i) = Lntyp(i) - 1
         Pattrn(i) = Pattrn(i) - 1
         Symbol(i) = Symbol(i) - 1
      END DO

      !         make previous unavailable
      i = 4
      CALL zstcma(i, i0)
      GOTO 300
   CASE (4)

      !         set current window
      !         make previous command available
      CALL zstcma(i4, i1)
      sgrp = 51
      CALL q1init(Messfl, sclu, sgrp)
      inum = 1
      CALL qseti(inum, Window)
      CALL q1edit(iret)
      !           user wants to continue, read plot specs
      IF (iret == 1) CALL qgeti(inum, Window)
      !         turn off previous command
      CALL zstcma(i4, i0)
      GOTO 300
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
      CALL qsetop(i1, i1, msel, msel, Arhlog)
      !         let user make changes
      CALL q1edit(iret)
      IF (iret == 1) THEN
         !           get users changes
         CALL qgetr(i1, arpcsc)
         CALL qgetop(i1, Arhlog)
         !           WRITE(99,*) 'edit ARHLOG,ARPCSC:',ARPCSC(1),ARHLOG(1)
      END IF
      !         turn off previous command
      CALL zstcma(i4, i0)
      GOTO 300
   CASE (6)
      GOTO 200
   CASE (7)
      GOTO 200
   CASE (8)
      GOTO 300
   END SELECT

   !         plot device
   sgrp = 11
   CALL qresp(Messfl, sclu, sgrp, Pltdev)
   GOTO 300

   !         produce the plot
   200 IF (Wipeit(Window(1)) == 1 .AND. Pltdev == 1) THEN
      !           window size has been modified, window needs to disappear
      CALL pdnplt(Window(1), i1, i0)
      Wipeit(Window(1)) = 0
   END IF
   !         device details
   CALL pltxxx(Pltdev, Window(1), Windim(1, Window(1)), devfil, devcod, cmptyp, winact, pltcnt)
   !         initialize labels to blanks
   DO ii = 1, mxcrv
      Clab(ii) = " "
   END DO
   !         retrieving data message
   sgrp = 40
   CALL pmxcnw(Messfl, sclu, sgrp, i1, i1, i1, lincnt)
   IF (resp == 6) THEN
      !           want timeseries plot, continue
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
   WRITE(99, *) "    nloc:", Nloc, aloc
   DO j = 1, Nsen
      WRITE(99, *) "  scenar:", j, Senact(j)
   END DO
   pltflg = 0
   iplt = 0
   retcod = 0
   i = 0
   Loop_1_2: DO
      i = i + 1
      !           look through all locations to see which ones to plot
      IF (Lcstat(i) == 1) THEN
         !             this station selected to plot, save name
         stanam = Lcname(i)
         isen = 0
         j = 0
         Loop_2_1: DO
            j = j + 1
            IF (Senact(j) == 1) THEN
               !                 active scenario
               isen = isen + 1
               lsen = j
               !                 save which scenario
               typind(isen) = j
               iplt = iplt + 1
               !                 set curve labels
               IF (Nsenon == 1) THEN
                  !                   station name is the label
                  Clab(iplt) = stanam(1:20)
               ELSE
                  !                   scenarios name
                  Clab(iplt) = Sennam(j)
               END IF

               !                 get data
               jtmp = (iplt - 1) * npts + 1
               IF (jtmp + npts > MXBUF) THEN
                  !                   oops,will blow out buffer
                  WRITE(99, *) "too many points to plot"
               ELSE
                  !                   find data set with this data
                  CALL tsespc(Sennam(j), stanam, Connam)
                  dsn = 1
                  CALL tsdsm(dsn)
                  WRITE(99, *) "got dsn:", dsn
                  IF (dsn > 0) THEN
                     !                     get data for plot
                     WRITE(99, *) "b4g data:", i, j, dsn, iplt, jtmp
                     WRITE(99, *) "       ", yx(jtmp), yx(jtmp + npts - 1)
                     WRITE(99, *) "       ", Sdate
                     CALL wdtget(Wdmsfl, dsn, lts, Sdate, npts, Dtran, Qflag, ltu, yx(jtmp), &
                           & retcod)
                     WRITE(99, *) "aft data:", retcod
                     WRITE(99, *) "       ", yx(jtmp), yx(jtmp + npts - 1)
                  ELSE
                     !                     cant find specified scen,loc,cons dsn
                     retcod = -1
                  END IF
               END IF
            END IF
            IF (iplt >= tnvar .OR. j >= Nsen) THEN

               IF (retcod == 0 .AND. iplt == tnvar) THEN
                  !               may need to see what user thinks
                  IF (pltflg == 1) THEN
                     !                 let user look at first plot, with interrupt available
                     k = 16
                     CALL zstcma(k, i1)
                     sgrp = 42
                     CALL prntxt(Messfl, sclu, sgrp)
                     CALL zgtret(k)
                     !                   user wants out
                     IF (k/=1) retcod = 1
                     k = 16
                     CALL zstcma(k, i0)
                  END IF
               END IF
               IF (retcod == 0 .AND. iplt == tnvar) THEN
                  !               continue with plot, set title
                  IF (Nsenon > 1) THEN
                     Titl = "Scenario comparision plot for " // stanam
                  ELSE
                     Titl = "Upstream/Downstream plot for " // Sennam(lsen)
                     DO ii = 1, mxcrv
                        typind(ii) = ii
                     END DO
                  END IF
                  !               set legend location upper left
                  ll(1) = -1.0
                  ll(2) = -1.0
                  CALL gpledg(ll)
                  IF (Pltdev > 1) THEN
                     sgrp = 45
                     CALL pmxcnw(Messfl, sclu, sgrp, i1, i1, i1, lincnt)
                  END IF
                  IF (resp == 6) THEN
                     !                 do timeseries plot
                     IF (npts * tnvar <= MXBUF) THEN
                        !                   not too many points, go ahead
                        !                     need to make sure obs is plotted last
                        IF (Nsenon > 1) CALL layplt(tnvar, npts, mxcrv, MXBUF, Which, yx, Dtype, &
                              & Lntyp, Color, Pattrn, Symbol, Clab)
                        mnltzo = 0
                        CALL qdtmpl(winact, Arhlog, mnltzo, arpcsc, tnvar, Which, npts, mxcrv, &
                              & MXBUF, yx, Sdate, lts, ltu, Dtype, typind, Lntyp, Color, &
                              & Pattrn, Symbol, Clab, Yllab, Yrlab, Alab, Titl, cmptyp)
                        !                     need to switch back obs and last scenario
                        IF (Nsenon > 1) CALL layplt(tnvar, npts, mxcrv, MXBUF, Which, yx, Dtype, &
                              & Lntyp, Color, Pattrn, Symbol, Clab)
                     ELSE
                        !                   number of points exceeds maximum, give warning
                        sgrp = 46
                        CALL prntxt(Messfl, sclu, sgrp)
                     END IF
                  ELSE IF (resp == 7) THEN
                     !                 do flow/duration plot
                     IF (npts * tnvar <= MXBUF) THEN
                        !                   not too many points, go ahead
                        xlab = "Percent chance flow exceeded"
                        lplt = 8
                        CALL qdfdpl(lplt, i2, winact, npts, MXBUF, mxcrv, tnvar, typind, Color, &
                              & Lntyp, Clab, xlab, Yllab, Yrlab, Titl, i1, devcod, cmptyp, yx)
                     ELSE
                        !                   number of points exceeds maximum, give warning
                        sgrp = 46
                        CALL prntxt(Messfl, sclu, sgrp)
                     END IF
                  END IF
                  IF (Pltdev == 1) pltflg = 1
                  iplt = 0
               ELSE IF (retcod < 0) THEN
                  !               could not retrieve data
                  sgrp = 41
                  CALL prntxi(Messfl, sclu, sgrp, dsn)
               END IF
               EXIT Loop_2_1
            END IF
         END DO Loop_2_1
      END IF
      IF (i >= Nloc .OR. retcod/=0) THEN

         IF (Pltdev >= 2 .AND. cmptyp == 5) THEN
            !           close print file on aviion
            CLOSE(UNIT = devfil)
            !           close workstation
            CALL pdnplt(winact, i1, i0)
            !           graph put on file 'gksplt.out//n'
            IF (resp == 6) THEN
               sgrp = 43
            ELSE IF (resp == 7) THEN
               sgrp = 44
            END IF
            CALL prntxi(Messfl, sclu, sgrp, pltcnt)
         END IF

         !         return
         EXIT Loop_1_2
      END IF
   END DO Loop_1_2

   300 IF (resp/=8) GOTO 100

END SUBROUTINE prwplt

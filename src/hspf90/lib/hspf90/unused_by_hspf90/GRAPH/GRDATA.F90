!

SUBROUTINE pltone
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Local variable declarations
   !
   REAL :: botom, rmax1, sf, stdev, xp, ymlen, yp
   INTEGER :: i, i0, i1, idum, itm, k, legnds, lftrt, maxx, maxy, minx, miny, nchk, porr
   EXTERNAL addtxt, araxis, auxaxe, axaxis, gpsszb, gschh, gsfaci, gsln, gsplci, gspmci, gstxci, &
         & gstxp, legndc, lgaxis, lxaxis, matchl, pbaxis, pltitl, rhtbdr, tmaxis, tmcrvm, tmcrvp, &
         & vrtbar, xycurv
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine controls all the basic calls to make the plot.
   !     It selects the calls for each type of line, axes, and legend
   !     based on the information in the CPLTV common block.

   !     + + + KEYWORDS + + +
   !     DISSPLA

   !     + + + PARAMETERS + + +

   !     + + + COMMONS + + +

   !     + + +   LOCAL VARIABLES   + + +
   !     REAL        TST

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +
   !     EXTERNAL   GSMK, GSMKSC

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   legnds = 1
   ymlen = YLen
   DO i = 1, NCrv
      !         auxiliary plot used
      IF (CType(i) == 3 .OR. CType(i) == 4) ymlen = YLen - ALen - 1.5 * SIzel
   END DO

   CALL gschh(SIzel)
   CALL gstxp(i0)
   !     set check for drawing legend
   nchk = NCrv
   IF (ALen > 0.0001) nchk = nchk - 1
   !     begin loop to draw curves
   DO k = 1, NCrv
      CALL gsln(i1)
      !       set color stuff
      i = COlor(k)
      itm = i
      CALL gsplci(itm)
      CALL gspmci(itm)
      CALL gsfaci(itm)
      CALL gstxci(itm)

      IF (SYmbl(k)/=0) THEN
         !          CALL GSMK (SYMBL(K))
         !          CALL GSMKSC (SF)
         !         set symbol size
         sf = 0.1
         CALL gpsszb(k, sf)
      END IF
      IF (LNtyp(k)/=0) CALL gsln(LNtyp(k))

      SELECT CASE (CType(k))
      CASE (1)
      CASE (2)

         !         vertical bar from bottom
         CALL vrtbar(k)
         GOTO 100
      CASE (3)
         GOTO 50
      CASE (4)
         GOTO 50
      CASE (5)

         !         date tagged time-series plot
         IF (DType(k) == 1) THEN
            !           data is mean or sum over time step
            CALL tmcrvm(k)
         ELSE
            !           data is point or instantaneous
            CALL tmcrvp(k)
         END IF
         GOTO 100
      CASE (6)

         !         X-Y plot
         idum = 0
         CALL xycurv(k, idum)
         GOTO 100
      CASE (7)

         !         X-Y plot with symbol size as 3rd variable
         idum = 3
         CALL xycurv(k, idum)
         GOTO 100
      END SELECT

      !         uniform timestep
      IF (DType(k) == 1) THEN
         !           data is mean or sum over time step
         CALL tmcrvm(k)
      ELSE
         !           data is point or instantaneous
         CALL tmcrvp(k)
      END IF
      GOTO 100

      !         line on auxiliary plot
      50 IF (CType(k)/=3) THEN
         !           draw bar chart
         CALL vrtbar(k)
         !           draw a line or points
      ELSE IF (DType(k) == 1) THEN
         !             data is mean or sum over time step
         CALL tmcrvm(k)
      ELSE
         !             data is point or instantaneous
         CALL tmcrvp(k)
      END IF

      !       draw legend
      100 IF (LOclgd(1) > -1.5) THEN
         IF (nchk > 1) THEN
            !             do when not auxiliary plot
            IF (CType(k)/=3 .AND. CType(k)/=4) CALL legndc(k, legnds)
         END IF
      END IF

   END DO

   !     set color for axes, axes labels, and title
   CALL gsplci(LBcolr)
   CALL gspmci(LBcolr)
   CALL gsfaci(LBcolr)
   CALL gstxci(LBcolr)
   CALL gsln(i1)
   CALL gschh(SIzel)

   IF (NChr > 0) THEN
      !       add text to plot
      xp = XLen * FXt
      yp = ymlen * FYt - SIzel
      CALL addtxt(xp, yp, SIzel, NChr, CPr, CTxt)
   END IF

   IF (ALen > 0.0001) THEN
      !       since auxiliary axis used, must align labels
      CALL matchl(PLmx(3), SIzel, PLmn(1), PLmx(1), YType(1), TIcs(1), rmax1)

      !       label auxiliary axis
      CALL auxaxe(XLen, ymlen, ALen, SIzel, YAlabl, TIcs(3), PLmn(3), PLmx(3), rmax1)

   ELSE
      !       no need to match, set RMAX1 to large number
      rmax1 = 999.0
   END IF

   !     begin loops to draw axis and tic marks for detailed routines.

   IF (YType(1) == 1) THEN
      !       for left arithmetic axis.
      lftrt = 1
      CALL araxis(XLen, ymlen, YLabl, SIzel, PLmn(1), PLmx(1), lftrt, rmax1, TIcs(1))
   END IF
   IF (YType(1) == 2) THEN
      !       for left logarithmic axis.
      !       TST= 1.0
      !       IF (ABS(PLMN(1)).GT.1.0E-9) TST= PLMX(1)/PLMN(1)
      !       IF (TRANSF(1) .EQ. 2 .OR. TST .GT. 9.0) THEN
      !         data and scales were not transformed
      maxy = int(1.01 * alog10(PLmx(1)))
      miny = int(1.01 * alog10(PLmn(1)))
      !       ELSE
      !         transformation not needed
      !         MAXY = PLMX(1)
      !         MINY = PLMN(1)
      !       END IF
      lftrt = 1
      CALL lgaxis(XLen, ymlen, YLabl, SIzel, miny, maxy, lftrt, rmax1)
   END IF

   IF (YType(2) == 1) THEN
      !       for right arithmetic
      lftrt = 2
      CALL araxis(XLen, ymlen, YXlabl, SIzel, PLmn(2), PLmx(2), lftrt, rmax1, TIcs(2))
   END IF
   IF (YType(2) == 2) THEN
      !       for right logarithmic
      lftrt = 2
      maxy = int(1.01 * alog10(PLmx(2)))
      miny = int(1.01 * alog10(PLmn(2)))
      CALL lgaxis(XLen, ymlen, YXlabl, SIzel, miny, maxy, lftrt, rmax1)
   END IF

   !       put line on right side
   IF (YType(2) == 0) CALL rhtbdr(YType(1), TIcs(1), XLen, ymlen, SIzel, miny, maxy)

   IF (XType == 0) THEN
      !       time (hydrograph) plot
      CALL tmaxis(XLen, ymlen, ALen, SIzel, NCrv, TStep, TUnits, SDatim, EDatim, DType, botom)
   ELSE IF (XType == 1) THEN
      !       arithmetic x-axis
      CALL axaxis(XLen, ymlen, XLabl, SIzel, PLmn(4), PLmx(4), TIcs(4), botom)
   ELSE IF (XType == 2) THEN
      !       logrithmic x-axis
      maxx = int(1.01 * alog10(PLmx(4)))
      minx = int(1.01 * alog10(PLmn(4)))
      CALL lxaxis(XLen, ymlen, XLabl, SIzel, minx, maxx, botom)
   ELSE IF (XType >= 3 .AND. XType <= 8) THEN
      !       probability axis
      stdev = abs(PLmn(4))
      IF (PLmx(4) > stdev) stdev = PLmx(4)
      porr = XType - 2
      CALL pbaxis(XLen, ymlen, XLabl, SIzel, stdev, porr, botom)
   END IF

   !     general plot
   CALL pltitl(TItl, SIzel, XLen, botom)

END SUBROUTINE pltone


SUBROUTINE tmcrvp(K)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'PBFMAX.INC'
   INCLUDE 'CPLOT.INC'
   INCLUDE 'CPLOTB.INC'
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: LOCBUF = 405
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: K
   !
   ! Local variable declarations
   !
   REAL :: adj, base, fac, hgt, xinc, xtemp, yinc, ymn, ymx, ytemp, yylen, zero
   INTEGER :: arflg, clflg, cum, err, i, i1, j, kx, ky, l3, lb5, lm, ly, m, n, ndays, plflg, tr
   INTEGER, EXTERNAL :: daymon
   REAL, DIMENSION(LOCBUF) :: x, y
   EXTERNAL gfa, gmark1, gmarkn, gpl, gqmksc, gsfais, gsfasi, gsfasx, gsln, parrow, timdif, trnsda
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine draws a curve and/or plots points for a single
   !     time series.  Options for points off the scale are implemented
   !     here.  The values are all transformed and converted to inches
   !     before plotted.  Data is assummed to be instantaneous values
   !     at the indicated times.

   !     + + + HISTORY + + +
   !     kmflynn  09/22/94  LOCBUF decreased from 505 to 404 because of
   !                        limitation in INTRERACTOR software.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     K      - order number of curve in data array

   !C     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL gqmksc(err, fac)
   IF (err/=0 .OR. abs(fac) < 0.01) fac = 1.0
   hgt = SYmsiz(K) * fac
   zero = 0.0
   i1 = 1
   l3 = 3
   tr = 0
   ly = SDatim(1)
   lm = SDatim(2)
   ky = WChvr(1, K)
   kx = WChvr(2, K)
   cum = 0
   IF (CType(K) == 1 .OR. CType(K) == 5) THEN
      base = 0.0
      yylen = YLen
      IF (ALen > 0.0001) yylen = yylen - ALen - 1.5 * SIzel
   ELSE
      base = YLen - ALen
      yylen = ALen
   END IF
   IF (WHich(ky) == 1) THEN
      !       plot for left axis
      tr = TRansf(ky)
      ymn = PLmn(1)
      ymx = PLmx(1)
   ELSE IF (WHich(ky) == 2) THEN
      !       plot for right axis
      tr = TRansf(ky)
      ymn = PLmn(2)
      ymx = PLmx(2)
   ELSE
      tr = 1
      ymn = PLmn(3)
      ymx = PLmx(3)
   END IF
   IF (tr > 1) THEN
      CALL trnsda(tr, ymn, err)
      CALL trnsda(tr, ymx, err)
   END IF
   yinc = yylen / (ymx - ymn)
   IF (CType(K)/=5) THEN
      !       uniform time step
      IF (TUnits(K) == 5) THEN
         !         is monthly so set flag
         CALL timdif(SDatim, EDatim, 4, 1, ndays)
         IF (SDatim(3) == 1 .AND. SDatim(4) == 24) ndays = ndays + 1
         xinc = XLen / real(ndays)
      ELSE
         xinc = XLen / real(BUfpos(2, ky) + 1 - BUfpos(1, ky))
      END IF
   END IF

   plflg = 0
   clflg = 0
   arflg = 0
   lb5 = LOCBUF - 5
   n = 0
   xtemp = 0.0

   DO i = BUfpos(1, ky), BUfpos(2, ky)
      n = n + 1
      IF (CType(K) == 5) THEN
         !         date tagged data, non-unifrom time-step
         j = i - BUfpos(1, ky) + BUfpos(1, kx)
         x(n) = YX(j) * XLen
         xinc = x(n) - xtemp
         !         uniform time step
      ELSE IF (TUnits(K) == 5) THEN
         !           special case for monthly data where length of each
         !           month may be different
         DO m = 1, TStep(K)
            cum = cum + daymon(ly, lm)
            lm = lm + 1
            IF (lm > 12) THEN
               lm = 1
               ly = ly + 1
            END IF
         END DO
         x(n) = real(cum) * xinc
      ELSE
         !           all other time-series which are uniform
         x(n) = real(i + 1 - BUfpos(1, ky)) * xinc
      END IF

      y(n) = YX(i)
      IF (tr > 1) CALL trnsda(tr, y(n), err)
      y(n) = (y(n) - ymn) * yinc

      xtemp = x(n)

      IF (y(n) < 0.0) THEN
         !         value off bottom of plot
         SELECT CASE (BValfg(2))
         CASE (1)
         CASE (2)

            !           skip value, do not connect points with previous
            n = n - 1
            plflg = 1
            xtemp = -1.0
            GOTO 50
         CASE (3)

            !           draw arrow
            CALL gsln(i1)
            CALL parrow(x(n), base, SIzel, "B")
            CALL gsln(LNtyp(K))
            n = n - 1
            plflg = 1
            arflg = 1
            xtemp = -1.0
            GOTO 50
         CASE (4)

            !           ignore point, connect good points
            n = n - 1
            IF (n > 0) THEN
               xtemp = x(n)
            ELSE
               xtemp = -1.0
            END IF
            GOTO 50
         END SELECT
         !           clip, plot a point going off scale
         IF (clflg == -1) THEN
            !             previous value also off scale
            y(n) = 0.0
            !             previous value good
         ELSE IF (i > BUfpos(1, ky)) THEN
            !               not first point
            adj = xinc * y(n) / (y(n) - y(n - 1))
            x(n) = x(n) - adj
            y(n) = 0.0
            n = n + 1
            x(n) = x(n - 1) + adj
            y(n) = 0.0
            clflg = -1
         ELSE
            !               first point
            n = n - 1
            clflg = -1
         END IF

      ELSE IF (y(n) > yylen) THEN
         !         value off top of plot
         SELECT CASE (BValfg(1))
         CASE (1)
         CASE (2)

            !           skip value, do not connect point with previous
            n = n - 1
            plflg = 1
            xtemp = -1.0
            GOTO 50
         CASE (3)

            !           draw arrow
            CALL gsln(i1)
            CALL parrow(x(n), yylen + base, SIzel, "T")
            CALL gsln(LNtyp(K))
            n = n - 1
            xtemp = -1.0
            plflg = 1
            arflg = 1
            GOTO 50
         CASE (4)

            !           ignore value, connect good points
            n = n - 1
            IF (n > 0) THEN
               xtemp = x(n)
            ELSE
               xtemp = -1.0
            END IF
            GOTO 50
         END SELECT
         !           clip, plot at point going off scale
         IF (clflg == 1) THEN
            !             previous value off scale
            y(n) = yylen
            !             previous value good
         ELSE IF (i > BUfpos(1, ky)) THEN
            !               not first point
            adj = xinc * (y(n) - yylen) / (y(n) - y(n - 1))
            x(n) = x(n) - adj
            y(n) = yylen
            n = n + 1
            x(n) = x(n - 1) + adj
            y(n) = yylen
            clflg = 1
         ELSE
            !               first point
            n = n - 1
            clflg = 1
         END IF

         !         good point
      ELSE IF (clflg/=0) THEN
         !           but, previous value bad, so adjust
         n = n + 1
         y(n) = y(n - 1)
         x(n) = x(n - 1)
         !           recompute previous point
         ytemp = YX(i - 1)
         IF (tr > 1) CALL trnsda(tr, ytemp, err)
         ytemp = (ytemp - ymn) * yinc
         IF (clflg < 0) THEN
            !             previous value off bottom
            IF (n >= 2) THEN
               adj = xinc * y(n) / (y(n) - ytemp)
            ELSE
               adj = 0.0
            END IF
            x(n - 1) = x(n - 1) - adj
            y(n - 1) = 0.0
         ELSE
            !             previous value off top
            IF (n >= 2) THEN
               adj = xinc * (yylen - y(n)) / (ytemp - y(n))
            ELSE
               adj = 0.0
            END IF
            x(n - 1) = x(n - 1) - adj
            y(n - 1) = yylen
         END IF
         clflg = 0
      END IF

      50 IF (i == BUfpos(2, ky)) plflg = 1
      !       end of data. so plot buffer
      IF (n >= lb5) plflg = 1
      !       buffer full enough, so plot buffer
      IF (n <= 0) plflg = 0
      !       no data, no plot

      IF (plflg == 1) THEN
         !         plot data from buffer
         IF (ALen > 0.0001) THEN
            !           auxilary plot, make adjustment
            DO j = 1, n
               y(j) = y(j) + base
            END DO
         END IF

         IF (LNtyp(K)/=0) THEN
            !           draw a line or point
            IF (n > 1) THEN
               !             draw a line
               CALL gpl(n, x, y)
               !             draw a single point
            ELSE IF (SYmbl(K) > 0) THEN
               CALL gmark1(SYmbl(K), hgt, x(1), y(1))
            ELSE
               CALL gmark1(i1, hgt, x(1), y(1))
            END IF
         END IF

         !           plot symbols
         IF (SYmbl(K)/=0) CALL gmarkn(SYmbl(K), hgt, x, y, n, zero)

         IF (PAttrn(K) < 0 .OR. PAttrn(K) > 1) THEN
            !           need a solid fill-in or pattern
            IF (PAttrn(K) == 2) THEN
               !             solid color
               CALL gsfais(i1)
            ELSE
               !             pattern
               CALL gsfais(l3)
               CALL gsfasx(PAttrn(K))
               CALL gsfasi(PAttrn(K))
            END IF
            !           set values to close polygon
            x(n + 1) = x(n)
            x(n + 2) = x(1)
            x(n + 3) = x(1)
            y(n + 1) = 0.0 + base - (YLen / 5000.0)
            y(n + 2) = 0.0 + base - (YLen / 5000.0)
            y(n + 3) = y(1)
            !           fill polygon
            CALL gfa(n + 3, x, y)
         END IF
         IF (xtemp < 0 .OR. arflg == 1) THEN
            !           like starting over
            n = 0
         ELSE
            !           continue lines
            !           take off base since it will be added in again
            y(1) = y(n) - base
            x(1) = x(n)
            n = 1
         END IF
      END IF

      IF (n > 0) x(n) = xtemp

      plflg = 0
      arflg = 0

   END DO

END SUBROUTINE tmcrvp


SUBROUTINE tmcrvm(K)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'PBFMAX.INC'
   INCLUDE 'CPLOT.INC'
   INCLUDE 'CPLOTB.INC'
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: LOCBUF = 405
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: K
   !
   ! Local variable declarations
   !
   INTEGER :: arflg, cum, err, i, i1, j, kx, ky, l3, lb5, lm, ly, m, n, ndays, plflg, tr
   REAL :: base, fac, hgt, xinc, xtemp, yinc, ymn, ymx, yylen, z, zero
   INTEGER, EXTERNAL :: daymon
   REAL, DIMENSION(LOCBUF) :: x, y
   EXTERNAL gfa, gmarkn, gpl, gqmksc, gsfais, gsfasi, gsfasx, gsln, parrow, timdif, trnsda
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine draws a curve and/or plots points for a single
   !     time series.  Options for points off the scale are implemented
   !     here.  The values are all transformed and converted to inches
   !     before plotted.  Data is assummed to be average values over
   !     the time step.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     K      - order number of curve in data array

   !C     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL gqmksc(err, fac)
   IF (err/=0 .OR. abs(fac) < 0.01) fac = 1.0
   hgt = SYmsiz(K) * fac

   zero = 0.0
   i1 = 1
   l3 = 3
   tr = 0
   ly = SDatim(1)
   lm = SDatim(2)
   ky = WChvr(1, K)
   kx = WChvr(2, K)
   cum = 0
   IF (CType(K) == 1 .OR. CType(K) == 5) THEN
      base = 0.0
      yylen = YLen
      IF (ALen > 0.0001) yylen = yylen - ALen - 1.5 * SIzel
   ELSE
      base = YLen - ALen
      yylen = ALen
   END IF
   IF (WHich(ky) == 1) THEN
      !       plot for left axis
      tr = TRansf(ky)
      ymn = PLmn(1)
      ymx = PLmx(1)
   ELSE IF (WHich(ky) == 2) THEN
      !       plot for right axis
      tr = TRansf(ky)
      ymn = PLmn(2)
      ymx = PLmx(2)
   ELSE
      tr = 1
      ymn = PLmn(3)
      ymx = PLmx(3)
   END IF
   IF (tr > 1) THEN
      CALL trnsda(tr, ymn, err)
      CALL trnsda(tr, ymx, err)
   END IF
   yinc = yylen / (ymx - ymn)
   IF (CType(K)/=5) THEN
      !       uniform time step
      IF (TUnits(K) == 5) THEN
         !         is monthly so set flag
         CALL timdif(SDatim, EDatim, 4, 1, ndays)
         IF (SDatim(3) == 1 .AND. SDatim(4) == 24) ndays = ndays + 1
         xinc = XLen / real(ndays)
      ELSE
         xinc = XLen / real(BUfpos(2, ky) + 1 - BUfpos(1, ky))
      END IF
   END IF

   plflg = 0
   arflg = 0
   lb5 = LOCBUF - 5
   n = 0
   xtemp = 0.0

   DO i = BUfpos(1, ky), BUfpos(2, ky)
      n = n + 2
      IF (CType(K) == 5) THEN
         !         date tagged data, non-uniform time-step
         j = i - BUfpos(1, ky) + BUfpos(1, kx)
         x(n) = YX(j) * XLen
         xinc = x(n) - xtemp
         !         uniform time step
      ELSE IF (TUnits(K) == 5) THEN
         !           special case for monthly data where length of each
         !           month may be different
         DO m = 1, TStep(K)
            cum = cum + daymon(ly, lm)
            lm = lm + 1
            IF (lm > 12) THEN
               lm = 1
               ly = ly + 1
            END IF
         END DO
         x(n) = real(cum) * xinc
      ELSE
         !           all other time-series which are uniform
         x(n) = real(i + 1 - BUfpos(1, ky)) * xinc
      END IF

      x(n - 1) = xtemp
      y(n) = YX(i)
      IF (tr > 1) CALL trnsda(tr, y(n), err)
      y(n) = (y(n) - ymn) * yinc
      y(n - 1) = y(n)

      xtemp = x(n)

      IF (y(n) < 0.0) THEN
         !         value off bottom of plot
         SELECT CASE (BValfg(2))
         CASE (1)
         CASE (2)

            !           skip value, do not connect points with previous
            n = n - 2
            plflg = 1
            GOTO 50
         CASE (3)

            !           draw arrow
            CALL gsln(i1)
            z = (x(n) - x(n - 1)) / 2.0
            CALL parrow(z, base, SIzel, "B")
            CALL gsln(LNtyp(K))
            n = n - 2
            plflg = 1
            arflg = 1
            GOTO 50
         CASE (4)

            !           ignore point, connect good points
            n = n - 2
            GOTO 50
         END SELECT
         !           clip, plot a point going off scale
         !           previous value also off scale
         y(n) = 0.0
         y(n - 1) = 0.0

      ELSE IF (y(n) > yylen) THEN
         !         value off top of plot
         SELECT CASE (BValfg(1))
         CASE (1)
         CASE (2)

            !           skip value, do not connect point with previous
            n = n - 2
            plflg = 1
            GOTO 50
         CASE (3)

            !           draw arrow
            CALL gsln(i1)
            z = (x(n) + x(n - 1)) / 2.0
            CALL parrow(z, yylen + base, SIzel, "T")
            CALL gsln(LNtyp(K))
            n = n - 2
            plflg = 1
            arflg = 1
            GOTO 50
         CASE (4)

            !           ignore value, connect good points
            n = n - 2
            GOTO 50
         END SELECT
         !           clip, plot at point going off scale
         !           previous value off scale
         y(n) = yylen
         y(n - 1) = yylen

         !       ELSE
         !         good point
      END IF

      50 IF (i == BUfpos(2, ky)) plflg = 1
      !       end of data. so plot buffer
      IF (n >= lb5) plflg = 1
      !       buffer full enough, so plot buffer
      IF (n <= 0) plflg = 0
      !       no data, no plot

      IF (plflg == 1) THEN
         !         plot data from buffer
         IF (ALen > 0.0001) THEN
            !           auxilary plot, make adjustment
            DO j = 1, n
               y(j) = y(j) + base
            END DO
         END IF

         !           draw a line or point
         !           draw a line
         IF (LNtyp(K)/=0) CALL gpl(n, x, y)

         !           plot symbols
         IF (SYmbl(K)/=0) CALL gmarkn(SYmbl(K), hgt, x, y, n, zero)

         IF (PAttrn(K) < 0 .OR. PAttrn(K) > 1) THEN
            !           need a solid fill-in or pattern
            IF (PAttrn(K) == 2) THEN
               !             solid color
               CALL gsfais(i1)
            ELSE
               !             pattern
               CALL gsfais(l3)
               CALL gsfasx(PAttrn(K))
               CALL gsfasi(PAttrn(K))
            END IF
            !           set values to close polygon
            x(n + 1) = x(n)
            x(n + 2) = x(1)
            x(n + 3) = x(1)
            y(n + 1) = 0.0 + base - (YLen / 5000.0)
            y(n + 2) = 0.0 + base - (YLen / 5000.0)
            y(n + 3) = y(1)
            !           fill polygon
            CALL gfa(n + 3, x, y)
         END IF
         IF (arflg == 1) THEN
            !           like starting over
            n = 0
         ELSE
            !           continue lines
            x(1) = x(n)
            y(1) = y(n) - base
            n = 1
         END IF
      END IF

      IF (n > 0) x(n) = xtemp

      plflg = 0
      arflg = 0

   END DO

END SUBROUTINE tmcrvm


SUBROUTINE parrow(X, Y, Siz, Dir)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: X
   REAL, INTENT(IN) :: Y
   REAL, INTENT(IN) :: Siz
   CHARACTER(1), INTENT(IN) :: Dir
   !
   ! Local variable declarations
   !
   REAL, DIMENSION(5) :: dx, dy
   INTEGER :: i5
   REAL :: px, py, sin
   EXTERNAL gpl
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine draws an arrow at the indicated coordinates in
   !     inches and points in a direction off the scale.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     X      - horizontal location on plot, in world coordinates
   !     Y      - vertical location on plot, in world coordinates
   !     SIZ    - height of lettering, in world coordinates
   !     DIR    - character indicating direction of arrow
   !              T - top
   !              B - bottom
   !              R - right side
   !              L - left side

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +
   !     (none)

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i5 = 5
   px = X
   py = Y
   IF (Dir == "T") THEN
      sin = -1.0
      !       draw arrow pointing up
      dx(1) = px
      dx(2) = px - Siz * 0.3
      dx(3) = px + Siz * 0.3
      dx(4) = px
      dx(5) = px
      dy(1) = py
      dy(2) = py + sin * Siz * 0.5
      dy(3) = py + sin * Siz * 0.5
      dy(4) = py
      dy(5) = py + sin * Siz
      CALL gpl(i5, dx, dy)
   END IF
   IF (Dir == "B") THEN
      sin = 1
      !       draw arrow pointing down
      dx(1) = px
      dx(2) = px - Siz * 0.3
      dx(3) = px + Siz * 0.3
      dx(4) = px
      dx(5) = px
      dy(1) = py
      dy(2) = py + sin * Siz * 0.5
      dy(3) = py + sin * Siz * 0.5
      dy(4) = py
      dy(5) = py + sin * Siz
      CALL gpl(i5, dx, dy)
   END IF
   IF (Dir == "R") THEN
      sin = -1
      !       draw arrow pointing right
      dx(1) = px
      dx(2) = px + sin * Siz * 0.5
      dx(3) = px + sin * Siz * 0.5
      dx(4) = px
      dx(5) = px + sin * Siz
      dy(1) = py
      dy(2) = py - Siz * 0.3
      dy(3) = py + Siz * 0.3
      dy(4) = py
      dy(5) = py
      CALL gpl(i5, dx, dy)
   END IF
   IF (Dir == "L") THEN
      sin = 1
      !       draw arrow pointing left
      dx(1) = px
      dx(2) = px + sin * Siz * 0.5
      dx(3) = px + sin * Siz * 0.5
      dx(4) = px
      dx(5) = px + sin * Siz
      dy(1) = py
      dy(2) = py - Siz * 0.3
      dy(3) = py + Siz * 0.3
      dy(4) = py
      dy(5) = py
      CALL gpl(i5, dx, dy)
   END IF

END SUBROUTINE parrow


SUBROUTINE vrtbar(K)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'PBFMAX.INC'
   INCLUDE 'CPLOT.INC'
   INCLUDE 'CPLOTB.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: K
   !
   ! Local variable declarations
   !
   REAL :: base, x, xinc, xo, xp, y, yinc, ymn, ymx, yylen
   INTEGER :: bvflg, cum, err, i, i1, i3, itmp, ky, l1, l4, l5, lm, ly, ndays, tr
   INTEGER, EXTERNAL :: daymon
   REAL, DIMENSION(5) :: xa, ya
   EXTERNAL gfa, gpl, gsfais, gsfasi, gsfasx, gsln, parrow, timdif, trnsda
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine draws a bar from the bottom of the plot.  The
   !     bars can be open or shaded.  Options for points off the scale
   !     are implemented here.  The values are all transformed and
   !     converted to inches before plotted.

   !     + + + KEYWORDS + + +
   !     DISSPLA

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     K      - order number of curve in data array

   !C     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     BVFLG = 1 SKIP ANY PLOTTING
   !     BVFLG = 2 CHANGE COLOR AND/OR LINE, THEN CONNECT GOOD POINTS

   i1 = 1
   i3 = 3
   l1 = 1
   l4 = 4
   l5 = 5
   bvflg = 0
   tr = 0
   ly = SDatim(1)
   lm = SDatim(2)
   ky = WChvr(1, K)
   cum = 0
   IF (CType(K) == 2) THEN
      base = 0.0
      yylen = YLen
      IF (ALen > 0.0001) yylen = yylen - 1.0 - 1.5 * SIzel
   ELSE
      base = YLen - 1.0
      yylen = 1.0
   END IF
   IF (WHich(K) == 1) THEN
      !       plot for left axis
      tr = TRansf(K)
      ymn = PLmn(1)
      ymx = PLmx(1)
   ELSE IF (WHich(K) == 2) THEN
      !       plot for right axis
      tr = TRansf(K)
      ymn = PLmn(2)
      ymx = PLmx(2)
   ELSE
      tr = 1
      ymn = PLmn(3)
      ymx = PLmx(3)
   END IF
   IF (tr > 1) THEN
      CALL trnsda(tr, ymn, err)
      CALL trnsda(tr, ymx, err)
   END IF
   yinc = yylen / (ymx - ymn)
   IF (TUnits(K) == 5) THEN
      !       is monthly
      CALL timdif(SDatim, EDatim, l4, l1, ndays)
      IF (SDatim(3) == 1 .AND. SDatim(4) == 24) ndays = ndays + 1
      xinc = XLen / real(ndays)
   ELSE
      xinc = XLen / real(BUfpos(2, ky) + 1 - BUfpos(1, ky))
   END IF
   xo = 0.0
   IF (PAttrn(K) < 0 .OR. PAttrn(K) > 2) THEN
      !       some type of hatch style
      CALL gsfais(i3)
      CALL gsfasx(PAttrn(K))
      CALL gsfasi(PAttrn(K))
   ELSE
      !       hollow or solid
      itmp = PAttrn(K) - 1
      IF (itmp < 0) itmp = 0
      CALL gsfais(itmp)
   END IF

   DO i = BUfpos(1, ky), BUfpos(2, ky)
      IF (TUnits(K)/=5) THEN
         x = real(i + 1 - BUfpos(1, ky)) * xinc
      ELSE
         !         monthly data
         cum = cum + daymon(ly, lm)
         lm = lm + 1
         IF (lm > 12) THEN
            lm = 1
            ly = ly + 1
         END IF
         x = real(cum) * xinc
      END IF
      y = YX(i)
      IF (tr > 1) CALL trnsda(tr, y, err)
      y = (y - ymn) * yinc

      IF (y < 0.0) THEN
         !         Values off the bottom
         SELECT CASE (BValfg(2))
         CASE (1)
         CASE (2)
            bvflg = 1
            GOTO 50
         CASE (3)
            xp = 0.5 * (xo + x)
            CALL gsln(i1)
            CALL parrow(xp, base, SIzel, "B")
            CALL gsln(LNtyp(K))
            bvflg = 1
            GOTO 50
         CASE (4)
            bvflg = 1
            GOTO 50
         END SELECT
         y = 0.0
      ELSE IF (y > yylen) THEN
         !         values off the top
         SELECT CASE (BValfg(1))
         CASE (1)
         CASE (2)
            bvflg = 1
            GOTO 50
         CASE (3)
            xp = 0.5 * (xo + x)
            CALL gsln(i1)
            CALL parrow(xp, yylen + base, SIzel, "T")
            CALL gsln(LNtyp(K))
            bvflg = 1
            GOTO 50
         CASE (4)
            bvflg = 2
            y = yylen
            CALL gsln(LNtyp(K))
            GOTO 50
         END SELECT
         y = yylen
      END IF

      50 IF (bvflg/=1) THEN
         !         good point
         xa(1) = xo
         xa(2) = xo
         xa(3) = x
         xa(4) = x
         xa(5) = xo
         ya(1) = base
         ya(2) = y + base
         ya(3) = y + base
         ya(4) = base
         ya(5) = base
         itmp = l4
         CALL gpl(itmp, xa, ya)
         IF (bvflg == 2) THEN
            CALL gsln(LNtyp(K))
         ELSE
            itmp = l5
            CALL gfa(itmp, xa, ya)
         END IF
      END IF

      bvflg = 0
      xo = x
   END DO

END SUBROUTINE vrtbar


SUBROUTINE xycurv(K, Isymsz)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'PBFMAX.INC'
   INCLUDE 'CPLOT.INC'
   INCLUDE 'CPLOTB.INC'
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: LOCBUF = 100
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: K
   INTEGER, INTENT(IN) :: Isymsz
   !
   ! Local variable declarations
   !
   REAL :: bxmn, bxmx, bymn, bymx, denom, fac, hgt, slope, symax, symin, x, xinc, xmn, xmx, xtemp, &
         & xx, y, yinc, ymn, ymx, ytemp, yy, z
   INTEGER :: clipfg, err, flg, i, i1, j, ks, kx, ky, m, n, pcnt, tr1, tr2
   CHARACTER(1) :: del
   REAL, DIMENSION(LOCBUF) :: px, py
   REAL, DIMENSION(1) :: sx, sy
   EXTERNAL gmark1, gpl, gqmksc, gsln, parrow, trnsda
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine plots points for two time series plotted against
   !     each other.  Options for points off the scale are implemented
   !     here.  The values are all transformed and converted to inches
   !     before plotted.

   !     + + + KEYWORDS + + +
   !     DISSPLA

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     K      - order number of curve in data array
   !     ISYMSZ - multiplier for sizing symbol based on 3rd variable

   !C     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     FLG    = 0 - GOOD POINT, PLOT
   !            = 1 - PLOT AT THE BOUNDARY, CLIP
   !            = 2 - DON'T PLOT, SKIP
   !            = 3 - PLOT ARROW AT BOUNDARY
   !            = 4 - IGNORE
   !     CLIPFG - flag for clipping action
   !            = 0 - last point was good
   !            = 1 - last point was bad

   i1 = 1
   CALL gqmksc(err, fac)
   IF (err/=0 .OR. abs(fac) < 0.01) fac = 1.0
   hgt = SYmsiz(K) * fac
   clipfg = 0
   pcnt = 0
   ky = WChvr(1, K)
   kx = WChvr(2, K)
   ks = WChvr(3, K)

   px(1) = 0.0
   py(1) = 0.0
   IF (WHich(WChvr(1, K)) == 1) THEN
      !       curve plotted to left y-axis
      ymx = PLmx(1)
      ymn = PLmn(1)
   ELSE
      !       curve plotted to right y-axis
      ymx = PLmx(2)
      ymn = PLmn(2)
   END IF
   xmx = PLmx(4)
   xmn = PLmn(4)
   bxmn = (BLnkit(1) - 0.0001) * XLen
   bxmx = (BLnkit(2) - 0.0001) * XLen
   bymn = (BLnkit(3) - 0.0001) * YLen
   bymx = (BLnkit(4) - 0.0001) * YLen
   IF (Isymsz/=0) THEN
      !       find range for symbol size
      symax = -1.0E20
      symin = 1.0E20
      DO i = BUfpos(1, ks), BUfpos(2, ks)
         IF (symin > YX(i)) symin = YX(i)
         IF (symax < YX(i)) symax = YX(i)
      END DO
      denom = (symax - symin) / real(Isymsz)
   END IF

   tr1 = TRansf(WChvr(1, K))
   tr2 = TRansf(WChvr(2, K))
   IF (tr1 > 1) THEN
      !       y axis transformation
      CALL trnsda(tr1, ymn, err)
      CALL trnsda(tr1, ymx, err)
   END IF
   IF (tr2 > 1) THEN
      !       x axis transformation
      CALL trnsda(tr2, xmn, err)
      CALL trnsda(tr2, xmx, err)
   END IF

   xinc = XLen / (xmx - xmn)
   yinc = YLen / (ymx - ymn)

   DO m = BUfpos(1, ky), BUfpos(2, ky)
      n = BUfpos(1, kx) + m - BUfpos(1, ky)
      x = YX(n)
      y = YX(m)
      IF (tr1 > 1) CALL trnsda(tr1, y, err)
      IF (tr2 > 1) CALL trnsda(tr2, x, err)

      y = (y - ymn) * yinc
      x = (x - xmn) * xinc
      flg = 0
      IF (y < 0.0) THEN
         flg = BValfg(2)
         del = "B"
      ELSE IF (y > YLen) THEN
         flg = BValfg(1)
         del = "T"
      END IF

      IF (x < 0.0) THEN
         flg = BValfg(3)
         del = "L"
      ELSE IF (x > XLen) THEN
         flg = BValfg(4)
         del = "R"
      END IF

      IF (x <= bxmn .OR. x >= bxmx .OR. y <= bymn .OR. y >= bymx) THEN
         !         plot if good
         IF (flg == 0 .AND. SYmbl(K)/=0) THEN
            sx(1) = x
            sy(1) = y
            IF (Isymsz/=0) THEN
               j = BUfpos(1, ks) + m - BUfpos(1, ky)
               z = hgt * ((YX(j) - symin) / denom)
               CALL gmark1(SYmbl(K), z, sx(1), sy(1))
            ELSE
               CALL gmark1(SYmbl(K), hgt, sx(1), sy(1))
            END IF
         END IF

         IF (flg == 0) THEN
            !           good data value
            IF (LNtyp(K)/=0) THEN
               IF (clipfg == 1) THEN
                  !               previous value was bad, add additional point
                  pcnt = pcnt + 1
                  slope = (ytemp - y) / (xtemp - x)
                  IF (del == "B") THEN
                     py(pcnt) = 0.0
                     px(pcnt) = xtemp + (0.0 - ytemp) / slope
                  ELSE IF (del == "T") THEN
                     py(pcnt) = YLen
                     px(pcnt) = xtemp + (YLen - ytemp) / slope
                  ELSE IF (del == "R") THEN
                     px(pcnt) = XLen
                     py(pcnt) = ytemp + (XLen - xtemp) * slope
                  ELSE IF (del == "L") THEN
                     px(pcnt) = 0.0
                     py(pcnt) = ytemp + (0.0 - xtemp) * slope
                  END IF
                  IF (pcnt >= 50) THEN
                     !                 must plot buffer
                     CALL gpl(pcnt, px, py)
                     px(1) = px(pcnt)
                     py(1) = py(pcnt)
                     pcnt = 1
                  END IF
                  clipfg = 0
               END IF

               pcnt = pcnt + 1
               px(pcnt) = x
               py(pcnt) = y
               IF (pcnt >= 50) THEN
                  !               plot the buffer
                  CALL gpl(pcnt, px, py)
                  px(1) = px(pcnt)
                  py(1) = py(pcnt)
                  pcnt = 1
               END IF
            END IF

         ELSE IF (flg == 1) THEN
            !           bad data value, clip
            IF (LNtyp(K)/=0) THEN
               IF (clipfg == 0 .AND. pcnt > 0) THEN
                  !               previous value good, find new location
                  pcnt = pcnt + 1
                  denom = x - xtemp
                  IF (abs(denom) < 1.0E-19) denom = 1.0E-19
                  slope = (y - ytemp) / denom
                  IF (del == "B") THEN
                     py(pcnt) = 0.0
                     px(pcnt) = xtemp + (0.0 - ytemp) / slope
                  ELSE IF (del == "T") THEN
                     py(pcnt) = YLen
                     px(pcnt) = xtemp + (YLen - ytemp) / slope
                  ELSE IF (del == "R") THEN
                     px(pcnt) = XLen
                     py(pcnt) = ytemp + (XLen - xtemp) * slope
                  ELSE IF (del == "L") THEN
                     px(pcnt) = 0.0
                     py(pcnt) = ytemp + (0.0 - xtemp) * slope
                  END IF
                  !               plot out buffer
                  IF (pcnt > 1) THEN
                     CALL gpl(pcnt, px, py)
                  ELSE IF (pcnt == 1) THEN
                     !                 mark the line with a point
                     IF (SYmbl(K) > 0) THEN
                        CALL gmark1(SYmbl(K), hgt, px(1), py(1))
                     ELSE
                        CALL gmark1(i1, hgt, px(1), py(1))
                     END IF
                  END IF
                  pcnt = 0
               END IF
               clipfg = 1
            END IF

         ELSE IF (flg == 2) THEN
            !           don't plot point, skip, plot out buffer
            IF (LNtyp(K)/=0) THEN
               !             finish up line
               IF (pcnt > 1) THEN
                  CALL gpl(pcnt, px, py)
               ELSE IF (pcnt == 1) THEN
                  !               mark the line with a point
                  IF (SYmbl(K) > 0) THEN
                     CALL gmark1(SYmbl(K), hgt, px(1), py(1))
                  ELSE
                     CALL gmark1(i1, hgt, px(1), py(1))
                  END IF
               END IF
               pcnt = 0
            END IF

         ELSE IF (flg == 3) THEN
            !           bad data value, off scale, plot arrows
            IF (LNtyp(K)/=0) THEN
               !             finish up line
               IF (pcnt > 1) THEN
                  CALL gpl(pcnt, px, py)
               ELSE IF (pcnt == 1) THEN
                  !               mark the line with a point
                  IF (SYmbl(K) > 0) THEN
                     CALL gmark1(SYmbl(K), hgt, px(1), py(1))
                  ELSE
                     CALL gmark1(i1, hgt, px(1), py(1))
                  END IF
               END IF
               pcnt = 0
            END IF
            !           locate and plot arrow
            xx = x
            yy = y
            IF (yy < 0.0) yy = 0.0
            IF (yy > YLen) yy = YLen
            IF (xx < 0.0) xx = 0.0
            IF (xx > XLen) xx = XLen
            CALL gsln(i1)
            CALL parrow(xx, yy, SIzel, del)
            CALL gsln(LNtyp(K))

         ELSE IF (flg == 4) THEN
            !           bad point, do nothing, ignore

         END IF
         !         point in box to white out (not plot)
      ELSE IF (LNtyp(K)/=0) THEN
         !           finish up line
         IF (pcnt > 1) THEN
            CALL gpl(pcnt, px, py)
         ELSE IF (pcnt == 1) THEN
            !             mark the line with a point
            IF (SYmbl(K) > 0) THEN
               CALL gmark1(SYmbl(K), hgt, px(1), py(1))
            ELSE
               CALL gmark1(i1, hgt, px(1), py(1))
            END IF
         END IF
         pcnt = 0

      END IF

      !       set temp values for clipping process
      xtemp = x
      ytemp = y
   END DO

   !       plot buffer to finish line
   IF (LNtyp(K)/=0 .AND. pcnt > 1) CALL gpl(pcnt, px, py)

END SUBROUTINE xycurv

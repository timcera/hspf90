!

SUBROUTINE qdtmpl(Window, Arhlog, Mnltzo, Arpcsc, Nvar, Which, Npts, Ntype, Bufmax, Yx, Date, Ts, &
      & Tu, Dtype, Typind, Lntyp, Color, Pattrn, Symbol, Clab, Yllab, Yrlab, Alab, Titl, &
      & Cmptyp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nvar
   INTEGER, INTENT(IN) :: Ntype
   INTEGER, INTENT(IN) :: Bufmax
   INTEGER, INTENT(IN) :: Window
   INTEGER, INTENT(IN), DIMENSION(2) :: Arhlog
   INTEGER, INTENT(IN) :: Mnltzo
   REAL, INTENT(IN) :: Arpcsc
   INTEGER, INTENT(IN), DIMENSION(Nvar) :: Which
   INTEGER, INTENT(IN) :: Npts
   REAL, INTENT(IN), DIMENSION(Bufmax) :: Yx
   INTEGER, INTENT(IN), DIMENSION(6) :: Date
   INTEGER, INTENT(IN) :: Ts
   INTEGER, INTENT(IN) :: Tu
   INTEGER, INTENT(IN), DIMENSION(*) :: Dtype
   INTEGER, INTENT(IN), DIMENSION(Ntype) :: Typind
   INTEGER, INTENT(IN), DIMENSION(*) :: Lntyp
   INTEGER, INTENT(IN), DIMENSION(*) :: Color
   INTEGER, INTENT(IN), DIMENSION(*) :: Pattrn
   INTEGER, INTENT(IN), DIMENSION(*) :: Symbol
   CHARACTER(20), INTENT(IN), DIMENSION(Nvar) :: Clab
   CHARACTER(80), INTENT(IN) :: Yllab
   CHARACTER(80), INTENT(IN) :: Yrlab
   CHARACTER(80), INTENT(IN) :: Alab
   CHARACTER(240), INTENT(IN) :: Titl
   INTEGER, INTENT(IN) :: Cmptyp
   !
   ! Local variable declarations
   !
   REAL :: alen, amax, amin, lmax, lmin, rmax, rmin, xlen, xpage, ylen, ypage
   INTEGER, DIMENSION(6) :: edate
   INTEGER, DIMENSION(4) :: gbvalf
   INTEGER, DIMENSION(TSMAX) :: gctyp, gtranf, its, itu, lcolor, ldtype, llntyp, lpttrn, lsymbl
   INTEGER, DIMENSION(3) :: gtics
   REAL, DIMENSION(TSMAX) :: gvmax, gvmin
   INTEGER :: gxtyp, i, iclos, iflg1, iflg2, iflg3, iwait, j, loc, n, ncrv, retcod
   INTEGER, DIMENSION(2) :: gytyp
   INTEGER, SAVE :: l0, l1, l4
   REAL, DIMENSION(4) :: plmn, plmx
   REAL, SAVE :: sizel, xphys, yphys
   EXTERNAL gpcurv, gpdatr, gplabl, gpncrv, gpscle, gpsize, gptime, gpvar, gpwctm, gpxlen, hvxlin, &
         & pdnplt, pltone, pstupw, scalit, timadd, zipi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Call routines to make a time series plot.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITION + + +
   !     WINDOW - to make plot in
   !     ARHLOG - type of axis - 1- arith, 2-log
   !     MNLTZO - allow minimum values to be less than zero on plot,
   !              0:no, 1:yes, 2:only to -10% of max, 3:force zero to
   !              middle of plot
   !     ARPCSC - percent of arithmatic scale to use
   !     NVAR   - number of lines to plot
   !     WHICH  - for each line,
   !              1 - left y-axis
   !              2 - right y-axis
   !              3 - auxiliary axis
   !     NPTS   - number of points (number of time steps)
   !     NTYPE  - number of different line types possible
   !     BUFMAX - size of data buffer YX
   !     YX     - data to be plotted
   !     DATE   - start of event (yr,mo,dy,hr,mn,sec)
   !     TS     - time step in TU units
   !     TU     - time units (1-sec, 2-min, 3-hour, 3-day....)
   !     DTYPE  - data type (1 - mean, 2 - point)
   !     CLAB   - array of legends for curves
   !     YLLAB  - left axis label
   !     YRLAB  - right axis label
   !     ALAB   - auxillary axis label
   !     TITL   - title of plot
   !     COLOR  - line colors for each line
   !     LNTYP  - line types for each line
   !     PATTRN - fill pattern for each line
   !     SYMBOL - symbol for each line
   !     CMPTYP - computer type
   !     TYPIND - index of which set of specs to use with this data set

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA sizel, xphys, yphys/0.11, 1.5, 1.5/
   DATA l0, l1, l4/0, 1, 4/

   !     + + + END SPECIFICATIONS + + +

   !     write (99,*) 'ARHLOG,NVAR,NPTS,BUFMAX',ARHLOG,NVAR,NPTS,BUFMAX
   !     write (99,*) 'YX1, 1-5,last 5',(YX(I),I=1,5),(YX(I),I=NPTS-4,NPTS)
   !     write (99,*) 'YX2, 1-5,last 5',(YX(I),I=NPTS+1,NPTS+5),
   !    1                               (YX(I),I=2*NPTS-4,2*NPTS)

   !     set number of curves and variables
   ncrv = Nvar
   CALL gpncrv(ncrv, Nvar)
   loc = 1
   !     save the Y data
   DO i = 1, ncrv
      CALL gpdatr(i, loc, Npts, Yx(loc), retcod)
      IF (Which(i) == 1 .OR. Which(i) == 2) THEN
         !         left or right axis
         gtranf(i) = Arhlog(Which(i))
      ELSE
         !         auxiliary axis, use same as left
         gtranf(i) = Arhlog(1)
      END IF
      CALL gpwctm(i, i)
      loc = loc + Npts
   END DO

   !     save curve info
   DO i = 1, ncrv
      IF (Which(i) == 3) THEN
         gctyp(i) = 3
      ELSE
         gctyp(i) = 1
      END IF

      lsymbl(i) = Symbol(Typind(i))
      llntyp(i) = Lntyp(Typind(i))
      lcolor(i) = Color(Typind(i))
      lpttrn(i) = Pattrn(Typind(i))
      IF (lsymbl(i) > 0 .AND. llntyp(i) == 0) THEN
         !         single points
         ldtype(i) = 2
      ELSE
         !         mean values on a line
         ldtype(i) = 1
      END IF
   END DO

   !     patterns
   CALL gpcurv(gctyp, llntyp, lsymbl, lcolor, lpttrn, Clab)
   !     compute and set data ranges
   lmin = 1.0E30
   lmax = -1.0E30
   rmin = 1.0E30
   rmax = -1.0E30
   amin = 1.0E30
   amax = -1.0E30

   iflg1 = 0
   iflg2 = 0
   iflg3 = 0

   DO i = 1, ncrv
      gvmin(i) = 1.0E30
      gvmax(i) = -1.0E30
      IF (Which(i) == 1) THEN
         !         left y-axis
         DO n = 1, Npts
            j = (i - 1) * Npts + n
            IF (Yx(j) > gvmax(i)) gvmax(i) = Yx(j)
            IF (Yx(j) < gvmin(i)) gvmin(i) = Yx(j)
            IF (Yx(j) > lmax) lmax = Yx(j)

            IF (Yx(j) < lmin) THEN
               !             new min
               IF (Arhlog(Which(i)) == 2 .AND. Yx(j) >= 0.0) THEN
                  !               ignore values <0 with log scale
                  !               new min
                  lmin = Yx(j)
               ELSE
                  !               new min
                  lmin = Yx(j)
               END IF
            END IF
         END DO
         IF (Mnltzo == 0 .AND. lmin < 0.0) THEN
            !           cant allow min less than zero
            lmin = 0.0
         ELSE IF (Mnltzo == 3) THEN
            !           need as much below zero on plot as above
            IF (lmax > abs(lmin) .AND. lmax > 0.0) THEN
               !             set lmin to negative of lmax so zero is plot center
               lmin = -1.0 * lmax
            ELSE IF (lmax < abs(lmin) .AND. lmax > 0.0) THEN
               !             set lmax to negative of lmin so zero is plot center
               lmax = -1.0 * lmin
            ELSE IF (lmax < 0.0) THEN
               !             set lmax to negative of lmin so zero is plot center
               lmax = -1.0 * lmin
            END IF
         END IF
         iflg1 = 1
      ELSE IF (Which(i) == 2) THEN
         !         right y-axis
         DO n = 1, Npts
            j = (i - 1) * Npts + n
            IF (Yx(j) > gvmax(i)) gvmax(i) = Yx(j)
            IF (Yx(j) < gvmin(i)) gvmin(i) = Yx(j)
            IF (Yx(j) > rmax) rmax = Yx(j)

            IF (Yx(j) < rmin) THEN
               !             new min
               IF (Arhlog(Which(i)) == 2 .AND. Yx(j) >= 0.0) THEN
                  !               ignore values <0 with log scale
                  !               new min
                  rmin = Yx(j)
               ELSE
                  !               new min
                  rmin = Yx(j)
               END IF
            END IF
         END DO
         IF (Mnltzo == 0 .AND. rmin < 0.0) THEN
            !           cant allow min less than zero
            rmin = 0.0
         ELSE IF (Mnltzo == 3) THEN
            !           need as much below zero on plot as above
            IF (lmax > abs(lmin) .AND. lmax > 0.0) THEN
               !             set lmin to negative of lmax so zero is plot center
               lmin = -1.0 * lmax
            ELSE IF (lmax < abs(lmin) .AND. lmax > 0.0) THEN
               !             set lmax to negative of lmin so zero is plot center
               lmax = -1.0 * lmin
            ELSE IF (lmax < 0.0) THEN
               !             set lmax to negative of lmin so zero is plot center
               lmax = -1.0 * lmin
            END IF
         END IF
         iflg2 = 1
      ELSE IF (Which(i) == 3) THEN
         !         auxiliary axis
         DO n = 1, Npts
            j = (i - 1) * Npts + n
            IF (Yx(j) > gvmax(i)) gvmax(i) = Yx(j)
            IF (Yx(j) < gvmin(i)) gvmin(i) = Yx(j)
            IF (Yx(j) > amax) amax = Yx(j)
            IF (Yx(j) < amin) amin = Yx(j)
         END DO
         iflg3 = 1
      END IF
   END DO

   !     make sure mins not so small that they ruin plot scaling
   !       change lmin for a more meaningful plot
   IF (lmin < -0.1 * lmax .AND. Mnltzo == 2) lmin = -0.1 * lmax
   !       change rmin for a more meaningful plot
   IF (rmin < -0.1 * rmax .AND. Mnltzo == 2) rmin = -0.1 * rmax
   !       change amin for a more meaningful plot
   IF (amin < -0.1 * amax .AND. Mnltzo == 2) amin = -0.1 * amax

   !     y axis type
   i = 10
   CALL zipi(i, Arhlog(1), gtranf)
   DO i = 1, ncrv
      !         left or right axis
      IF (Which(i) == 1 .OR. Which(i) == 2) gtranf(i) = Arhlog(Which(i))
   END DO
   CALL gpvar(gvmin, gvmax, Which, gtranf, Clab)
   !     WRITE (*,*)'GPVAR: GVMIN,GVMAX,WHICH',GVMIN,GVMAX,WHICH

   gtics(1) = 10
   gtics(2) = 10
   gtics(3) = 2
   CALL zipi(l4, l0, gbvalf)
   !     clip bottom, no connection
   gbvalf(2) = 2

   !     set up axis scaling
   IF (iflg1 == 1) THEN
      !       WRITE (*,*) 'ARHLOG,ARPCSC:',ARHLOG(1),ARPCSC
      CALL scalit(Arhlog(1), lmin, lmax, plmn(1), plmx(1))
      !         min and max must be different
      IF (plmx(1) - plmn(1) < 1.0E-15) plmx(1) = plmx(1) + 1.0E-15
      !         adjust arith scale
      IF (Arhlog(1) == 1) plmx(1) = plmx(1) * Arpcsc / 100.0
   END IF
   IF (iflg2 == 1) THEN
      CALL scalit(Arhlog(2), rmin, rmax, plmn(2), plmx(2))
      !         min and max must be different
      IF (plmx(2) - plmn(2) < 1.0E-15) plmx(2) = plmx(2) + 1.0E-15
      !         adjust arith scale
      IF (Arhlog(2) == 1) plmx(2) = plmx(2) * Arpcsc / 100.0
   END IF
   IF (iflg3 == 1) THEN
      CALL scalit(l1, amin, amax, plmn(3), plmx(3))
      !         min and max must be different
      IF (plmx(3) - plmn(3) < 1.0E-15) plmx(3) = plmx(3) + 1.0E-15
   END IF
   !     WRITE (*,*)'SCALIT: IFLG1,LMIN,LMAX,PLMN1,PLMX1',
   !    1                       IFLG1,LMIN,LMAX,PLMN(1),PLMX(1)
   !     WRITE (*,*)'SCALIT: IFLG2,LMIN,LMAX,PLMN2,PLMX2',
   !    1                       IFLG2,LMIN,LMAX,PLMN(2),PLMX(2)
   !     WRITE (*,*)'SCALIT: IFLG3,LMIN,LMAX,PLMN3,PLMX3',
   !    1                       IFLG3,LMIN,LMAX,PLMN(3),PLMX(3)

   CALL gpscle(plmn, plmx, gtics, gbvalf)
   !     WRITE (*,*)'GPSCLE: GTICS,GBVALF',GTICS,GBVALF

   !     define axes
   gxtyp = 0
   gytyp(1) = 0
   gytyp(2) = 0
   !     assume no aux axis
   alen = 0.0

   DO i = 1, ncrv
      IF (Which(i) == 1) THEN
         gytyp(1) = Arhlog(1)
      ELSE IF (Which(i) == 2) THEN
         gytyp(2) = Arhlog(2)
      ELSE IF (Which(i) == 3) THEN
         alen = 1.0
      END IF
   END DO

   !     WRITE (*,*) 'GPLABL:GXTYP,GYTYP,ALEN',GXTYP,GYTYP,ALEN
   CALL gplabl(gxtyp, gytyp, alen, Yllab, Yrlab, Alab, Titl)
   !     set up times
   !     WRITE (*,*) 'TIMADD'
   CALL timadd(Date, Tu, Ts, Npts, edate)
   !     assume all are mean or total
   CALL zipi(ncrv, Ts, its)
   CALL zipi(ncrv, Tu, itu)
   !     WRITE (*,*) 'GPTIME',NCRV
   CALL gptime(its, itu, Date, edate, ldtype)
   xlen = 7.5
   xpage = 10.0
   ylen = 5.0
   ypage = 8.0
   CALL gpxlen(xlen, xpage, ylen, ypage)
   !     set up sizes
   !     WRITE (*,*) 'GPSIZE',NCRV
   CALL gpsize(sizel, xpage, ypage, xphys, yphys, xlen, ylen, alen)
   !     set up for plot
   !     WRITE (*,*) 'PSTUPW'
   CALL pstupw(Window, retcod)
   IF (Mnltzo == 3) THEN
      !       want zero line through middle of plot
      i = 4
      CALL hvxlin(xlen, ylen, i)
   END IF
   !     make the plot
   !     WRITE (*,*) 'PLTONE'
   CALL pltone
   !     exit from plot, dont wait
   iwait = 0
   IF (Cmptyp/=1) THEN
      !       dont close workstation
      iclos = 0
   ELSE
      !       close workstation on pc
      iclos = 1
   END IF
   CALL pdnplt(Window, iclos, iwait)

END SUBROUTINE qdtmpl


SUBROUTINE qdfdpl(Iplt, Arhlog, Window, Npts, Bufmax, Ntype, Ncrv, Typind, Color, Lntyp, Clab, &
      & Xlab, Yllab, Yrlab, Titl, Devtyp, Devcod, Cmptyp, Yx)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Bufmax
   INTEGER, INTENT(IN) :: Ntype
   INTEGER :: Ncrv
   INTEGER, INTENT(IN) :: Iplt
   INTEGER :: Arhlog
   INTEGER :: Window
   INTEGER, INTENT(IN) :: Npts
   INTEGER, INTENT(IN), DIMENSION(Ncrv) :: Typind
   INTEGER, INTENT(IN), DIMENSION(*) :: Color
   INTEGER, INTENT(IN), DIMENSION(*) :: Lntyp
   CHARACTER(20), DIMENSION(Ntype) :: Clab
   CHARACTER(80) :: Xlab
   CHARACTER(80) :: Yllab
   CHARACTER(80) :: Yrlab
   CHARACTER(240) :: Titl
   INTEGER :: Devtyp
   INTEGER :: Devcod
   INTEGER, INTENT(IN) :: Cmptyp
   REAL, INTENT(IN), DIMENSION(Bufmax) :: Yx
   !
   ! Local variable declarations
   !
   REAL, SAVE :: alen, sizel, xphys, yphys
   CHARACTER(1), SAVE :: blnk
   REAL, DIMENSION(2) :: bound
   REAL :: c, clog, cr, lmax, lmin, r, xlen, xpage, ylen, ypage
   REAL, DIMENSION(35) :: class, cpcta, suma
   INTEGER :: cnuma, gxtyp, i, i1, iclos, iexp, ii, indx, ipos, iwait, j, l, n, nci, ncim1, nvar, &
         & retcod, tnum
   INTEGER, DIMENSION(TSMAX) :: cnumb, gcolor, gctyp, glntyp, gpatrn, gsymbl, gtranf, which
   REAL, DIMENSION(TSMAX, 35) :: cpctb, sumb
   REAL, EXTERNAL :: gausex
   INTEGER, DIMENSION(4) :: gbvalf, gtics
   REAL, DIMENSION(TSMAX) :: gvmax, gvmin
   INTEGER, DIMENSION(2) :: gytyp
   REAL, DIMENSION(400) :: lyx
   INTEGER, DIMENSION(35) :: numa
   INTEGER, DIMENSION(TSMAX, 35) :: numb
   CHARACTER(1), DIMENSION(20, TSMAX) :: olab
   REAL, DIMENSION(4) :: plmn, plmx
   EXTERNAL gpcurv, gpdatr, gplabl, gplbxb, gpncrv, gpscle, gpsize, gpvar, gpwcxy, gpxlen, pdnplt, &
         & pltone, pstupw, scalit, zipc, zipi, zipr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Plot a flow duration curve using DISSPLA/GKS graphics.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     IPLT   - number of plot (8 - flow dur, 10 - recess dur)
   !     ARHLOG - type of y-axis, 1- arith, 2- log
   !     WINDOW - to make plot in
   !     NPTS   - number of points in PTS to plot
   !     BUFMAX - size of data array
   !     NTYPE  - number of different types of lines possible to plot
   !     NCRV   - number of curves desired on plot
   !     COLOR  - array of colors for plot
   !     LNTYP  - array of line types for plot
   !     CLAB   - array of legends for curves
   !     XLAB   - X-axis label
   !     YLLAB  - left axis label
   !     YRLAB  - right axis label
   !     TITL   - title of plot
   !     YX     - values to be plotted
   !     DEVTYP - device type
   !     DEVCOD - device code
   !     CMPTYP - computer type code
   !     TYPIND - index of which set of specs to use with this data set

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA sizel, xphys, yphys, alen/0.12, 2.5, 1.5, 0.0/
   DATA blnk/" "/

   !     + + + END SPECIFICATIONS + + +

   i1 = 1

   nvar = Ncrv + 1
   CALL gpncrv(Ncrv, nvar)

   !     WRITE(99,*)'IN QDFDPL, IPLT',IPLT
   IF (Iplt == 8) THEN
      !       determine bounds for duration analysis
      lmin = 1.0E6
      lmax = 1000
      DO i = 1, Npts
         IF (Yx(i) < lmin) lmin = Yx(i)
         IF (Yx(i) > lmax) lmax = Yx(i)
      END DO
      iexp = int(alog10(lmax))
      bound(2) = 10.0**(iexp + 1)
      IF (lmin <= 0.0) lmin = lmax / 1000.0
      iexp = int(alog10(lmin))
      bound(1) = 10.0**(iexp)
      !       set up class intervals
      cr = (bound(1) / bound(2))**(1.0 / 33.0)
      class(1) = 0.0
      class(2) = bound(1)
      class(35) = bound(2)
      DO n = 1, 32
         i = 35 - n
         class(i) = class(i + 1) * cr
      END DO

      !       round off class intervals
      DO i = 2, 35
         c = class(i)
         clog = alog10(c) + 0.001
         IF (clog < 0.0) clog = clog - 1
         l = int(clog)
         l = l - 1
         c = (c / (10.0**l)) + 0.5
         class(i) = (int(c)) * (10.0**l)
      END DO
      nci = 35
   ELSE
      !       set intervals from 0.0 to 1.0 for recession duration
      class(1) = 0.0
      class(21) = 1.0
      DO i = 1, 19
         class(i + 1) = 0.05 * i
      END DO
      nci = 21
   END IF

   i = 0
   CALL zipi(nci, i, numa)
   CALL zipi(TSMAX * nci, i, numb)
   r = 0.0
   CALL zipr(nci, r, suma)
   CALL zipr(TSMAX * nci, r, sumb)

   !     begin loop to fill class intervals.
   DO n = 1, Npts
      i = nci + 1
      Loop_2_1: DO
         i = i - 1
         IF (Yx(n) >= class(i) .OR. i <= 1) THEN
            numa(i) = numa(i) + 1
            suma(i) = suma(i) + Yx(n)
            EXIT Loop_2_1
         END IF
      END DO Loop_2_1
   END DO

   tnum = 0
   DO i = 1, nci
      tnum = tnum + numa(i)
   END DO
   cnuma = tnum
   cpcta(1) = 100.0
   DO i = 1, nci
      IF (numa(i) > 0) suma(i) = suma(i) / real(numa(i))
      IF (i > 1) cnuma = cnuma - numa(i - 1)
      cpcta(i) = 100.0 * real(cnuma) / real(tnum)
      !       WRITE(99,*)'NUMA,SUMA,CNUMA,TNUM,CPCTA',
      !    1                NUMA(I),SUMA(I),CNUMA,TNUM,CPCTA(I)
   END DO

   ncim1 = nci - 1
   DO i = 1, ncim1
      !       Y data
      lyx(i) = class(i + 1)
      !       X data, simulated
      lyx(i + ncim1) = -gausex(0.01 * cpcta(i + 1))
   END DO

   IF (Ncrv >= 2) THEN
      DO ii = 1, Ncrv - 1
         DO n = 1, Npts
            !           do remaining variables
            j = nci + 1
            Loop_3_2: DO
               j = j - 1
               IF (Yx((ii * Npts) + n) >= class(j) .OR. j <= 1) THEN
                  numb(ii, j) = numb(ii, j) + 1
                  sumb(ii, j) = sumb(ii, j) + Yx((ii * Npts) + n)
                  EXIT Loop_3_2
               END IF
            END DO Loop_3_2
         END DO

         cnumb(ii) = tnum
         cpctb(ii, 1) = 100.0
         DO i = 1, nci
            IF (numb(ii, i) > 0) sumb(ii, i) = sumb(ii, i) / real(numb(ii, i))
            IF (i > 1) cnumb(ii) = cnumb(ii) - numb(ii, i - 1)
            cpctb(ii, i) = 100.0 * real(cnumb(ii)) / real(tnum)
            !           WRITE(99,*)'NUMB,SUMB,CNUMB,TNUM,CPCTB',
            !    1                  NUMB(II,I),SUMB(II,I),CNUMB(II),TNUM,CPCTB(II,I)
         END DO

         DO i = 1, ncim1
            !           X data, observed
            lyx(i + ((ii + 1) * ncim1)) = -gausex(0.01 * cpctb(ii, i + 1))
         END DO
      END DO
   END IF

   !     save the y data
   ipos = 1
   indx = 1
   CALL gpdatr(indx, ipos, ncim1, lyx(ipos), retcod)

   DO i = 1, Ncrv
      !       save the x data
      indx = indx + 1
      ipos = ipos + ncim1
      CALL gpdatr(indx, ipos, ncim1, lyx(ipos), retcod)
      !       save where the data went for this curve
      CALL gpwcxy(i, i1, indx)
      !       set curve info
      !       xy plot
      gctyp(i) = 6
      !       no symbols
      gsymbl(i) = 0
      !       no pattern
      gpatrn(i) = 0
      !       save curve specs in local array
      glntyp(i) = Lntyp(Typind(i))
      gcolor(i) = Color(Typind(i))
   END DO
   CALL gpcurv(gctyp, glntyp, gsymbl, gcolor, gpatrn, Clab)

   !     set up y axis scaling for class interval data
   gvmin(1) = lyx(1)
   gvmax(1) = lyx(ncim1)
   gtranf(1) = Arhlog
   which(1) = 1
   DO i = 2, Ncrv
      which(i) = 4
      gvmin(i) = lyx(i * ncim1)
      gvmax(i) = lyx(((i - 1) * ncim1) + 1)
      gtranf(i) = 1
   END DO
   CALL zipc(20 * TSMAX, blnk, olab)
   CALL gpvar(gvmin, gvmax, which, gtranf, olab)

   !     make sure gvmin not so small that it ruins plot scaling
   !       change gvmin for a more meaningful plot
   IF (gvmin(1) < -0.1 * gvmax(1)) gvmin(1) = -0.1 * gvmax(1)
   !     scale data, y axis
   CALL scalit(Arhlog, gvmin(1), gvmax(1), plmn(1), plmx(1))
   IF (plmx(1) - plmn(1) < 1.0E-15) plmx(1) = plmx(1) + 1.0E-15
   gtics(1) = 10
   !     x axis
   plmn(4) = -3.0
   plmx(4) = 3.0
   gtics(4) = 10
   CALL zipi(4, 1, gbvalf)
   !     write(99,*) 'PLMN:',PLMN
   !     write(99,*) 'PLMX:',PLMX
   !     write(99,*) 'WHICH',WHICH
   !     write(99,*) 'GVMIN',GVMIN
   !     write(99,*) 'GVMAX',GVMAX
   CALL gpscle(plmn, plmx, gtics, gbvalf)

   !     define axes, x is probability percent
   gxtyp = 6
   IF (Iplt == 8) THEN
      !       log scale
      gytyp(1) = 2
   ELSE
      !       arith scale
      gytyp(1) = 1
   END IF
   gytyp(2) = 0
   CALL gplabl(gxtyp, gytyp, alen, Yllab, Yrlab, Clab, Titl)
   CALL gplbxb(Xlab)

   xlen = 5.0
   xpage = 10.0
   ylen = 5.0
   ypage = 8.0
   CALL gpxlen(xlen, xpage, ylen, ypage)
   !     set up sizes
   CALL gpsize(sizel, xpage, ypage, xphys, yphys, xlen, ylen, alen)

   !     make the plot
   CALL pstupw(Window, retcod)
   CALL pltone
   iwait = 0
   IF (Cmptyp/=1) THEN
      !       dont close workstation
      iclos = 0
   ELSE
      !       close workstation on pc
      iclos = 1
   END IF
   CALL pdnplt(Window, iclos, iwait)

END SUBROUTINE qdfdpl


SUBROUTINE pltxxx(Pltdev, Winscr, Windim, Devfil, Devcod, Cmptyp, Winact, Pltcnt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Pltdev
   INTEGER, INTENT(IN) :: Winscr
   REAL, DIMENSION(4) :: Windim
   INTEGER, INTENT(INOUT) :: Devfil
   INTEGER :: Devcod
   INTEGER :: Cmptyp
   INTEGER, INTENT(OUT) :: Winact
   INTEGER, INTENT(OUT) :: Pltcnt
   !
   ! Local variable declarations
   !
   INTEGER, SAVE :: curcnt
   CHARACTER(64) :: fname
   INTEGER :: i
   EXTERNAL anprgt, getfun, gpdevc, gpmtfl, gpxloc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     figure out where plot is going and set things up

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     PLTDEV - plot device
   !     WINSCR - current window open on screen
   !     WINDIM - window dimension array
   !     DEVFIL - device file for plot
   !     DEVCOD - device code
   !     CMPTYP - computer type
   !     WINACT - window where this plot is going
   !     PLTCNT - current plot count

   !     + + + SAVES + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA curcnt/0/

   !     + + + END SPECIFICATIONS + + +

   !     what device code
   i = 39 + Pltdev
   CALL anprgt(i, Devcod)
   !     set device type and code
   CALL gpdevc(Pltdev, Devcod)
   !     what type computer
   i = 1
   CALL anprgt(i, Cmptyp)
   IF (Cmptyp == 5 .AND. Pltdev >= 2) THEN
      !       file unit for plotter, laser, or meta file on aviion
      IF (Devfil == 0) THEN
         i = 1
         CALL getfun(i, Devfil)
      END IF
      curcnt = curcnt + 1
      fname = "gksplt.out"
      IF (curcnt <= 9) THEN
         WRITE(fname(11:11), FMT = "(I1)") curcnt
      ELSE IF (curcnt <= 99) THEN
         WRITE(fname(11:12), FMT = "(I2)") curcnt
      ELSE
         WRITE(fname(11:13), FMT = "(I3)") curcnt
      END IF
      OPEN(UNIT = Devfil, FILE=fname, ERR=50, IOSTAT=i)
      GOTO 100
      50 WRITE(99, *) "HSXPLT, ERROR OPENING AVIION PRINTER:", i
      Devfil = 0
      !       put printer in plot common
      100 CALL gpmtfl(Devfil)
      !       dummy window for hard copy
      Winact = 9
   ELSE
      !       window for this plot on screen
      Winact = Winscr
      !       send window dimensions to graphics routines
      CALL gpxloc(Windim)
   END IF

   Pltcnt = curcnt

END SUBROUTINE pltxxx


SUBROUTINE layplt(Nvar, Npts, Ntype, Bufmax, Which, Yx, Dtype, Lntyp, Color, Pattrn, Symbol, Clab)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nvar
   INTEGER, INTENT(IN) :: Bufmax
   INTEGER, INTENT(IN) :: Npts
   INTEGER :: Ntype
   INTEGER, INTENT(INOUT), DIMENSION(Nvar) :: Which
   REAL, INTENT(INOUT), DIMENSION(Bufmax) :: Yx
   INTEGER, INTENT(INOUT), DIMENSION(Nvar) :: Dtype
   INTEGER, INTENT(INOUT), DIMENSION(Nvar) :: Lntyp
   INTEGER, INTENT(INOUT), DIMENSION(Nvar) :: Color
   INTEGER, INTENT(INOUT), DIMENSION(Nvar) :: Pattrn
   INTEGER, INTENT(INOUT), DIMENSION(Nvar) :: Symbol
   CHARACTER(20), INTENT(INOUT), DIMENSION(Nvar) :: Clab
   !
   ! Local variable declarations
   !
   INTEGER :: i, j, loc, tcolor, tdtype, tlntyp, tpattr, tsymbo, twhich
   CHARACTER(20) :: tclab
   REAL, DIMENSION(5000) :: tyx
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     arrange plot layers so that observed is plotted last.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NVAR   - number of lines to plot
   !     WHICH  - for each line,
   !              1 - left y-axis
   !              2 - right y-axis
   !              3 - auxiliary axis
   !     NPTS   - number of points (number of time steps)
   !     NTYPE  - number of different line types possible
   !     BUFMAX - size of data buffer YX
   !     YX     - data to be plotted
   !     DTYPE  - data type (1 - mean, 2 - point)
   !     CLAB   - array of legends for curves
   !     COLOR  - line colors for each line
   !     LNTYP  - line types for each line
   !     PATTRN - fill pattern for each line
   !     SYMBOL - symbol for each line

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   !     store last variable values in temp vars
   i = Nvar
   twhich = Which(i)
   tdtype = Dtype(i)
   tcolor = Color(i)
   tlntyp = Lntyp(i)
   tpattr = Pattrn(i)
   tsymbo = Symbol(i)
   tclab = Clab(i)

   loc = (Npts * (Nvar - 1)) + 1
   DO j = 1, Npts
      tyx(j) = Yx(loc)
      loc = loc + 1
   END DO

   !     move first (obs) values to last spot
   Which(i) = Which(1)
   Dtype(i) = Dtype(1)
   Color(i) = Color(1)
   Lntyp(i) = Lntyp(1)
   Pattrn(i) = Pattrn(1)
   Symbol(i) = Symbol(1)
   Clab(i) = Clab(1)

   loc = (Npts * (Nvar - 1)) + 1
   DO j = 1, Npts
      Yx(loc) = Yx(j)
      loc = loc + 1
   END DO

   !     move temp vars to first spot
   Which(1) = twhich
   Dtype(1) = tdtype
   Color(1) = tcolor
   Lntyp(1) = tlntyp
   Pattrn(1) = tpattr
   Symbol(1) = tsymbo
   Clab(1) = tclab

   DO j = 1, Npts
      Yx(j) = tyx(j)
   END DO

END SUBROUTINE layplt


SUBROUTINE qdxypt(Iplt, Arhlog, Window, Npts, Nvar, Bufmax, Yx, Clab, Xlab, Yllab, Yrlab, Titl, &
      & Devtyp, Devcod, Gsymbl, Gcolor, Glntyp, Cmptyp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Bufmax
   INTEGER, INTENT(IN) :: Iplt
   INTEGER, INTENT(IN), DIMENSION(2) :: Arhlog
   INTEGER :: Window
   INTEGER :: Npts
   INTEGER :: Nvar
   REAL, DIMENSION(Bufmax) :: Yx
   CHARACTER(20), DIMENSION(*) :: Clab
   CHARACTER(80) :: Xlab
   CHARACTER(80) :: Yllab
   CHARACTER(80) :: Yrlab
   CHARACTER(240) :: Titl
   INTEGER :: Devtyp
   INTEGER :: Devcod
   INTEGER, DIMENSION(*) :: Gsymbl
   INTEGER, DIMENSION(*) :: Gcolor
   INTEGER, DIMENSION(*) :: Glntyp
   INTEGER, INTENT(IN) :: Cmptyp
   !
   ! Local variable declarations
   !
   REAL, SAVE :: alen, sizel, xlen, xpage, xphys, ylen, ypage, yphys
   INTEGER, DIMENSION(2) :: axtyp, gytyp
   CHARACTER(1), SAVE :: blnk
   INTEGER, DIMENSION(4) :: gbvalf, gtics
   INTEGER, DIMENSION(TSMAX) :: gctyp, gpatrn, gtranf, which
   REAL, DIMENSION(TSMAX) :: gvmax, gvmin
   INTEGER :: gxtyp, i, iclos, indx, ipos, iwait, j, k, n, ncrv, retcod
   CHARACTER(1), DIMENSION(20, TSMAX) :: olab
   REAL, DIMENSION(4) :: plmn, plmx
   REAL :: xmax, xmin, ymax, ymin
   EXTERNAL gpcurv, gpdatr, gplabl, gplbxb, gpncrv, gpscle, gpsize, gpvar, gpwcxy, pdnplt, pltone, &
         & pstupw, scalit, zipc, zipi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Call graphics routines to make an x-y plot.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITION + + +
   !     IPLT   - number of plot
   !     ARHLOG - type of axis - 1- arith, 2-log, 1-Y,2-X
   !     WINDOW - to make plot in
   !     NPTS   - number of points in PTS to plot
   !     NVAR   - number of variables
   !     BUFMAX - size of data array
   !     YX     - values to be plotted
   !     CLAB   - array of legends for curves
   !     XLAB   - X-axis label
   !     YLLAB  - left axis label
   !     YRLAB  - right axis label
   !     TITL   - title of plot
   !     DEVTYP - device type
   !     DEVCOD - device code
   !     CMPTYP - computer type code
   !     GSYMBL - array of symbol types
   !     GCOLOR - array of colors
   !     GLNTYP - array of line types

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA sizel, xpage, ypage, xphys, yphys, xlen, ylen, alen/0.12, 10.0, 8.0, 2.5, 1.5, 5.0, 5.0, &
         & 0.0/
   DATA blnk/" "/

   !     + + + END SPECIFICATIONS + + +

   WRITE(99, *) "ARHLOG(1-2),NVAR,NPTS,BUFMAX", Arhlog, Nvar, Npts, Bufmax
   !     WRITE (99,*) 'YX1, 1-5,last 5',(YX(I),I=1,5),(YX(I),I=NPTS-4,NPTS)
   !     WRITE (99,*) 'YX2, 1-5,last 5',(YX(I),I=NPTS+1,NPTS+5),
   !    1                               (YX(I),I=2*NPTS-4,2*NPTS)

   !     set axes types
   axtyp(1) = Arhlog(1)
   axtyp(2) = Arhlog(2)

   !     number of curves and variables
   ncrv = Nvar / 2
   CALL gpncrv(ncrv, Nvar)
   ipos = 1
   indx = 1
   DO i = 1, ncrv
      !       save the Y data
      CALL gpdatr(indx, ipos, Npts, Yx(ipos), retcod)
      !       y data transformations
      gtranf(indx) = axtyp(1)
      ipos = ipos + Npts
      indx = indx + 1
      !       save the X data
      CALL gpdatr(indx, ipos, Npts, Yx(ipos), retcod)
      !       x data trnsformations
      gtranf(indx) = axtyp(2)
      !       save where the data went
      CALL gpwcxy(i, indx - 1, indx)
      ipos = ipos + Npts
      indx = indx + 1
   END DO

   !     set curve info
   DO i = 1, ncrv
      !       xy plot
      gctyp(i) = 6
      !       no pattern
      gpatrn(i) = 0
   END DO
   CALL gpcurv(gctyp, Glntyp, Gsymbl, Gcolor, gpatrn, Clab)

   !     set data ranges and scaling
   DO i = 1, ncrv
      j = 1 + 2 * (i - 1)
      which(j) = 1
      which(j + 1) = 4
   END DO

   DO i = 1, Nvar
      gvmin(i) = 1.0E30
      gvmax(i) = -1.0E30
   END DO

   ymax = -1.0E30
   ymin = 1.0E30
   xmax = -1.0E30
   xmin = 1.0E30
   DO n = 1, ncrv
      DO i = 1, Npts
         j = 2 * Npts * (n - 1) + i
         k = 1 + (n - 1) * 2
         IF (Yx(j) > gvmax(k)) gvmax(k) = Yx(j)
         IF (Yx(j) < gvmin(k)) gvmin(k) = Yx(j)
         IF (Yx(j) > ymax) ymax = Yx(j)
         IF (Yx(j) < ymin) ymin = Yx(j)
         j = j + Npts
         k = k + 1
         IF (Yx(j) > gvmax(k)) gvmax(k) = Yx(j)
         IF (Yx(j) < gvmin(k)) gvmin(k) = Yx(j)
         IF (Yx(j) > xmax) xmax = Yx(j)
         IF (Yx(j) < xmin) xmin = Yx(j)
      END DO
   END DO

   CALL zipc(20 * TSMAX, blnk, olab)
   !     set up axes scaling
   CALL gpvar(gvmin, gvmax, which, gtranf, olab)
   !     scale data, Y then X
   CALL scalit(axtyp(1), ymin, ymax, plmn(1), plmx(1))
   IF (plmx(1) - plmn(1) < 1.0E-15) plmx(1) = plmx(1) + 1.0E-15
   IF (abs(plmn(1)) > plmx(1)) THEN
      !       only happens when min val is larger negative, adjust max val
      plmx(1) = abs(plmn(1))
   ELSE IF (plmn(1) < 0.0) THEN
      !       min val is smaller negative, adjust min val
      plmn(1) = -plmx(1)
   END IF
   gtics(1) = 10
   CALL scalit(axtyp(2), xmin, xmax, plmn(4), plmx(4))
   IF (plmx(4) - plmn(4) < 1.0E-15) plmx(4) = plmx(4) + 1.0E-15
   IF (Iplt == 5) THEN
      !       one tic for each month
      gtics(4) = 13
      plmx(4) = 13.0
   ELSE
      gtics(4) = 10
   END IF
   CALL zipi(4, 0, gbvalf)
   !     write(99,*) 'PLMN:',PLMN
   !     write(99,*) 'PLMX:',PLMX
   !     write(99,*) 'WHICH',WHICH
   !     write(99,*) 'YMIN:',YMIN,YMAX
   CALL gpscle(plmn, plmx, gtics, gbvalf)

   !     define axes
   gxtyp = axtyp(2)
   gytyp(1) = axtyp(1)
   gytyp(2) = 0
   CALL gplabl(gxtyp, gytyp, alen, Yllab, Yrlab, Clab, Titl)
   CALL gplbxb(Xlab)

   !     set up sizes
   CALL gpsize(sizel, xpage, ypage, xphys, yphys, xlen, ylen, alen)

   !     make the plot
   CALL pstupw(Window, retcod)
   CALL pltone
   iwait = 0
   IF (Cmptyp/=1) THEN
      !       dont close workstation
      iclos = 0
   ELSE
      !       close workstation on pc
      iclos = 1
   END IF
   CALL pdnplt(Window, iclos, iwait)

END SUBROUTINE qdxypt


SUBROUTINE qdbrpl(Window, Arhlog, Mnltzo, Arpcsc, Nvar, Which, Npts, Ntype, Bufmax, Yx, Date, Ts, &
      & Tu, Dtype, Typind, Lntyp, Color, Pattrn, Symbol, Clab, Yllab, Yrlab, Alab, Titl, &
      & Cmptyp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Nvar
   INTEGER, INTENT(IN) :: Ntype
   INTEGER, INTENT(IN) :: Bufmax
   INTEGER :: Window
   INTEGER, DIMENSION(2) :: Arhlog
   INTEGER, INTENT(IN) :: Mnltzo
   REAL, INTENT(IN) :: Arpcsc
   INTEGER, DIMENSION(Nvar) :: Which
   INTEGER :: Npts
   REAL, DIMENSION(Bufmax) :: Yx
   INTEGER, DIMENSION(6) :: Date
   INTEGER :: Ts
   INTEGER :: Tu
   INTEGER, DIMENSION(*) :: Dtype
   INTEGER, INTENT(IN), DIMENSION(Ntype) :: Typind
   INTEGER, INTENT(IN), DIMENSION(*) :: Lntyp
   INTEGER, INTENT(IN), DIMENSION(*) :: Color
   INTEGER, INTENT(IN), DIMENSION(*) :: Pattrn
   INTEGER, INTENT(IN), DIMENSION(*) :: Symbol
   CHARACTER(20), DIMENSION(Nvar) :: Clab
   CHARACTER(80) :: Yllab
   CHARACTER(80) :: Yrlab
   CHARACTER(80) :: Alab
   CHARACTER(240) :: Titl
   INTEGER, INTENT(IN) :: Cmptyp
   !
   ! Local variable declarations
   !
   REAL :: alen, amax, amin, botom, lmax, lmin, rmax, rmax1, rmin, xlen, xpage, ylen, ymlen, ypage
   INTEGER, DIMENSION(6) :: edate
   INTEGER, DIMENSION(4) :: gbvalf
   INTEGER, DIMENSION(TSMAX) :: gctyp, gtranf, its, itu, lcolor, ldtype, llntyp, lpttrn, lsymbl
   INTEGER, DIMENSION(3) :: gtics
   REAL, DIMENSION(TSMAX) :: gvmax, gvmin
   INTEGER :: gxtyp, i, iclos, iflg1, iflg2, iflg3, iwait, j, lftrt, lnpts, loc, maxy, miny, n, &
         & ncrv, retcod
   INTEGER, DIMENSION(2) :: gytyp
   INTEGER, SAVE :: l0, l1, l4
   REAL, DIMENSION(4) :: plmn, plmx
   REAL, SAVE :: sizel, xphys, yphys
   EXTERNAL araxis, auxaxe, gpcurv, gpdatr, gplabl, gpncrv, gpscle, gpsize, gptime, gpvar, gpwctm, &
         & gpxlen, gschh, gsfaci, gsln, gsplci, gspmci, gstxci, gstxp, legndc, matchl, pdnplt, &
         & pltitl, pstupw, rhtbdr, scalit, timadd, tmaxis, tmcrvm, zipi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Call routines to make a bar plot comparing time-series.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WINDOW - to make plot in
   !     ARHLOG - type of axis - 1- arith, 2-log
   !     MNLTZO - allow minimum values to be less than zero on plot,
   !              0:no, 1:yes, 2:only to -10% of max
   !     ARPCSC - percent of arithmatic scale to use
   !     NVAR   - number of lines to plot
   !     WHICH  - for each line,
   !              1 - left y-axis
   !              2 - right y-axis
   !              3 - auxiliary axis
   !     NPTS   - number of points (number of time steps)
   !     NTYPE  - number of different line types possible
   !     BUFMAX - size of data buffer YX
   !     YX     - data to be plotted
   !     DATE   - start of event (yr,mo,dy,hr,mn,sec)
   !     TS     - time step in TU units
   !     TU     - time units (1-sec, 2-min, 3-hour, 3-day....)
   !     DTYPE  - data type (1 - mean, 2 - point)
   !     CLAB   - array of legends for curves
   !     YLLAB  - left axis label
   !     YRLAB  - right axis label
   !     ALAB   - auxillary axis label
   !     TITL   - title of plot
   !     COLOR  - line colors for each line
   !     LNTYP  - line types for each line
   !     PATTRN - fill pattern for each line
   !     SYMBOL - symbol for each line
   !     CMPTYP - computer type
   !     TYPIND - index of which set of specs to use with this data set

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA sizel, xphys, yphys/0.11, 1.5, 1.5/
   DATA l0, l1, l4/0, 1, 4/

   !     + + + END SPECIFICATIONS + + +

   !     write (99,*) 'ARHLOG,NVAR,NPTS,BUFMAX',ARHLOG,NVAR,NPTS,BUFMAX
   !     write (99,*) 'YX1, 1-5,last 5',(YX(I),I=1,5),(YX(I),I=NPTS-4,NPTS)
   !     write (99,*) 'YX2, 1-5,last 5',(YX(I),I=NPTS+1,NPTS+5),
   !    1                               (YX(I),I=2*NPTS-4,2*NPTS)

   !     set number of curves and variables
   ncrv = Nvar
   CALL gpncrv(ncrv, Nvar)
   loc = 1
   !     save the Y data
   DO i = 1, ncrv
      CALL gpdatr(i, loc, Npts, Yx(loc), retcod)
      IF (Which(i) == 1 .OR. Which(i) == 2) THEN
         !         left or right axis
         gtranf(i) = Arhlog(Which(i))
      ELSE
         !         auxiliary axis, use same as left
         gtranf(i) = Arhlog(1)
      END IF
      CALL gpwctm(i, i)
      loc = loc + Npts
   END DO

   !     save curve info
   DO i = 1, ncrv
      IF (Which(i) == 3) THEN
         gctyp(i) = 3
      ELSE
         gctyp(i) = 1
      END IF

      lsymbl(i) = Symbol(Typind(i))
      llntyp(i) = Lntyp(Typind(i))
      lcolor(i) = Color(Typind(i))
      lpttrn(i) = Pattrn(Typind(i))
      IF (lsymbl(i) > 0 .AND. llntyp(i) == 0) THEN
         !         single points
         ldtype(i) = 2
      ELSE
         !         mean values on a line
         ldtype(i) = 1
      END IF
   END DO

   !     patterns
   CALL gpcurv(gctyp, llntyp, lsymbl, lcolor, lpttrn, Clab)
   !     compute and set data ranges
   lmin = 1.0E30
   lmax = -1.0E30
   rmin = 1.0E30
   rmax = -1.0E30
   amin = 1.0E30
   amax = -1.0E30

   iflg1 = 0
   iflg2 = 0
   iflg3 = 0

   DO i = 1, ncrv
      gvmin(i) = 1.0E30
      gvmax(i) = -1.0E30
      IF (Which(i) == 1) THEN
         !         left y-axis
         DO n = 1, Npts
            j = (i - 1) * Npts + n
            IF (Yx(j) > gvmax(i)) gvmax(i) = Yx(j)
            IF (Yx(j) < gvmin(i)) gvmin(i) = Yx(j)
            IF (Yx(j) > lmax) lmax = Yx(j)

            IF (Yx(j) < lmin) THEN
               !             new min
               IF (Arhlog(1) == 2 .AND. Yx(j) >= 0.0) THEN
                  !               ignore values <0 with log scale
                  !               new min
                  lmin = Yx(j)
               ELSE
                  !               new min
                  lmin = Yx(j)
               END IF
            END IF
         END DO
         !           cant allow min less than zero
         IF (Mnltzo == 0 .AND. lmin < 0.0) lmin = 0.0
         iflg1 = 1
      ELSE IF (Which(i) == 2) THEN
         !         right y-axis
         DO n = 1, Npts
            j = (i - 1) * Npts + n
            IF (Yx(j) > gvmax(i)) gvmax(i) = Yx(j)
            IF (Yx(j) < gvmin(i)) gvmin(i) = Yx(j)
            IF (Yx(j) > rmax) rmax = Yx(j)

            IF (Yx(j) < rmin) THEN
               !             new min
               IF (Arhlog(2) == 2 .AND. Yx(j) >= 0.0) THEN
                  !               ignore values <0 with log scale
                  !               new min
                  rmin = Yx(j)
               ELSE
                  !               new min
                  rmin = Yx(j)
               END IF
            END IF
         END DO
         !           cant allow min less than zero
         IF (Mnltzo == 0 .AND. rmin < 0.0) rmin = 0.0
         iflg2 = 1
      ELSE IF (Which(i) == 3) THEN
         !         auxiliary axis
         DO n = 1, Npts
            j = (i - 1) * Npts + n
            IF (Yx(j) > gvmax(i)) gvmax(i) = Yx(j)
            IF (Yx(j) < gvmin(i)) gvmin(i) = Yx(j)
            IF (Yx(j) > amax) amax = Yx(j)
            IF (Yx(j) < amin) amin = Yx(j)
         END DO
         iflg3 = 1
      END IF
   END DO

   !     make sure mins not so small that they ruin plot scaling
   !       change lmin for a more meaningful plot
   IF (lmin < -0.1 * lmax .AND. Mnltzo == 2) lmin = -0.1 * lmax
   !       change rmin for a more meaningful plot
   IF (rmin < -0.1 * rmax .AND. Mnltzo == 2) rmin = -0.1 * rmax
   !       change amin for a more meaningful plot
   IF (amin < -0.1 * amax .AND. Mnltzo == 2) amin = -0.1 * amax

   !     y axis type
   i = 10
   CALL zipi(i, Arhlog(1), gtranf)
   DO i = 1, ncrv
      !         left or right axis
      IF (Which(i) == 1 .OR. Which(i) == 2) gtranf(i) = Arhlog(Which(i))
   END DO
   CALL gpvar(gvmin, gvmax, Which, gtranf, Clab)
   !     WRITE (*,*)'GPVAR: GVMIN,GVMAX,WHICH',GVMIN,GVMAX,WHICH

   gtics(1) = 10
   gtics(2) = 10
   gtics(3) = 2
   CALL zipi(l4, l0, gbvalf)
   !     clip bottom, no connection
   gbvalf(2) = 2

   !     set up axis scaling
   IF (iflg1 == 1) THEN
      !       WRITE (*,*) 'ARHLOG,ARPCSC:',ARHLOG,ARPCSC
      CALL scalit(Arhlog(1), lmin, lmax, plmn(1), plmx(1))
      !         min and max must be different
      IF (plmx(1) - plmn(1) < 1.0E-15) plmx(1) = plmx(1) + 1.0E-15
      !         adjust arith scale
      IF (Arhlog(1) == 1) plmx(1) = plmx(1) * Arpcsc / 100.0
   END IF
   IF (iflg2 == 1) THEN
      CALL scalit(Arhlog(2), rmin, rmax, plmn(2), plmx(2))
      !         min and max must be different
      IF (plmx(2) - plmn(2) < 1.0E-15) plmx(2) = plmx(2) + 1.0E-15
      !         adjust arith scale
      IF (Arhlog(2) == 1) plmx(2) = plmx(2) * Arpcsc / 100.0
   END IF
   IF (iflg3 == 1) THEN
      CALL scalit(l1, amin, amax, plmn(3), plmx(3))
      !         min and max must be different
      IF (plmx(3) - plmn(3) < 1.0E-15) plmx(3) = plmx(3) + 1.0E-15
   END IF
   !     WRITE (*,*)'SCALIT: IFLG1,LMIN,LMAX,PLMN1,PLMX1',
   !    1                       IFLG1,LMIN,LMAX,PLMN(1),PLMX(1)
   !     WRITE (*,*)'SCALIT: IFLG2,LMIN,LMAX,PLMN2,PLMX2',
   !    1                       IFLG2,LMIN,LMAX,PLMN(2),PLMX(2)
   !     WRITE (*,*)'SCALIT: IFLG3,LMIN,LMAX,PLMN3,PLMX3',
   !    1                       IFLG3,LMIN,LMAX,PLMN(3),PLMX(3)

   CALL gpscle(plmn, plmx, gtics, gbvalf)
   !     WRITE (*,*)'GPSCLE: GTICS,GBVALF',GTICS,GBVALF

   !     define axes
   gxtyp = 0
   gytyp(1) = 0
   gytyp(2) = 0
   !     assume no aux axis
   alen = 0.0

   DO i = 1, ncrv
      IF (Which(i) == 1) THEN
         gytyp(1) = Arhlog(1)
      ELSE IF (Which(i) == 2) THEN
         gytyp(2) = Arhlog(2)
      ELSE IF (Which(i) == 3) THEN
         alen = 1.0
      END IF
   END DO

   !     WRITE (*,*) 'GPLABL:GXTYP,GYTYP,ALEN',GXTYP,GYTYP,ALEN
   CALL gplabl(gxtyp, gytyp, alen, Yllab, Yrlab, Alab, Titl)
   !     set up times
   !     WRITE (*,*) 'TIMADD'
   CALL timadd(Date, Tu, Ts, Npts, edate)
   !     assume all are mean or total
   CALL zipi(ncrv, Ts, its)
   CALL zipi(ncrv, Tu, itu)
   !     WRITE (*,*) 'GPTIME',NCRV
   CALL gptime(its, itu, Date, edate, ldtype)
   xlen = 7.5
   xpage = 10.0
   ylen = 5.0
   ypage = 8.0
   CALL gpxlen(xlen, xpage, ylen, ypage)
   !     set up sizes
   !     WRITE (*,*) 'GPSIZE',NCRV
   CALL gpsize(sizel, xpage, ypage, xphys, yphys, xlen, ylen, alen)
   !     set up for plot
   !     WRITE (*,*) 'PSTUPW'
   CALL pstupw(Window, retcod)
   !     make the plot
   !PRH      CALL PLTONE
   !     replace call to PLTONE with call made by PLTONE
   !     so that bars and axis are displayed properly
   CALL gschh(sizel)
   CALL gstxp(l0)
   j = 1
   DO i = 1, ncrv
      !       plot each data set
      CALL gsplci(lcolor(i))
      CALL gspmci(lcolor(i))
      CALL gsfaci(lcolor(i))
      CALL gstxci(lcolor(i))
      CALL gsln(llntyp(i))
      CALL tmcrvm(i)
      !         draw legend
      IF (ncrv > 2) CALL legndc(i, j)
   END DO

   !     adjust time number of time intervals so that axes are done properly
   lnpts = Npts / ncrv
   CALL timadd(Date, Tu, Ts, lnpts, edate)
   !     assume all are mean or total
   CALL zipi(ncrv, Ts, its)
   CALL zipi(ncrv, Tu, itu)
   !     WRITE (*,*) 'GPTIME',NCRV
   CALL gptime(its, itu, Date, edate, ldtype)
   !     draw axes
   IF (alen > 0.0) THEN
      !       draw auxilliary axis
      CALL matchl(plmx(3), sizel, plmn(1), plmx(1), gytyp(1), gtics(1), rmax1)
      !       adjust length of main Y-axis
      ymlen = ylen
      !       label aux axis
      CALL auxaxe(xlen, ymlen, alen, sizel, Alab, gtics(3), plmn(3), plmx(3), rmax1)
   ELSE
      !       no aux axis
      ymlen = ylen
      rmax1 = 999.0
   END IF
   !     draw left axis
   lftrt = 1
   CALL araxis(xlen, ymlen, Yllab, sizel, plmn(1), plmx(1), lftrt, rmax1, gtics)
   !     draw right axis
   CALL rhtbdr(gytyp(1), gtics(1), xlen, ymlen, sizel, miny, maxy)
   !     draw X-axis
   CALL tmaxis(xlen, ymlen, alen, sizel, ncrv, its, itu, Date, edate, ldtype, botom)
   !     display title
   CALL pltitl(Titl, sizel, xlen, botom)
   !     exit from plot, dont wait
   iwait = 0
   IF (Cmptyp/=1) THEN
      !       dont close workstation
      iclos = 0
   ELSE
      !       close workstation on pc
      iclos = 1
   END IF
   CALL pdnplt(Window, iclos, iwait)

END SUBROUTINE qdbrpl


SUBROUTINE qdxyrg(Iplt, Arhlog, Window, Npts, Nvar, Bufmax, Yx, Clab, Xlab, Yllab, Yrlab, Titl, &
      & Devtyp, Devcod, Gsymbl, Gcolor, Cmptyp, Acoef, Bcoef, Rsquar)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Bufmax
   INTEGER, INTENT(IN) :: Iplt
   INTEGER, INTENT(IN), DIMENSION(2) :: Arhlog
   INTEGER :: Window
   INTEGER, INTENT(INOUT) :: Npts
   INTEGER, INTENT(IN) :: Nvar
   REAL, INTENT(INOUT), DIMENSION(Bufmax) :: Yx
   CHARACTER(20), DIMENSION(*) :: Clab
   CHARACTER(80) :: Xlab
   CHARACTER(80) :: Yllab
   CHARACTER(80) :: Yrlab
   CHARACTER(240) :: Titl
   INTEGER :: Devtyp
   INTEGER :: Devcod
   INTEGER, INTENT(IN), DIMENSION(*) :: Gsymbl
   INTEGER, INTENT(IN), DIMENSION(*) :: Gcolor
   INTEGER, INTENT(IN) :: Cmptyp
   REAL, INTENT(IN) :: Acoef
   REAL, INTENT(IN) :: Bcoef
   REAL, INTENT(IN) :: Rsquar
   !
   ! Local variable declarations
   !
   REAL, SAVE :: alen, sizel, xlen, xpage, xphys, ylen, ypage, yphys
   INTEGER, DIMENSION(2) :: axtyp, gytyp
   CHARACTER(1), SAVE :: blnk
   REAL :: corcof, xmax, xmin, xp, ymax, ymin, yp
   INTEGER :: cpr, gxtyp, i, iclos, indx, ipos, iwait, j, k, n, nchr, ncrv, retcod, tmp1, tmp2
   CHARACTER(80) :: ctxt
   CHARACTER(1), DIMENSION(120) :: ctxt1
   INTEGER, DIMENSION(4) :: gbvalf, gtics
   INTEGER, DIMENSION(TSMAX) :: gctyp, glntyp, gpatrn, gtranf, tmpcol, tmpsym, which
   REAL, DIMENSION(TSMAX) :: gvmax, gvmin
   CHARACTER(1), DIMENSION(20, TSMAX) :: olab
   REAL, DIMENSION(4) :: plmn, plmx
   INTEGER, EXTERNAL :: zlntxt
   EXTERNAL addtxt, cvarar, gpcurv, gpdatr, gplabl, gplbxb, gpncrv, gpscle, gpsize, gpvar, gpwcxy, &
         & pdnplt, pltone, pstupw, scalit, zipc, zipi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Call graphics routines to make an x-y plot with regression line

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITION + + +
   !     IPLT   - number of plot
   !     ARHLOG - type of axis - 1- arith, 2-log, 1-Y,2-X
   !     WINDOW - to make plot in
   !     NPTS   - number of points in PTS to plot
   !     NVAR   - number of variables
   !     BUFMAX - size of data array
   !     YX     - values to be plotted
   !     CLAB   - array of legends for curves
   !     XLAB   - X-axis label
   !     YLLAB  - left axis label
   !     YRLAB  - right axis label
   !     TITL   - title of plot
   !     DEVTYP - device type
   !     DEVCOD - device code
   !     CMPTYP - computer type code
   !     ACOEF  - 'a' coefficient in regression line (y=ax+b)
   !     BCOEF  - 'b' coefficient in regression line (y=ax+b)
   !     RSQUAR - the coef of determination from regression analysis
   !     GSYMBL - array of symbol types
   !     GCOLOR - array of colors

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA sizel, xpage, ypage, xphys, yphys, xlen, ylen, alen/0.12, 10.0, 8.0, 2.5, 1.5, 5.0, 5.0, &
         & 0.0/
   DATA blnk/" "/

   !     + + + END SPECIFICATIONS + + +

   WRITE(99, *) "ARHLOG(1-2),NVAR,NPTS,BUFMAX", Arhlog, Nvar, Npts, Bufmax
   !     WRITE (99,*) 'YX1, 1-5,last 5',(YX(I),I=1,5),(YX(I),I=NPTS-4,NPTS)
   !     WRITE (99,*) 'YX2, 1-5,last 5',(YX(I),I=NPTS+1,NPTS+5),
   !    1                               (YX(I),I=2*NPTS-4,2*NPTS)

   !     set axes types
   axtyp(1) = Arhlog(1)
   axtyp(2) = Arhlog(2)

   !     number of curves and variables
   ncrv = Nvar / 2
   !     need to add curves for 45 degree line and regression line
   tmp1 = ncrv + 2
   tmp2 = Nvar + 4
   CALL gpncrv(tmp1, tmp2)
   ipos = 1
   indx = 1
   DO i = 1, ncrv
      !       save the Y data
      CALL gpdatr(indx, ipos, Npts, Yx(ipos), retcod)
      !       y data transformations
      gtranf(indx) = axtyp(1)
      ipos = ipos + Npts
      indx = indx + 1
      !       save the X data
      CALL gpdatr(indx, ipos, Npts, Yx(ipos), retcod)
      !       x data trnsformations
      gtranf(indx) = axtyp(2)
      !       save where the data went
      CALL gpwcxy(i, indx - 1, indx)
      ipos = ipos + Npts
      indx = indx + 1
   END DO

   !     set curve info
   DO i = 1, ncrv
      !       xy plot
      gctyp(i) = 6
      !       no lines
      glntyp(i) = 0
      !       no pattern
      gpatrn(i) = 0
   END DO
   !     set curve info for 45 degree line and regression line
   tmp1 = ncrv + 1
   gctyp(tmp1) = 6
   glntyp(tmp1) = 1
   gpatrn(tmp1) = 0
   tmp2 = ncrv + 2
   gctyp(tmp2) = 6
   glntyp(tmp2) = 1
   gpatrn(tmp2) = 0
   !     set colors for lines
   tmpcol(1) = Gcolor(1)
   tmpcol(tmp1) = 1
   tmpcol(tmp2) = Gcolor(1)
   tmpsym(1) = Gsymbl(1)
   tmpsym(tmp1) = 0
   tmpsym(tmp2) = 0
   CALL gpcurv(gctyp, glntyp, tmpsym, tmpcol, gpatrn, Clab)

   !     set data ranges and scaling
   DO i = 1, ncrv + 4
      which(i) = 1
   END DO

   DO i = 1, Nvar
      gvmin(i) = 1.0E30
      gvmax(i) = -1.0E30
   END DO

   ymax = -1.0E30
   ymin = 1.0E30
   xmax = -1.0E30
   xmin = 1.0E30
   DO n = 1, ncrv + 2
      DO i = 1, Npts
         j = Npts * (n - 1) + i
         k = 1 + (n - 1) * 2
         IF (Yx(j) > gvmax(k)) gvmax(k) = Yx(j)
         IF (Yx(j) < gvmin(k)) gvmin(k) = Yx(j)
         IF (Yx(j) > ymax) ymax = Yx(j)
         IF (Yx(j) < ymin) ymin = Yx(j)
         j = j + Npts
         k = k + 1
         IF (Yx(j) > gvmax(k)) gvmax(k) = Yx(j)
         IF (Yx(j) < gvmin(k)) gvmin(k) = Yx(j)
         IF (Yx(j) > xmax) xmax = Yx(j)
         IF (Yx(j) < xmin) xmin = Yx(j)
      END DO
   END DO

   !     set ymax and xmax to be the same
   IF (ymax > xmax) THEN
      xmax = ymax
   ELSE
      ymax = xmax
   END IF

   CALL zipc(20 * TSMAX, blnk, olab)
   !     set up axes scaling
   CALL gpvar(gvmin, gvmax, which, gtranf, olab)
   !     scale data, Y then X
   CALL scalit(axtyp(1), ymin, ymax, plmn(1), plmx(1))
   IF (plmx(1) - plmn(1) < 1.0E-15) plmx(1) = plmx(1) + 1.0E-15
   IF (abs(plmn(1)) > plmx(1)) THEN
      plmx(1) = abs(plmn(1))
   ELSE IF (plmx(1) > abs(plmn(1)) .AND. abs(plmn(1)) > 1.0E-5) THEN
      plmn(1) = -plmx(1)
   END IF
   gtics(1) = 10
   CALL scalit(axtyp(2), xmin, xmax, plmn(4), plmx(4))
   IF (plmx(4) - plmn(4) < 1.0E-15) plmx(4) = plmx(4) + 1.0E-15
   IF (Iplt == 5) THEN
      !       one tic for each month
      gtics(4) = 13
      plmx(4) = 13.0
   ELSE
      gtics(4) = 10
   END IF
   CALL zipi(4, 0, gbvalf)
   !     write(99,*) 'PLMN:',PLMN
   !     write(99,*) 'PLMX:',PLMX
   !     write(99,*) 'WHICH',WHICH
   !     write(99,*) 'YMIN:',YMIN,YMAX
   CALL gpscle(plmn, plmx, gtics, gbvalf)

   !     after finding min/max, can fill in points on 45 degree line
   !     and points on regression line
   Npts = 2
   Yx(ipos) = 0.0
   Yx(ipos + 1) = plmx(1)
   Yx(ipos + 2) = 0.0
   Yx(ipos + 3) = plmx(4)
   !     save the Y data
   CALL gpdatr(indx, ipos, Npts, Yx(ipos), retcod)
   !     y data transformations
   gtranf(indx) = axtyp(1)
   ipos = ipos + Npts
   indx = indx + 1
   !     save the X data
   CALL gpdatr(indx, ipos, Npts, Yx(ipos), retcod)
   !     x data trnsformations
   gtranf(indx) = axtyp(2)
   !     save where the data went
   CALL gpwcxy(ncrv + 1, indx - 1, indx)
   ipos = ipos + Npts
   indx = indx + 1
   !     now for regression line
   Yx(ipos) = (gvmin(2) * Acoef) + Bcoef
   Yx(ipos + 1) = (gvmax(2) * Acoef) + Bcoef
   Yx(ipos + 2) = gvmin(2)
   Yx(ipos + 3) = gvmax(2)
   !     save the Y data
   CALL gpdatr(indx, ipos, Npts, Yx(ipos), retcod)
   !     y data transformations
   gtranf(indx) = axtyp(1)
   ipos = ipos + Npts
   indx = indx + 1
   !     save the X data
   CALL gpdatr(indx, ipos, Npts, Yx(ipos), retcod)
   !     x data trnsformations
   gtranf(indx) = axtyp(2)
   !     save where the data went
   CALL gpwcxy(ncrv + 2, indx - 1, indx)

   !     define axes
   gxtyp = axtyp(2)
   gytyp(1) = axtyp(1)
   gytyp(2) = 0
   CALL gplabl(gxtyp, gytyp, alen, Yllab, Yrlab, Clab, Titl)
   CALL gplbxb(Xlab)

   !     set up sizes
   CALL gpsize(sizel, xpage, ypage, xphys, yphys, xlen, ylen, alen)

   !     make the plot
   CALL pstupw(Window, retcod)
   CALL pltone
   !     add text to plot with equation of line
   IF (Rsquar < 0.0) THEN
      !       compute correlation coef from coef of determination,
      !       special case if negative number
      corcof = -1.0 * (sqrt(-1.0 * Rsquar))
   ELSE
      corcof = sqrt(Rsquar)
   END IF
   !       neg slope, correlation coef should also be negative
   IF (Acoef < 0.0) corcof = -1.0 * corcof
   cpr = 27
   WRITE(ctxt, 99001) Acoef, Bcoef, corcof

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT("Y =", f10.3, " X +", f10.3, "CORR COEF =", f10.5)
   nchr = zlntxt(ctxt)
   CALL cvarar(nchr, ctxt, nchr, ctxt1)
   xp = 0.5
   yp = 4.0
   CALL addtxt(xp, yp, sizel, nchr, cpr, ctxt1)

   iwait = 0
   IF (Cmptyp/=1) THEN
      !       dont close workstation
      iclos = 0
   ELSE
      !       close workstation on pc
      iclos = 1
   END IF
   CALL pdnplt(Window, iclos, iwait)

END SUBROUTINE qdxyrg


SUBROUTINE qtfrpl(Ndsn, Arhlog, Window, Ilh, Cmptyp, Glb, Cy, Cx, Gtitl, Lcolor, Nzi, Ccpa, C, Sz, &
      & Se, X, N)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ndsn
   INTEGER, INTENT(IN) :: Arhlog
   INTEGER :: Window
   INTEGER, INTENT(IN), DIMENSION(Ndsn) :: Ilh
   INTEGER, INTENT(IN) :: Cmptyp
   CHARACTER(1), DIMENSION(20, 2, Ndsn) :: Glb
   CHARACTER(1), DIMENSION(80) :: Cy
   CHARACTER(1), DIMENSION(80) :: Cx
   CHARACTER(1), DIMENSION(240) :: Gtitl
   INTEGER, INTENT(IN), DIMENSION(Ndsn) :: Lcolor
   INTEGER, INTENT(IN), DIMENSION(Ndsn) :: Nzi
   REAL, INTENT(IN), DIMENSION(27, Ndsn) :: Ccpa
   REAL, INTENT(IN), DIMENSION(27, Ndsn) :: C
   REAL, DIMENSION(120, Ndsn) :: Sz
   REAL, DIMENSION(27) :: Se
   REAL, INTENT(IN), DIMENSION(120, Ndsn) :: X
   INTEGER, INTENT(IN), DIMENSION(Ndsn) :: N
   !
   ! Local variable declarations
   !
   CHARACTER(1), SAVE :: blnk
   CHARACTER(1), DIMENSION(80) :: cdum
   REAL, EXTERNAL :: gausex, srmax, srmin
   INTEGER, DIMENSION(4), SAVE :: gbvalf, gtics
   INTEGER, DIMENSION(TSMAX) :: gcl, gcv, gln, gpt, gsy
   REAL, DIMENSION(2) :: gloc
   REAL, DIMENSION(4) :: gplmn, gplmx
   REAL, SAVE :: gsizel, gxlen, gxpage, gxphys, gylen, gypage, gyphys, r0
   INTEGER, DIMENSION(2 * TSMAX) :: gtran, which
   INTEGER :: i, iclos, idsn, iimax, iimin, imax, imin, ipos, iwait, j, k, len, lx, np, nzp, &
         & retcod
   INTEGER, SAVE :: i80
   INTEGER, DIMENSION(2) :: ll
   REAL, DIMENSION(120) :: tmp
   REAL, DIMENSION(2 * TSMAX) :: vmax, vmin
   REAL :: xmax, xmin, ymax, ymin, z
   EXTERNAL gpcurv, gpdatr, gplabl, gplbxb, gpledg, gpncrv, gpscle, gpsize, gpvar, gpwcxy, pdnplt, &
         & pltone, pstupw, scalit, zipc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine draws a frequency plot for specified data sets.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NDSN   - number of dsns to plot
   !     ARHLOG - log / arith axis flag
   !     WINDOW - window to draw plot in
   !     ILH    - low or high flag
   !     GLB    - label character strings
   !     CMPTYP - computer type
   !     CY     - y label
   !     CX     - x label
   !     GTITL  - graph title

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATION + + +
   DATA i80, blnk, r0/80, " ", 0.0/
   DATA gbvalf, gtics/4*1, 4*10/
   DATA gsizel, gxpage, gypage, gxphys, gyphys, gxlen, gylen/0.11, 10.0, 8.0, 1.5, 1.5, 7.5, 5.0/

   !     + + + END SPECIFICATIONS + + +

   ymin = 1.0E10
   ymax = -1.0E10
   idsn = 0
   ipos = 1
   len = 0
   Loop_1_1: DO
      !       return here for each data set
      idsn = idsn + 1

      np = N(idsn)
      IF (np > 120) np = 120
      nzp = Nzi(idsn)
      IF (nzp > 120) nzp = 120

      !       number of curves and variables
      i = 2 * idsn
      j = 4 * idsn
      CALL gpncrv(i, j)
      !       data to plot
      DO i = 1, np
         tmp(i) = gausex(Sz(i, idsn))
      END DO
      z = abs(tmp(1))
      IF (z < abs(tmp(np))) z = abs(tmp(np))
      j = (4 * (idsn - 1)) + 1
      vmin(j) = -z
      vmax(j) = z
      which(j) = 4
      ipos = ipos + len
      CALL gpdatr(j, ipos, np, tmp, retcod)

      DO i = 1, np
         IF (Arhlog == 2) THEN
            tmp(i) = 10.0**X(i, idsn)
         ELSE
            tmp(i) = X(i, idsn)
         END IF
      END DO
      j = (4 * (idsn - 1)) + 2
      vmin(j) = srmin(np, tmp)
      vmax(j) = srmax(np, tmp)
      which(j) = 1
      ipos = ipos + np
      CALL gpdatr(j, ipos, np, tmp, retcod)

      DO i = 1, 27
         tmp(i) = gausex(Se(i))
      END DO
      j = (4 * (idsn - 1)) + 3
      IF (Ilh(idsn) == 1) THEN
         !         for high flows
         DO i = 1, 27
            IF (tmp(i) < -z) imin = i
            IF (tmp(i) < z) imax = i
         END DO
         imin = imin + 1
         vmin(j) = tmp(imin)
         vmax(j) = tmp(imax)
      ELSE
         !         for low flows
         DO i = 1, 27
            IF (tmp(i) > -z) imax = i
            IF (tmp(i) > z) imin = i
         END DO
         imin = imin + 1
         vmin(j) = tmp(imax)
         vmax(j) = tmp(imin)
      END IF
      len = abs(imax - imin) + 1
      which(j) = 4
      !       drop any zero flows if analysis with logs
      IF (Arhlog == 2) THEN
         !         values in C are logs when ARHLOG = 2
         iimin = imin
         iimax = imax
         IF (Nzi(idsn) > 0) THEN
            DO i = imin, imax
               IF (Ccpa(i, idsn) < -10.0) iimin = i + 1
            END DO
         ELSE
            DO i = imin, imax
               IF (C(i, idsn) < -10.0) iimin = i + 1
            END DO
         END IF
         !         reset IMIN and LEN
         len = abs(iimax - iimin) + 1
         imin = iimin
         imax = iimax
      END IF
      ipos = ipos + np
      CALL gpdatr(j, ipos, len, tmp(imin), retcod)

      IF (Nzi(idsn) > 0) THEN
         DO i = imin, imax
            IF (Arhlog == 2) THEN
               tmp(i) = 10.0**Ccpa(i, idsn)
            ELSE
               tmp(i) = Ccpa(i, idsn)
            END IF
         END DO
      ELSE
         DO i = imin, imax
            IF (Arhlog == 2) THEN
               tmp(i) = 10.0**C(i, idsn)
            ELSE
               tmp(i) = C(i, idsn)
            END IF
         END DO
      END IF
      j = (4 * (idsn - 1)) + 4
      vmin(j) = srmin(len, tmp(imin))
      vmax(j) = srmax(len, tmp(imin))
      which(j) = 1
      ipos = ipos + len
      CALL gpdatr(j, ipos, len, tmp(imin), retcod)

      !       set which variable for each curve
      j = (2 * (idsn - 1)) + 1
      i = (4 * (idsn - 1)) + 1
      k = (4 * (idsn - 1)) + 2
      CALL gpwcxy(j, k, i)
      j = (2 * (idsn - 1)) + 2
      i = (4 * (idsn - 1)) + 3
      k = (4 * (idsn - 1)) + 4
      CALL gpwcxy(j, k, i)

      !       select log or arith for left y-axis
      !       if ARHLOG = 1, LL = 1,   if ARHLOG = 2, LL = 2
      ll(1) = Arhlog
      ll(2) = 0
      lx = 3

      i = (4 * (idsn - 1)) + 1
      j = (4 * (idsn - 1)) + 3
      !         new minimum
      IF (vmin(i) < xmin) xmin = vmin(i)
      !         new minimum
      IF (vmin(j) < xmin) xmin = vmin(j)
      !         new maximum
      IF (vmax(i) > xmax) xmax = vmax(i)
      !         new maximum
      IF (vmax(j) > xmax) xmax = vmax(j)
      i = (4 * (idsn - 1)) + 2
      j = (4 * (idsn - 1)) + 4
      !         new minimum
      IF (vmin(i) < ymin) ymin = vmin(i)
      !         new minimum
      IF (vmin(j) < ymin) ymin = vmin(j)
      !         new maximum
      IF (vmax(i) > ymax) ymax = vmax(i)
      !         new maximum
      IF (vmax(j) > ymax) ymax = vmax(j)

      !       set transformations flags
      j = (4 * (idsn - 1)) + 1
      gtran(j) = 1
      j = (4 * (idsn - 1)) + 2
      gtran(j) = ll(1)
      j = (4 * (idsn - 1)) + 3
      gtran(j) = 1
      j = (4 * (idsn - 1)) + 4
      gtran(j) = ll(1)

      !       set curve specs
      j = (2 * (idsn - 1)) + 1
      gcv(j) = 6
      gln(j) = 0
      gsy(j) = 4
      gcl(j) = Lcolor(idsn)
      gpt(j) = 0
      j = (2 * (idsn - 1)) + 2
      gcv(j) = 6
      gln(j) = 1
      gsy(j) = 0
      gcl(j) = Lcolor(idsn)
      gpt(j) = 0

      !       go back if more curves to do
      IF (idsn >= Ndsn) THEN

         !     labels and axis type
         CALL zipc(i80, blnk, cdum)
         CALL gplabl(lx, ll, r0, Cy, Cx, cdum, Gtitl)
         !     also x-axis label
         CALL gplbxb(Cx)

         !     determine default x-axis scale based on min/max values
         CALL scalit(lx, xmin, xmax, gplmn(4), gplmx(4))
         !     determine default y-axis scale based on min/max values
         CALL scalit(ll(1), ymin, ymax, gplmn(1), gplmx(1))
         !     set scale for axes
         gplmn(2) = 0.0
         gplmn(3) = 0.0
         gplmx(2) = 0.0
         gplmx(3) = 0.0
         CALL gpscle(gplmn, gplmx, gtics, gbvalf)

         !     location of legend
         IF (Ilh(1) == 1) THEN
            gloc(1) = 0.05
         ELSE
            gloc(1) = 0.5
         END IF
         gloc(2) = 0.9
         CALL gpledg(gloc)

         CALL gpvar(vmin, vmax, which, gtran, Glb)
         CALL gpcurv(gcv, gln, gsy, gcl, gpt, Glb)

         !     set plot sizes
         CALL gpsize(gsizel, gxpage, gypage, gxphys, gyphys, gxlen, gylen, r0)

         !     generate plot
         iwait = 0
         iclos = 0
         CALL pstupw(Window, retcod)
         CALL pltone
         iwait = 0
         IF (Cmptyp/=1) THEN
            !       dont close workstation
            iclos = 0
         ELSE
            !       close workstation on pc
            iclos = 1
         END IF
         CALL pdnplt(Window, iclos, iwait)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE qtfrpl

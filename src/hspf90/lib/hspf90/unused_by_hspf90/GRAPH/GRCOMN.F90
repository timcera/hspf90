!

SUBROUTINE gpinit
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'PBFMAX.INC'
   INCLUDE 'CPLOT.INC'
   INCLUDE 'CPLOTB.INC'
   !
   ! Local variable declarations
   !
   CHARACTER(1), SAVE :: blnk
   INTEGER :: i
   INTEGER, SAVE :: l0, l1, l10, l120, l240, l4, l6, l80, m1
   REAL, SAVE :: large, r0, small
   REAL :: z
   EXTERNAL zipc, zipi, zipr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine initializes the graphics common blocks and
   !     must be called at the beginning of a plotting session.

   !     + + + HISTORY + + +
   !     kmf - Oct 19, 2000, initialize graphic output file to 0

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES ++ +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA blnk/" "/, l0/0/, l80/80/, l240/240/, m1/ -1/, r0/0.0/
   DATA l1/1/, l4/4/, l6/6/, l10/10/, l120/120/
   DATA small/ -1.0E20/, large/1.0E20/

   !     + + + END SPECIFICATIONS + + +

   NCrv = 0
   NVar = 0
   FRpos = 1
   CALL zipi(l4, l10, TIcs)
   TIcs(3) = 2
   CALL zipc(l240, blnk, TItl)
   CALL zipc(l80, blnk, YLabl)
   CALL zipc(l80, blnk, YAlabl)
   CALL zipc(l80, blnk, YXlabl)
   CALL zipc(l80, blnk, XLabl)

   i = TSMAX * 20
   CALL zipc(i, blnk, LBc)
   CALL zipc(i, blnk, LBv)

   XType = m1
   YType(1) = m1
   YType(2) = m1

   CALL zipi(TSMAX, l0, TStep)
   CALL zipi(TSMAX, l0, TUnits)
   CALL zipi(l6, l0, SDatim)
   CALL zipi(l6, l0, EDatim)
   CALL zipi(TSMAX, l1, DType)

   XPage = 8.0
   YPage = 6.4
   XLen = 4.4
   YLen = 4.2
   ALen = 0.0
   XPhys = 1.5
   YPhys = 1.5
   SIzel = 0.1

   XWinlc(1) = 0.0
   XWinlc(2) = 0.0
   XWinlc(3) = 0.5
   XWinlc(4) = 0.5

   LOclgd(1) = 0.05
   LOclgd(2) = 0.95
   NChr = l0
   CPr = 0
   FXt = 0.1
   FYt = 0.9
   CALL zipc(l120, blnk, CTxt)

   CALL zipr(l4, small, PLmx)
   CALL zipr(l4, large, PLmn)
   CALL zipr(TSMAX, small, YMax)
   CALL zipr(TSMAX, large, YMin)
   i = 2 * TSMAX
   CALL zipi(i, l0, BUfpos)

   CALL zipi(TSMAX, l0, SYmbl)
   z = 0.7 * SIzel
   CALL zipr(TSMAX, z, SYmsiz)
   CALL zipi(TSMAX, l1, LNtyp)
   CALL zipi(TSMAX, l0, PAttrn)
   CALL zipi(TSMAX, l1, COlor)
   LBcolr = l1
   CALL zipi(TSMAX, l1, CType)
   CALL zipi(TSMAX, l0, WHich)
   i = 3 * TSMAX
   CALL zipi(i, l0, WChvr)
   CALL zipi(TSMAX, l1, TRansf)
   CALL zipi(l4, l1, BValfg)
   CALL zipr(l4, r0, BLnkit)

   DEvcod = 1
   DEvtyp = 1
   MTplut = 0
   !     kmf Oct 19, 2000 initialize graphic output file

END SUBROUTINE gpinit


SUBROUTINE gpzipb
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PBFMAX.INC'
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOTB.INC'
   !
   ! Local variable declarations
   !
   INTEGER :: i, i0
   EXTERNAL zipi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine will reinitialize the data buffer pointers
   !     (BUFPOS) for each variable to zero and the free position
   !     pointer (FRPOS) to 1.  This routine is used in conjunction
   !     with GRDATA.

   !     + + + PARAMETERS + + +

   !     + + + COMMONS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   FRpos = 1
   i = 2 * TSMAX
   i0 = 0
   CALL zipi(i, i0, BUfpos)

END SUBROUTINE gpzipb


SUBROUTINE gpdatr(Inum, Ipos, Nv, Arra, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PBFMAX.INC'
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOTB.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nv
   INTEGER, INTENT(IN) :: Inum
   INTEGER, INTENT(IN) :: Ipos
   REAL, INTENT(IN), DIMENSION(Nv) :: Arra
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: i, k
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine places data in the YX array of the plotting common
   !     block.  IPOS + NV must not exceed the size of the array, set to
   !     6000 on most systems.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INUM   - index number of the variable (1-TSMAX)
   !     IPOS   - starting position in the YX for the data
   !     NV     - number of values
   !     ARRA   - data points to be plotted
   !     RETCOD - return code  0-if ok,  1-not enough space in array

   !     + + + PARAMETERS + + +

   !     + + + COMMONS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   BUfpos(1, Inum) = Ipos
   BUfpos(2, Inum) = Ipos - 1 + Nv

   IF (Ipos + Nv - 1 > BUFMAX) THEN
      !       not enough space
      Retcod = 1
   ELSE
      !       ok
      DO i = 1, Nv
         k = i - 1 + Ipos
         YX(k) = Arra(i)
      END DO
      Retcod = 0
   END IF

END SUBROUTINE gpdatr


SUBROUTINE gpdata(Inum, Nv, Arra, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PBFMAX.INC'
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOTB.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nv
   INTEGER, INTENT(IN) :: Inum
   REAL, INTENT(IN), DIMENSION(Nv) :: Arra
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: i, k
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine places data in the YX array of the plotting common
   !     block.  The sum of all the NV values for each call must not
   !     exceed the sie of the array, set to 6000 on most systems.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INUM   - index number of the variable (1-TSMAX)
   !     NV     - number of values
   !     ARRA   - data points to be ploted
   !     RETCOD - return code  0-if ok,  1-if not enough space in array.

   !     + + + PARAMETERS + + +

   !     + + + COMMONS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   BUfpos(1, Inum) = FRpos
   BUfpos(2, Inum) = FRpos - 1 + Nv

   IF (FRpos + Nv - 1 > BUFMAX) THEN
      !       not enough space
      Retcod = 1
   ELSE
      !       ok
      DO i = 1, Nv
         k = i - 1 + FRpos
         YX(k) = Arra(i)
      END DO
      Retcod = 0
   END IF

   !     set new position for free space
   FRpos = FRpos + Nv

END SUBROUTINE gpdata


SUBROUTINE gplabl(Gxtyp, Gytyp, Galen, Gylabl, Gyxlbl, Gyalbl, Gtitl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Gxtyp
   INTEGER, INTENT(IN), DIMENSION(2) :: Gytyp
   REAL, INTENT(IN) :: Galen
   CHARACTER(1), INTENT(IN), DIMENSION(80) :: Gylabl
   CHARACTER(1), INTENT(IN), DIMENSION(80) :: Gyxlbl
   CHARACTER(1), INTENT(IN), DIMENSION(80) :: Gyalbl
   CHARACTER(1), INTENT(IN), DIMENSION(240) :: Gtitl
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts into a common area the x-axis and y-axes type,
   !     and the auxiliary axis length.  The labels for the left y-axis,
   !     right y-axis, and auxiliary axis and the plot title are also put
   !     into the common area.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     GXTYP  - type of X-axis
   !                0 - time
   !                1 - arithmetic
   !                2 - logarithmic
   !                3 - probability in percent (99 - 1)
   !                4 - recurrence interval, years (1 - 100)
   !                5 - probability as a fraction (.99 - .01)
   !                6 - probability in percent (1 - 99)
   !                7 - recurrence interval, years (100 - 1)
   !                8 - probability as a fraction (.01 - .99)
   !     GYTYP  - type of Y-axes  (i=1 for left axis, i=2 for right axis)
   !                0 - none
   !                1 - arithmetic
   !                2 - logarithmetic
   !     GALEN  - length of auxiliary axis in world coordinates
   !     GYLABL - title for the left y-axis
   !     GYXLBL - title for the right y-axis
   !     GYALBL - title for auxilary plot on top for timeseries plot
   !     GTITL  - title for the plot

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   ALen = Galen
   XType = Gxtyp
   YType(1) = Gytyp(1)
   YType(2) = Gytyp(2)

   DO i = 1, 240
      TItl(i) = Gtitl(i)
   END DO

   DO i = 1, 80
      YLabl(i) = Gylabl(i)
      YXlabl(i) = Gyxlbl(i)
      YAlabl(i) = Gyalbl(i)
   END DO

   !     WRITE (FE,*) 'GPLABL ',XTYPE,YTYPE,YLABL,YXLABL,YALABL,TITL

END SUBROUTINE gplabl


SUBROUTINE gptime(Gtstep, Gtunit, Gsdate, Gedate, Gdtype)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN), DIMENSION(*) :: Gtstep
   INTEGER, INTENT(IN), DIMENSION(*) :: Gtunit
   INTEGER, INTENT(IN), DIMENSION(6) :: Gsdate
   INTEGER, INTENT(IN), DIMENSION(6) :: Gedate
   INTEGER, INTENT(IN), DIMENSION(*) :: Gdtype
   !
   ! Local variable declarations
   !
   INTEGER :: i, icrv
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts, into a common area, specifications
   !     for time-series curves.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     GTSTEP - time step for each curve in GTUNIT
   !     GTUNIT - time units for each curve
   !                2 = minutes,  3 = days,  5 = months,  6 = years
   !     GSDATE - starting year, month, day, hour, minute of current plot
   !                (month=1-12)
   !     GEDATE - ending year, month, day, hour, minute of current plot
   !                (month=1-12)
   !     GDTYPE - data type, 1-mean or sum, 2-point or instantaneous

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   icrv = NCrv
   IF (icrv < 1) icrv = 1
   IF (icrv > TSMAX) icrv = TSMAX

   DO i = 1, icrv
      TStep(i) = Gtstep(i)
      TUnits(i) = Gtunit(i)
      DType(i) = Gdtype(i)
   END DO

   DO i = 1, 6
      SDatim(i) = Gsdate(i)
      EDatim(i) = Gedate(i)
   END DO

   !     WRITE (FE,*) 'GPTIME ',NCRV,TSTEP,TUNITS,SDATIM,EDATIM

END SUBROUTINE gptime


SUBROUTINE gpsize(Gsizl, Gxpage, Gypage, Gxphys, Gyphys, Gxlen, Gylen, Galen)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Gsizl
   REAL, INTENT(IN) :: Gxpage
   REAL, INTENT(IN) :: Gypage
   REAL, INTENT(IN) :: Gxphys
   REAL, INTENT(IN) :: Gyphys
   REAL, INTENT(IN) :: Gxlen
   REAL, INTENT(IN) :: Gylen
   REAL, INTENT(IN) :: Galen
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts, into a common area, dimensions for the
   !     axes and page and position of origin.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     GSIZL  - letter height for labels in inches
   !     GXPAGE - horizontal page size in inches
   !     GYPAGE - vertical page size in inches
   !     GXPHYS - horizontal position of origin in inches
   !     GYPHYS - vertical position of origin in inches
   !     GXLEN  - length of x-axis in inches
   !     GYLEN  - length of y-axis in inches or both main and
   !              auxilary axes plus small space between them
   !     GALEN  - auxilary plot axis length

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   SIzel = Gsizl
   XPage = Gxpage
   YPage = Gypage
   XPhys = Gxphys
   YPhys = Gyphys
   XLen = Gxlen
   YLen = Gylen
   ALen = Galen

   !     WRITE (FE,*) 'GPSIZE ',SIZEL,XPAGE,YPAGE,XPHYS,YPHYS,XLEN,YLEN

END SUBROUTINE gpsize


SUBROUTINE gpxlen(Gxlen, Gxpage, Gylen, Gypage)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(INOUT) :: Gxlen
   REAL, INTENT(INOUT) :: Gxpage
   REAL, INTENT(INOUT) :: Gylen
   REAL, INTENT(INOUT) :: Gypage
   !
   ! Local variable declarations
   !
   REAL :: xratio
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine determines the appropriate length of xlen
   !     to fill the plot window

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     GXLEN  - length of x-axis in inches
   !     GXPAGE - horizontal length of page
   !     GYLEN  - length of y-axis in inches
   !     GYPAGE - vertical length of page

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   !     XWINLC(1) - fraction of horizontal distance for upper left corner
   !     XWINLC(2) - fraction of vertical distance for upper left corner
   !     XWINLC(3) - fraction of horizontal distance for lower left corner
   !     XWINLC(4) - fraction of vertical distance for lower left corner

   xratio = (XWinlc(3) - XWinlc(1)) / (XWinlc(4) - XWinlc(2))
   IF (xratio > 1.0) THEN
      !       lengthen x axis
      Gxlen = Gxlen * xratio
      Gxpage = Gxpage * xratio
   END IF
   IF (xratio < 1.0) THEN
      !       lengthen y axis
      Gylen = Gylen / xratio
      Gypage = Gypage / xratio
   END IF

END SUBROUTINE gpxlen


SUBROUTINE gptext(Gnchr, Gcpr, Gfyt, Gfxt, Gctxt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Gnchr
   INTEGER, INTENT(IN) :: Gcpr
   REAL, INTENT(IN) :: Gfyt
   REAL, INTENT(IN) :: Gfxt
   CHARACTER(1), INTENT(IN), DIMENSION(120) :: Gctxt
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts, into a common area, the text to be
   !     put on the plot and values specifying characteristics
   !     of the text.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     GNCHR - number of characters to use (up to 120)
   !     GCPR  - characters per line
   !     GFYT  - fraction(0.0-1.0) of YLEN for upper left corner of text
   !     GFXT  - fraction(0.0-1.0) of XLEN for upper left corner of text
   !     GCTXT - text to be placed on plot (max 120 characters)

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCK + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   FYt = Gfyt
   FXt = Gfxt
   CPr = Gcpr
   NChr = Gnchr

   DO i = 1, 120
      CTxt(i) = Gctxt(i)
   END DO

   !     WRITE (FE,*) 'GPTEXT ',FYT,FXT,CPR,NCHR,CTXT

END SUBROUTINE gptext


SUBROUTINE gpcurv(Gctyp, Glntyp, Gsymbl, Gcolor, Gpatrn, Glb)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN), DIMENSION(*) :: Gctyp
   INTEGER, INTENT(IN), DIMENSION(*) :: Glntyp
   INTEGER, INTENT(IN), DIMENSION(*) :: Gsymbl
   INTEGER, INTENT(IN), DIMENSION(*) :: Gcolor
   INTEGER, INTENT(IN), DIMENSION(*) :: Gpatrn
   CHARACTER(1), INTENT(IN), DIMENSION(20, *) :: Glb
   !
   ! Local variable declarations
   !
   INTEGER :: i, icrv, j
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts, into a common area, values specifying
   !     symbol type, line type, foreground color, background
   !     color, and pattern type.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     GCTYP  - type of curve
   !                1 = uniform time step with lines, symbols or pattern
   !                2 = uniform time step with bars
   !                3 = uniform time step with lines, symbols or pattern
   !                    for auxiliary axis
   !                4 = uniform time series with bars (auxiliary axis)
   !                5 = non-uniform time series (date tagged)
   !                6 = x-y plot
   !                7 = x-y plot with symbol sized on third variable
   !     GLNTYP - linetype
   !                0 = none
   !                1 = solid
   !                2 = dash
   !                3 = dot
   !                4 = dot-dash
   !     GSYMBL - symbol type
   !                 0 = none
   !                 1 = . (dot)
   !                 2 = + (plus)
   !                 3 = * (star)
   !                 4 = o (circle)
   !                 5 = x (X)
   !     GCOLOR - line color
   !                0 = background (none)
   !                1 = black (white)
   !                2 = red
   !                3 = green
   !                4 = blue
   !                5 = cyan
   !                6 = magenta
   !                7 = yellow
   !     GPATRN - pattern for shading
   !                0 = none
   !                1 = hollow
   !                2 = solid
   !                3 = horizontal lines
   !                4 = vertical lines
   !                5 = diagonal lines
   !     GLB    - label for the n-th time-series

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCK + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   icrv = NCrv
   IF (icrv < 1) icrv = 1
   IF (icrv > TSMAX) icrv = TSMAX

   DO i = 1, icrv
      LNtyp(i) = Glntyp(i)
      SYmbl(i) = Gsymbl(i)
      COlor(i) = Gcolor(i)
      PAttrn(i) = Gpatrn(i)
   END DO

   DO i = 1, icrv
      CType(i) = Gctyp(i)
   END DO

   DO i = 1, 20
      DO j = 1, icrv
         LBc(i, j) = Glb(i, j)
      END DO
   END DO

   !     WRITE (FE,*) 'GPCURV ',NCRV,CTYPE,LNTYP,SYMBL,COLOR,PATTRN,
   !    &                       TRANSF,LBC

END SUBROUTINE gpcurv


SUBROUTINE gpscle(Gplmn, Gplmx, Gtics, Gbvalf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN), DIMENSION(4) :: Gplmn
   REAL, INTENT(IN), DIMENSION(4) :: Gplmx
   INTEGER, INTENT(IN), DIMENSION(4) :: Gtics
   INTEGER, INTENT(IN), DIMENSION(4) :: Gbvalf
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts in the CPLOT common block values for
   !     scaling the plot and options when data is out of range.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     GPLMN  - minimum value for X and Y axes
   !     GPLMX  - maximum value for X and Y axes
   !     GTICS  - number of tics for arithmetic axes
   !     GBVALF - bad value flag for bottom,top,left,right
   !              1- clip, plot at point going off scale
   !              2- skip, leave a blank if line drawn
   !              3- arrow pointing off scale, lines not connected
   !              4- ignore, lines connect good values

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCK + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   DO i = 1, 4
      BValfg(i) = Gbvalf(i)
   END DO
   DO i = 1, 4
      TIcs(i) = Gtics(i)
      PLmx(i) = Gplmx(i)
      PLmn(i) = Gplmn(i)
   END DO

   !     WRITE (FE,*) 'GPSCLE',PLMN,PLMX,TICS,BVALFG

END SUBROUTINE gpscle


SUBROUTINE gpvar(Gvmin, Gvmax, Gwch, Gtranf, Glbv)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN), DIMENSION(*) :: Gvmin
   REAL, INTENT(IN), DIMENSION(*) :: Gvmax
   INTEGER, INTENT(IN), DIMENSION(*) :: Gwch
   INTEGER, INTENT(IN), DIMENSION(*) :: Gtranf
   CHARACTER(1), INTENT(IN), DIMENSION(20, *) :: Glbv
   !
   ! Local variable declarations
   !
   INTEGER :: i, ivar, j
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine puts into the CPLOT common block the minimum
   !     and maximum value for each variable and the axis to be
   !     used for each variable.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     GVMIN  - minimum value for each variable
   !     GVMAX  - maximum value for each variable
   !     GWCH   - code for which axis for each variable
   !              1 - left y-axis
   !              2 - right y-axis
   !              3 - auxilary axis
   !              4 - x-axis
   !     GTRANF - transformation type
   !                1 = arithmetic (none)
   !                2 = logarithmetic
   !                3 = Normal (Gaussian) distribution
   !     GLBV   - 20 character label for each variable

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCK + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   ivar = NVar
   IF (ivar < 1) ivar = 1
   IF (ivar > TSMAX) ivar = TSMAX

   DO i = 1, ivar
      YMin(i) = Gvmin(i)
      YMax(i) = Gvmax(i)
      WHich(i) = Gwch(i)
      DO j = 1, 20
         LBv(j, i) = Glbv(j, i)
      END DO
   END DO

   DO j = 1, ivar
      TRansf(j) = Gtranf(j)
   END DO

END SUBROUTINE gpvar


SUBROUTINE gpgtef(Fee)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Fee
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine gets the Fortran unit number assigned to the
   !     GKS error file.  GPERFL, GPOPEN, or PGOPEN  must be called
   !     first.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     FEE    - Fortran unit number for GKS error file

   !     + + + PARAMETERS + + +

   !     + + + COMMONS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   Fee = FE

END SUBROUTINE gpgtef


SUBROUTINE gpdevc(Gdevty, Gdevcd)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Gdevty
   INTEGER, INTENT(IN) :: Gdevcd
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine adds the device type code and the GKS code number
   !     of the graphics device to the plotting COMMON block, CPLOT.INC.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     GDEVTY - device type code
   !              1 - display monitor
   !              2 - laser printer
   !              3 - pen plotter
   !              4 - CGM or GKS meta file
   !              5 - DISSPLA meta file
   !     GDEVCD - GKS code number for the graphics device, GKS
   !              implementation specific for each computer system.

   !     + + + PARAMETERS + + +

   !     + + + COMMMONS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   DEvcod = Gdevcd
   DEvtyp = Gdevty

END SUBROUTINE gpdevc


SUBROUTINE ggdatx(Nsiz, Bfpos, Dat)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PBFMAX.INC'
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOTB.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nsiz
   INTEGER, INTENT(IN), DIMENSION(2, *) :: Bfpos
   REAL, INTENT(OUT), DIMENSION(Nsiz) :: Dat
   !
   ! Local variable declarations
   !
   INTEGER :: n, ncrv, nvar
   EXTERNAL copyi, ggncrv
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine retrieves the raw data buffer from the graphics
   !     common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NSIZ   - number of raw data values being retrieved
   !     BFPOS  - array containing discriptive information
   !              ?????
   !     DAT    - array containing raw data

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   DO n = 1, Nsiz
      Dat(n) = YX(n)
   END DO
   CALL ggncrv(ncrv, nvar)
   n = 2 * nvar
   CALL copyi(n, BUfpos, Bfpos)

END SUBROUTINE ggdatx


SUBROUTINE gpdatx(Nsiz, Bfpos, Dat)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PBFMAX.INC'
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOTB.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nsiz
   INTEGER, INTENT(IN), DIMENSION(2, *) :: Bfpos
   REAL, INTENT(IN), DIMENSION(Nsiz) :: Dat
   !
   ! Local variable declarations
   !
   INTEGER :: n, ncrv, nvar
   EXTERNAL copyi, ggncrv
   !
   ! End of declarations
   !
   !     + + + PURPOSE + + +
   !     This routine stores the raw data buffer in the graphics
   !     common block.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NSIZ   - number of raw data values being stored
   !     BFPOS  - array containing discriptive information
   !              ?????
   !     DAT    - array containing raw data

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   DO n = 1, Nsiz
      YX(n) = Dat(n)
   END DO
   CALL ggncrv(ncrv, nvar)
   n = 2 * nvar
   CALL copyi(n, Bfpos, BUfpos)

END SUBROUTINE gpdatx

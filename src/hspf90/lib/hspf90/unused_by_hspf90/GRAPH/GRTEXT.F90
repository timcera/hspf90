!

SUBROUTINE legndc(K, Legnds)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: K
   INTEGER, INTENT(INOUT) :: Legnds
   !
   ! Local variable declarations
   !
   INTEGER, EXTERNAL :: cknblk
   INTEGER :: err, i, i1, i2, i3, i5, ihv, itmp, j
   REAL :: fac, hgt, xp, yp, yylen
   CHARACTER(20) :: label
   REAL, DIMENSION(2) :: labx, laby
   REAL, DIMENSION(5) :: labx4, laby4
   EXTERNAL angtx, gfa, gmark1, gpl, gqmksc, gschup, gsfais, gsfasi, gsfasx, gsln, gstxci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine writes the legend for a curve.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     K      - order number of curve in data array
   !     LEGNDS - counter for number of curves in legend

   !     + + + PARAMETERS + + +

   !     + + + COMMONS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     get scaling factor and set symbol height
   CALL gqmksc(err, fac)
   IF (err/=0 .OR. abs(fac) < 0.01) fac = 1.0
   hgt = SYmsiz(K) * fac

   i1 = 1
   i2 = 2
   i3 = 3
   i5 = 5
   i = 20
   j = cknblk(i, LBc(1, K))
   IF (j > 0) THEN
      CALL gschup(0.0, 1.0)
      yylen = YLen
      IF (ALen > 0.0001) yylen = yylen - ALen - 1.5 * SIzel

      !       add line to legend.
      IF (LOclgd(1) < -0.5) THEN
         !         default location
         labx(1) = 5.0 * SIzel
         labx(2) = 10.0 * SIzel
         laby(1) = yylen - (2.0 * real(Legnds) + 1.0) * SIzel
      ELSE
         !         user's location
         labx(1) = XLen * (LOclgd(1))
         labx(2) = labx(1) + 5.0 * SIzel
         laby(1) = LOclgd(2) * yylen - (2.0 * (real(Legnds - 1)) + 1.0) * SIzel
      END IF
      laby(2) = laby(1)

      IF (PAttrn(K)/=0) THEN
         !         use shading for legend
         laby(1) = laby(1) - 0.5 * SIzel
         laby(2) = laby(2) - 0.5 * SIzel
         DO i = 1, 4
            labx4(i) = labx(i / 3 + 1)
            laby4(i) = laby(i / 3 + 1)
         END DO
         laby4(2) = laby4(2) + SIzel
         laby4(3) = laby4(3) + SIzel
         labx4(5) = labx4(1)
         laby4(5) = laby4(1)

         IF (PAttrn(K)/=1) THEN
            !           not hollow
            IF (PAttrn(K) == 2) THEN
               !             solid
               CALL gsfais(i1)
            ELSE
               !             hatch of some kind
               CALL gsfais(i3)
               CALL gsfasx(PAttrn(K))
               CALL gsfasi(PAttrn(K))
            END IF
            !           fill it
            CALL gfa(i5, labx4, laby4)
         END IF

         !         do border
         CALL gpl(i5, labx4, laby4)
         laby(1) = laby(1) + 0.5 * SIzel
         laby(2) = laby(2) + 0.5 * SIzel
      END IF

      IF (SYmbl(K) > 0) THEN
         !         using symbol, show it
         CALL gmark1(SYmbl(K), hgt, labx(1), laby(1))
         CALL gmark1(SYmbl(K), hgt, labx(2), laby(2))
      END IF
      IF (LNtyp(K)/=0 .AND. PAttrn(K) == 0) THEN
         !         using line, show it
         itmp = LNtyp(K)
         CALL gsln(itmp)
         CALL gpl(i2, labx, laby)
      END IF

      yp = laby(1) - 0.5 * SIzel
      xp = labx(2) + 3.0 * SIzel
      WRITE(label, 99001)(LBc(j, K), j = 1, 20)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(80A1)
      !                    NOTE: Set attributes for text?
      !       set color to black/white
      CALL gstxci(LBcolr)
      ihv = 1
      CALL angtx(xp, yp, label, ihv)
      Legnds = Legnds + 1
   END IF

END SUBROUTINE legndc


SUBROUTINE addtxt(Xp, Yp, Sizel, Nchr, Cpr, Ctxt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Xp
   REAL, INTENT(IN) :: Yp
   REAL, INTENT(IN) :: Sizel
   INTEGER, INTENT(IN) :: Nchr
   INTEGER, INTENT(IN) :: Cpr
   CHARACTER(1), INTENT(IN), DIMENSION(120) :: Ctxt
   !
   ! Local variable declarations
   !
   CHARACTER(120) :: chr
   INTEGER :: i, i1, i2, ihv
   REAL :: xpos, ypos
   EXTERNAL angtx, gschup
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine adds text to the plot.

   !     + + + KEYWORDS + + +
   !     DISSPLA

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XP     - horizontal location on plot, in world coordinates
   !     YP     - vertical location on plot, in world coordinates
   !     SIZEL  - height of lettering, in world coordinates
   !     NCHR   - number of characters to use (max of 120)
   !     CPR    - characters per line
   !     CTXT   - text to be written

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +
   !     (none)

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1
   i2 = Cpr
   xpos = Xp
   ypos = Yp
   CALL gschup(0.0, 1.0)
   Loop_1_1: DO

      WRITE(chr, 99001)(Ctxt(i), i = i1, i2)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(120A1)
      ihv = 1
      CALL angtx(xpos, ypos, chr, ihv)
      i1 = i1 + Cpr
      i2 = i2 + Cpr
      IF (i2 > Nchr) i2 = Nchr
      ypos = ypos - 1.5 * Sizel
      IF (i1 >= Nchr) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE addtxt


SUBROUTINE matchl(Auxmax, Sizel, Pmin, Pmax, Ytype, Tics, Rmax1)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Auxmax
   REAL, INTENT(IN) :: Sizel
   REAL, INTENT(IN) :: Pmin
   REAL, INTENT(IN) :: Pmax
   INTEGER, INTENT(IN) :: Ytype
   INTEGER, INTENT(IN) :: Tics
   REAL, INTENT(OUT) :: Rmax1
   !
   ! Local variable declarations
   !
   INTEGER :: decpla, i, idum, iflg, len, maxy, miny, mxlen, olen, sigdig
   INTEGER, EXTERNAL :: lenstr
   REAL :: rmax2, xdum, xp, xpmin, yinc, yvalue
   CHARACTER(1), DIMENSION(12) :: str
   EXTERNAL adcoma, clnsft, decchx
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine finds position to line up axes labels when both
   !     main and auxilary plots are used.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     AUXMAX - maximum scale value for auxilary axis
   !     SIZEL  - height of lettering, in world coordinates
   !     PMIN   - minimum value to be plotted on main axis
   !     PMAX   - maximum value to be plotted on main axis
   !     YTYPE  - scale for Y-axis (left first, right second)
   !              0 - none
   !              1 - arithmetic
   !              2 - logarithmic
   !     TICS   - number of tic marks on left y-axis
   !     RMAX1  - offset in world coordinates for bottom of axis label

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !       Determine max # char to label axis
   xdum = Auxmax / 2.0
   sigdig = 5
   decpla = 4
   len = 12
   iflg = 1
   CALL decchx(xdum, len, sigdig, decpla, str)
   CALL clnsft(len, iflg, str, olen, idum)
   IF (xdum >= 1000.0) THEN
      CALL adcoma(len, str)
      olen = lenstr(len, str)
   END IF
   mxlen = olen
   CALL decchx(Auxmax, len, sigdig, decpla, str)
   CALL clnsft(len, iflg, str, olen, idum)
   IF (Auxmax >= 1000.0) THEN
      CALL adcoma(len, str)
      olen = lenstr(len, str)
   END IF
   IF (olen > mxlen) mxlen = olen
   Rmax1 = -0.8 * Sizel * (real(mxlen) + 1.0)
   Rmax1 = Rmax1 - Sizel

   !       now find position for left Y-axis
   IF (Ytype == 1) THEN
      !         arithmetic axis
      yvalue = Pmin
      yinc = (Pmax - Pmin) / real(Tics)
      iflg = 1
      CALL decchx(yinc, len, sigdig, decpla, str)
      CALL clnsft(len, iflg, str, olen, decpla)
      iflg = 0
      xpmin = -Sizel
      DO i = 1, 11
         CALL decchx(yvalue, len, sigdig, decpla, str)
         CALL clnsft(len, iflg, str, olen, idum)
         IF (yvalue >= 1000.0) THEN
            CALL adcoma(len, str)
            olen = lenstr(len, str)
         END IF
         xp = -0.8 * Sizel * (real(olen) + 1.5)
         IF (xp < xpmin) xpmin = xp
         yvalue = yvalue + yinc
      END DO
      rmax2 = xpmin - Sizel
   ELSE IF (Ytype == 2) THEN
      !         log axis
      xpmin = -Sizel
      maxy = int(1.01 * alog10(Pmax))
      miny = int(1.01 * alog10(Pmin))
      iflg = 1
      IF (miny >= 3 .AND. maxy <= 5) THEN
         DO i = miny, maxy
            yvalue = 10.0**i
            CALL decchx(yvalue, len, sigdig, decpla, str)
            CALL clnsft(len, iflg, str, olen, idum)
            IF (yvalue >= 1000.0) THEN
               CALL adcoma(len, str)
               olen = lenstr(len, str)
            END IF
            xp = -0.8 * Sizel * (real(olen) + 1.0)
            IF (xp < xpmin) xpmin = xp
         END DO
      ELSE
         !           big numbers so using logs
         xpmin = -0.8 * Sizel * 6.0
      END IF
      rmax2 = xpmin - Sizel
   END IF
   IF (rmax2 < Rmax1) Rmax1 = rmax2

END SUBROUTINE matchl


SUBROUTINE pltitl(Title, Sizel, Xlen, Botom)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(1), INTENT(IN), DIMENSION(240) :: Title
   REAL, INTENT(IN) :: Sizel
   REAL, INTENT(IN) :: Xlen
   REAL, INTENT(OUT) :: Botom
   !
   ! Local variable declarations
   !
   REAL, EXTERNAL :: anglen
   CHARACTER(1), DIMENSION(1) :: blnk
   INTEGER :: ihv, j, loc1, loc2, loc3, mxl, tlen, totlen
   INTEGER, SAVE :: l1, l240
   INTEGER, EXTERNAL :: lenstr, strfnd
   CHARACTER(1), DIMENSION(1), SAVE :: nxtlne
   CHARACTER(1), DIMENSION(240) :: titl
   REAL :: xp, yp
   EXTERNAL angtxa, chrchr, gschup, lftstr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine plots the title at the bottom of the plot.
   !     Can plot up to 3 lines.  Next lines are indicated in the TITLE
   !     string with an '&'.  The first line is centered, ignoring
   !     leading and trailing blanks.  The second and third lines start
   !     in the same position as the first line so are not centered.

   !     + + + KEYWORDS + + +
   !     GKS

   !     + + + DUMMY ARGUMENT + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     TITLE  - title of plot
   !     SIZEL  - height of lettering, in world coordinates
   !     XLEN   - length of X-axis, in world coordinates
   !     BOTOM  - location of botom line of label in world
   !              coordinates below axis

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA l1, l240, nxtlne/1, 240, "&"/

   !     + + + END SPECIFICATIONS + + +

   !     put title in local array
   CALL chrchr(l240, Title, titl)

   CALL gschup(0.0, 1.0)
   !     maximum space available in characters
   mxl = int(1.2 * Xlen / (0.85 * Sizel))
   !     limit maximum size of single line to 149 characters
   IF (mxl > 149) mxl = 149
   CALL lftstr(l240, titl)
   totlen = lenstr(l240, titl)
   !     TOTLEN is total length less trailing blanks

   IF (totlen > 0) THEN
      !       locate position before first '&'
      loc1 = strfnd(totlen, titl, l1, nxtlne) - 1
      IF (loc1 <= 0) loc1 = totlen
      !       get length without trailing blanks to first '&'
      tlen = lenstr(loc1, titl(1))
      !       limit length to space available
      IF (tlen > mxl) tlen = mxl
      !       plot the first line
      yp = Botom - 2.0 * Sizel
      xp = 0.5 * Xlen - 0.5 * anglen(tlen, titl(1))
      ihv = 1
      IF (tlen > 0) CALL angtxa(xp, yp, tlen, titl, ihv)

      IF (tlen < totlen) THEN
         !         check for non-blanks for a second line
         loc1 = loc1 + 2
         !         get length of remaining string to process
         j = l240 + 1 - loc1
         !         find next '&'
         loc2 = strfnd(j, titl(loc1), l1, nxtlne)
         IF (loc2 > 0) THEN
            loc2 = loc2 + loc1 - 2
         ELSE
            loc2 = totlen
         END IF
         j = loc2 + 1 - loc1
         IF (j > 0) THEN
            tlen = lenstr(j, titl(loc1))
         ELSE
            tlen = 0
         END IF
         IF (tlen > 0) THEN
            !           plot the second line
            yp = yp - 1.75 * Sizel
            ihv = 1
            CALL angtxa(xp, yp, tlen, titl(loc1), ihv)
            IF (loc2 < 238) THEN
               !             check for non-blanks for a third line (same as above)
               loc2 = loc2 + 2
               j = l240 + 1 - loc2
               loc3 = strfnd(j, titl(loc2), l1, nxtlne)
               IF (loc3 > 0) THEN
                  loc3 = loc3 + loc2 - 2
               ELSE
                  loc3 = totlen
               END IF
               j = loc3 - loc2 + 1
               IF (j > 0) THEN
                  tlen = lenstr(j, titl(loc2))
               ELSE
                  tlen = 0
               END IF
               IF (tlen > 0) THEN
                  !               plot the third line
                  yp = yp - 1.75 * Sizel
                  ihv = 1
                  CALL angtxa(xp, yp, tlen, titl(loc2), ihv)
               END IF
            END IF
         END IF
      END IF
   END IF

   !     try to flush out buffer
   xp = xp - Sizel
   tlen = 1
   blnk(1) = " "
   CALL angtxa(xp, yp, tlen, blnk, ihv)

END SUBROUTINE pltitl


SUBROUTINE angtx(Xpos, Ypos, Str, Hv)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Xpos
   REAL, INTENT(IN) :: Ypos
   CHARACTER(*), INTENT(IN) :: Str
   INTEGER, INTENT(IN) :: Hv
   !
   ! Local variable declarations
   !
   INTEGER :: clen, i
   CHARACTER(1), DIMENSION(240) :: cstr
   EXTERNAL angtxa
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     routine to write out graphics strings of any size one
   !     character at a time.  It converts a character*(*) string
   !     into a character*1 array, then call routine to write it out

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XPOS   - x-coordinate of position to start writing string
   !     YPOS   - y-coordinate of position to start writing string
   !     STR    - character string
   !     HV     - 1-horizontal lettering,   2- vertical lettering

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     get length of character string
   clen = len(Str)
   !     read string into character*1 array
   READ(Str, 99001)(cstr(i), i = 1, clen)

   !     + + + DATA INITIALIZATIONS + + +

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(240A1)

   !     call routine to output character*1 array
   CALL angtxa(Xpos, Ypos, clen, cstr, Hv)

END SUBROUTINE angtx


SUBROUTINE auxaxe(Xlen, Ylen, Alen, Sizel, Yalabl, Tics, Pmin, Pmax, Rmax)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Xlen
   REAL, INTENT(IN) :: Ylen
   REAL, INTENT(IN) :: Alen
   REAL, INTENT(IN) :: Sizel
   CHARACTER(1), INTENT(IN), DIMENSION(80) :: Yalabl
   INTEGER, INTENT(IN) :: Tics
   REAL, INTENT(IN) :: Pmin
   REAL, INTENT(IN) :: Pmax
   REAL, INTENT(OUT) :: Rmax
   !
   ! Local variable declarations
   !
   REAL, EXTERNAL :: anglen
   REAL :: base, dif, val, xp, yp
   INTEGER :: decpla, i, ib, idum, iflg, ihv, ipos, itmp, k, len, max, nl, olen, sigdig, tlen
   REAL, SAVE :: mi, one, zero
   CHARACTER(1), SAVE :: nxtlne
   INTEGER, DIMENSION(6) :: pos1, pos2
   CHARACTER(1), DIMENSION(14) :: str
   INTEGER, EXTERNAL :: strlnx
   REAL, DIMENSION(5) :: xpp, ypp
   EXTERNAL angtxa, clnsft, decchx, gpl, gschup, gsfaci, gsplci, gspmci, gstxci, lftstr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine labels the axis for the auxilary plot.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XLEN   - length of x-axis, in world coordinates
   !     YLEN   - length of y-axis or length of main Y-axis and
   !              auxilary axis plus small space between, in world
   !              coordinates
   !     ALEN   - auxilary plot axis length
   !     SIZEL  - height of lettering, in world coordinates
   !     YALABL - label for auxilary plot on top
   !     TICS   - number of tics on axis less one on bottom
   !     PMIN   - minimum value for axis
   !     PMAX   - maximum value for axis
   !     RMAX   - inches from axis for bottom of label

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA nxtlne/"&"/, mi/ -1.0/, zero/0.0/, one/1.0/

   !     + + + END SPECIFICATIONS + + +

   !     set color code for axes
   ib = 1

   len = 14
   decpla = 4
   sigdig = 5
   base = Ylen + 1.5 * Sizel

   !     add label
   CALL gsplci(ib)
   CALL gspmci(ib)
   CALL gsfaci(ib)
   CALL gstxci(ib)

   !     Make box, begin and end at lower left
   ypp(1) = base
   ypp(2) = base + Alen
   ypp(3) = base + Alen
   ypp(4) = base
   ypp(5) = base
   xpp(1) = 0.0
   xpp(2) = 0.0
   xpp(3) = Xlen
   xpp(4) = Xlen
   xpp(5) = 0.0
   itmp = 5
   CALL gpl(itmp, xpp, ypp)
   !     add tics
   dif = Alen / real(Tics)
   itmp = 2
   xpp(1) = 0.0
   xpp(2) = 0.5 * Sizel
   DO i = 2, Tics
      ypp(1) = base + real(i - 1) * dif
      ypp(2) = ypp(1)
      CALL gpl(itmp, xpp, ypp)
   END DO
   xpp(1) = Xlen
   xpp(2) = Xlen - 0.5 * Sizel
   DO i = 2, Tics
      ypp(1) = base + real(i - 1) * dif
      ypp(2) = ypp(1)
      CALL gpl(itmp, xpp, ypp)
   END DO

   yp = base - 0.4 * Sizel
   xp = -0.8 * Sizel * 2.0
   olen = 1
   ihv = 1
   iflg = 1
   dif = (Pmax - Pmin) / real(Tics)
   DO k = 1, Tics + 1
      val = Pmin + dif * real(k - 1)
      CALL decchx(val, len, sigdig, decpla, str)
      CALL clnsft(len, iflg, str, olen, idum)
      xp = -0.8 * Sizel * (real(olen) + 1.0)
      yp = base + real(k - 1) * Alen / real(Tics) - 0.5 * Sizel
      CALL angtxa(xp, yp, olen, str, ihv)
   END DO

   !     determine max # char/line
   max = int(Alen / (0.75 * Sizel)) + 2
   IF (max > 40) max = 40
   !     determine number of lines
   nl = 1
   DO k = 1, 80
      IF (Yalabl(k) == nxtlne .AND. nl < 7) THEN
         pos2(nl) = k
         nl = nl + 1
      END IF
   END DO

   !     set begin and end positions of each line in buffer
   pos1(1) = 1
   k = 1
   Loop_1_1: DO
      pos1(k + 1) = pos2(k) + 1
      pos2(k) = pos2(k) - 1
      k = k + 1
      IF (k >= nl) THEN
         pos2(nl) = 80

         !     write(fe,*) 'max,nl=',max,nl
         !     write(fe,*) 'pos1=',pos1
         !     write(fe,*) 'pos2=',pos2
         !     write(fe,*) 'rmax=',rmax
         !     set to write up side
         CALL gschup(mi, zero)
         !     plot the lines
         DO i = 1, nl
            len = pos2(i) + 1 - pos1(i)
            ipos = pos1(i)
            CALL lftstr(len, Yalabl(ipos))
            tlen = strlnx(len, Yalabl(ipos))
            !       write(fe,*) 'i,len,tlen=',i,len,tlen
            IF (tlen > 0) THEN
               IF (tlen > max) tlen = max
               xp = Rmax - real(nl - i) * 1.75 * Sizel
               yp = base + Alen * 0.5 - 0.5 * anglen(tlen, Yalabl(ipos))
               ihv = 2
               CALL angtxa(xp, yp, tlen, Yalabl(ipos), ihv)
            END IF
         END DO

         CALL gschup(zero, one)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE auxaxe


SUBROUTINE labyax(Lbaxis, Sizel, Aux, Xpmin, Lftrt, Xlen, Ylen)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(1), INTENT(IN), DIMENSION(80) :: Lbaxis
   REAL, INTENT(IN) :: Sizel
   REAL, INTENT(IN) :: Aux
   REAL, INTENT(IN) :: Xpmin
   INTEGER, INTENT(IN) :: Lftrt
   REAL, INTENT(IN) :: Xlen
   REAL, INTENT(IN) :: Ylen
   !
   ! Local variable declarations
   !
   REAL, EXTERNAL :: anglen
   INTEGER :: ihv, ilen, ipos, irpt, len
   INTEGER, SAVE :: l1, l80
   REAL :: m1, xp, yp, zero
   CHARACTER(1), DIMENSION(1), SAVE :: nxtlne
   INTEGER, EXTERNAL :: strfnd, strlnx
   EXTERNAL angtxa, gschup, lftstr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine titles the left or right y-axis.

   !     + + + KEYWORDS + + +
   !     DISSPLA

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITION + + +
   !     LBAXIS - character string for axis label
   !     SIZEL  - height of lettering, in world coordinates
   !     AUX    - location of label if < 0.0 for alignment with auxilary
   !              plot
   !     XPMIN  - minimum distance title must be from axis in
   !              world coordinates
   !     LFTRT  - axis indicator
   !              1 - left axis
   !              2 - right axis
   !     XLEN   - length of X-axis, in world coordinates
   !     YLEN   - length of y-axis or lenght of main Y-axis and
   !              auxilary axis plus small space between, in world
   !              coordinates

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA l1, l80, nxtlne/1, 80, "&"/

   !     + + + END SPECIFICATIONS + + +

   m1 = -1.0
   zero = 0.0
   CALL gschup(m1, zero)
   !     IRPT is a repeat flag for multiple lines of axis title
   irpt = 1
   ipos = 1
   ilen = strfnd(l80, Lbaxis, l1, nxtlne) - 1
   IF (ilen <= 0) THEN
      ilen = 80
      irpt = 0
   END IF
   Loop_1_1: DO

      !       determine x position of line
      IF (Lftrt == 2) THEN
         !         axis on right side
         xp = Xlen + 2.0 * Sizel + abs(Xpmin)
         IF (irpt == 2) xp = xp + 1.75 * Sizel
      ELSE IF (Aux < 0.0) THEN
         !         auxilary axis used, so must align axis on left
         xp = Aux
         IF (irpt == 1) xp = xp - 1.75 * Sizel
      ELSE
         !         axis on left side
         xp = -abs(Xpmin) - Sizel
         IF (irpt == 1) xp = xp - 1.75 * Sizel
      END IF

      !       determine y position of line
      CALL lftstr(ilen, Lbaxis(ipos))
      len = strlnx(ilen, Lbaxis(ipos))
      yp = Ylen * 0.5 - 0.5 * anglen(len, Lbaxis(ipos))
      ihv = 2
      IF (len > 0) CALL angtxa(xp, yp, len, Lbaxis(ipos), ihv)

      IF (irpt == 1) THEN
         irpt = 2
         ipos = ilen + 2
         IF (ipos > 80) irpt = 0
         ilen = l80 + 1 - ipos
      ELSE
         irpt = 0
      END IF
      IF (irpt/=2) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE labyax


SUBROUTINE labxax(Lbaxis, Sizel, Xlen, Botom)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(1), INTENT(IN), DIMENSION(80) :: Lbaxis
   REAL, INTENT(IN) :: Sizel
   REAL, INTENT(IN) :: Xlen
   REAL, INTENT(OUT) :: Botom
   !
   ! Local variable declarations
   !
   REAL, EXTERNAL :: anglen
   INTEGER :: ihv, ilen, ipos, len
   INTEGER, SAVE :: l1, l80
   CHARACTER(1), DIMENSION(1), SAVE :: nxtlne
   REAL :: one, xp, yp, zero
   INTEGER, EXTERNAL :: strfnd, strlnx
   EXTERNAL angtxa, gschup, lftstr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine titles the x axis.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITION + + +
   !     LBAXIS - character string for axis label
   !     SIZEL  - height of lettering, in world coordinates
   !     XLEN   - length of X-axis, in world coordinates
   !     BOTOM  - location of botom line of label in world
   !              coordinates below axis

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA l1, l80, nxtlne/1, 80, "&"/

   !     + + + END SPECIFICATIONS + + +

   zero = 0.0
   one = 1.0
   CALL gschup(zero, one)
   ilen = strfnd(l80, Lbaxis, l1, nxtlne) - 1
   ipos = 1
   IF (ilen <= 0) ilen = 80
   CALL lftstr(ilen, Lbaxis)
   len = strlnx(ilen, Lbaxis(ipos))
   xp = Xlen * 0.5 - 0.5 * anglen(len, Lbaxis(ipos))
   yp = -4.0 * Sizel
   ihv = 1
   IF (len > 0) CALL angtxa(xp, yp, len, Lbaxis(ipos), ihv)

   IF (ilen < 79) THEN
      !       must be second line
      ipos = ilen + 2
      ilen = l80 + 1 - ipos
      CALL lftstr(ilen, Lbaxis(ipos))
      len = strlnx(ilen, Lbaxis(ipos))
      xp = Xlen * 0.5 - 0.5 * anglen(len, Lbaxis(ipos))
      yp = -5.75 * Sizel
      ihv = 1
      IF (len > 0) CALL angtxa(xp, yp, len, Lbaxis(ipos), ihv)
   END IF

   Botom = yp

END SUBROUTINE labxax


FUNCTION angln(Slen, Cbuf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   REAL :: angln
   INTEGER :: Slen
   CHARACTER(*), INTENT(IN) :: Cbuf
   !
   ! Local variable declarations
   !
   REAL, EXTERNAL :: anglen
   INTEGER :: clen, i
   CHARACTER(1), DIMENSION(240) :: cstr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine computes the length of a character string in world
   !     corrdinates using GKS routines.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     SLEN   - length of character string
   !     CBUF   - character string to be plotted

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     get length of character string
   clen = len(Cbuf)
   IF (clen > Slen) clen = Slen
   IF (clen > 240) clen = 240

   !     read string into character*1 array
   READ(Cbuf, 99001)(cstr(i), i = 1, clen)

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(240A1)

   angln = anglen(Slen, cstr)

END FUNCTION angln

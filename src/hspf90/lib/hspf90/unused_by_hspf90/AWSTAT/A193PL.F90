!

SUBROUTINE fplot(Messfl, Sclu, X, Sz, C, Se, N, Nz, Ilh, Nmdays, Statn, Gdevty, Logarh, Nsm, Nem)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PA193.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: N
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   REAL, INTENT(IN), DIMENSION(N) :: X
   REAL, INTENT(IN), DIMENSION(N) :: Sz
   REAL, INTENT(IN), DIMENSION(27) :: C
   REAL, INTENT(IN), DIMENSION(27) :: Se
   INTEGER, INTENT(IN) :: Nz
   INTEGER, INTENT(IN) :: Ilh
   INTEGER, INTENT(IN) :: Nmdays
   CHARACTER(1), INTENT(IN), DIMENSION(80) :: Statn
   INTEGER, INTENT(IN) :: Gdevty
   INTEGER, INTENT(IN) :: Logarh
   INTEGER, INTENT(IN) :: Nsm
   INTEGER, INTENT(IN) :: Nem
   !
   ! Local variable declarations
   !
   CHARACTER(1), SAVE :: blnk
   CHARACTER(1), DIMENSION(5), SAVE :: cd, ch
   CHARACTER(1), DIMENSION(80) :: cdum, cx, cy
   CHARACTER(1), DIMENSION(4), SAVE :: cf, cl
   REAL, EXTERNAL :: gausex, srmax, srmin
   INTEGER, DIMENSION(4), SAVE :: gbvalf, gtics
   INTEGER, DIMENSION(2), SAVE :: gcl, gcv, gln, gpt, gsy
   CHARACTER(1), DIMENSION(20, 4) :: glb
   REAL, DIMENSION(2) :: gloc
   REAL, DIMENSION(4) :: gplmn, gplmx, vmax, vmin
   REAL, SAVE :: gsizel, gxlen, gxpage, gxphys, gylen, gypage, gyphys, r0
   CHARACTER(1), DIMENSION(240) :: gtitl
   INTEGER, DIMENSION(4) :: gtran, which
   INTEGER :: i, iimax, iimin, imax, imin, ipos, len, loc, lx, np, nzp, olen, retcod, sgrp
   INTEGER, SAVE :: i1, i2, i240, i3, i4, i5, i80, l20
   INTEGER, DIMENSION(2) :: ll
   CHARACTER(1), DIMENSION(12, 3), SAVE :: mc
   REAL, DIMENSION(MXYRS) :: tmp
   REAL :: xmax, xmin, ymax, ymin, z
   EXTERNAL chrchr, copyi, gettxt, gpcurv, gpdata, gplabl, gplbxb, gpledg, gpncrv, gpscle, gpsize, &
         & gpvar, gpwcxy, intchr, scalit, zipc
   !
   ! End of declarations
   !

   !     + +  PURPOSE + + +
   !     Fill graphics common block with default values for
   !     Log-Pearson type plot.

   !     + + + HISTORY + + +
   !     kmf, Oct 24, 2000 - removed call to gpdevc and related call
   !                         to anprgt.  gpdevc was changing the
   !                         output device when it shouldn't, causing
   !                         some output file formats to have changing
   !                         plot sizes when more than one plot was
   !                         output to a file.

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
   !     ILH    - flag for statistic
   !              1 - n-day high flow
   !              2 - n-day low flow
   !              3 - month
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

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATION + + +
   DATA i1, i2, i3, i4, i5, i80, i240, blnk, r0/1, 2, 3, 4, 5, 80, 240, " ", 0.0/
   DATA gcv/6, 6/, gln/0, 1/, gsy/4, 0/, gpt/0, 0/, gcl/1, 1/, l20/20/
   DATA cl/"l", "o", "w", " "/, ch/"h", "i", "g", "h", " "/cf/"f", "l", "o", "w"/, cd/"-", "d", &
         &"a", "y", " "/
   DATA gbvalf, gtics/4*1, 4*10/
   DATA gsizel, gxpage, gypage, gxphys, gyphys, gxlen, gylen/0.11, 10.0, 8.0, 1.5, 1.5, 7.5, 5.0/
   DATA mc/"J", "a", "n", "F", "e", "b", "M", "a", "r", "A", "p", "r", "M", "a", "y", "J", "u", &
         &"n", "J", "u", "l", "A", "u", "g", "S", "e", "p", "O", "c", "t", "N", "o", "v", "D", "e",&
         &"c"/

   !    + + + OUTPUT FORMATS + + +
   !    (keep in code for general information)
   ! 400 FORMAT ('0','THE FOLLOWING DATA VALUE ',F13.3,' WITH ASSOCIATED ',
   !    1'PROBABILITY OF ',F7.4,' WAS NOT PLOTTED'/)
   ! 410 FORMAT ('0','THE FOLLOWING COMPUTED VALUE ',F13.3,' WITH ASSOCIAT'
   !    1,'ED PROBABILITY OF ',F7.4,' WAS NOT PLOTTED'/)
   ! 420 FORMAT (' ',60X,'PROBABILITY'/' ',7X,'0.995 0.99',11X,'0.95',4X,'0
   !    1.90',5X,'0.80',14X,'0.50',14X,'0.20',5X,'0.1',7X,'0.04',3X,'0.02',
   !    22X,'0.01',1X,'0.005',1X)
   ! 450 FORMAT (' ',7X,'1.005 1.01',11X,'1.05',4X,'1.11',5X,'1.25',15X,'2'
   !    1,17X,'5',7X,'10',8X,'25',5X,'50',4X,'100',2X,'200'/' ',56X,'RECURR
   !    2ENCE INTERVALS',1X//)
   ! 460 FORMAT ('0','THE FOLLOWING SYMBOLS MAY APPEAR IN THE PLOT'/' ','X
   !    1- AN INPUT DATA VALUE'/' ','* - A CALCULATED VALUE'/' ','O - A CAL
   !    2CULATED VALUE AND ONE DATA VALUE AT SAME POSITION'/' ','2 - TWO IN
   !    3PUT DATA VALUES PLOTTED AT SAME POSITION'/' ','3 - THREE INPUT DAT
   !    4A VALUES PLOTTED AT SAME POSITION'/' ','A - A CALCULATED VALUE AND
   !    5 TWO DATA VALUES AT SAME POSITION'/' ','B - A CALCULATED VALUE AND
   !    6 THREE DATA VALUES AT SAME POSITION')
   ! 470 FORMAT ('0','NOTE -- THE INPUT DATA VALUES ARE BASED ON NON-ZERO V
   !    1ALUES AND TOTAL (NON-ZERO + ZERO VALUES) SAMPLE SIZE.')
   ! 480 FORMAT (' ',8X,'THE CALCULATED VALUES ARE BASED ON ADJUSTED (UNCON
   !    1DITIONAL) PARAMETER VALUES.')

   !     + + + END SPECIFICATIONS + + +

   np = N
   IF (np > MXYRS) np = MXYRS
   nzp = Nz
   IF (nzp > MXYRS) nzp = MXYRS
   !kmf  removed call to gpdevc, Oct 24, 2000, kmf
   !kmf  set default device
   !kmf  IND = 39+ GDEVTY
   !kmf  CALL ANPRGT (IND,GDEVCD)
   !kmf  CALL GPDEVC (GDEVTY,GDEVCD)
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
   sgrp = 21
   len = 80
   CALL gettxt(Messfl, Sclu, sgrp, len, cy)
   CALL zipc(i240, blnk, gtitl)
   len = 80
   CALL chrchr(len, Statn, gtitl)
   CALL gplabl(lx, ll, r0, cy, cx, cdum, gtitl)
   !     also x-axis label
   CALL gplbxb(cx)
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
   IF (Ilh <= 2) THEN
      !       n-day high(1)/low(2) flow
      loc = 1
      len = 5
      CALL intchr(Nmdays, len, i1, olen, glb(loc, 1))
      loc = loc + olen
      CALL chrchr(i5, cd, glb(loc, 1))
      loc = loc + i5
      IF (Ilh == 2) THEN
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
   !     add 'flow'
   CALL chrchr(i4, cf, glb(loc, 1))

   CALL gpcurv(gcv, gln, gsy, gcl, gpt, glb)
   !     set plot sizes
   CALL gpsize(gsizel, gxpage, gypage, gxphys, gyphys, gxlen, gylen, r0)

END SUBROUTINE fplot

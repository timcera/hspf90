!

SUBROUTINE frqplg(Headng, Npkplt, Pklog, Syspp, Wrcpp, Weiba, Nplot, Sysrfc, Wrcfc, Fcxpg, Hstflg, &
      & Noclim, Climl, Climu)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXPK.INC'
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MXCV = 6, MXXY = 2 * MXCV
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Npkplt
   INTEGER, INTENT(IN) :: Nplot
   CHARACTER(80), INTENT(IN), DIMENSION(9) :: Headng
   REAL, INTENT(IN), DIMENSION(Npkplt) :: Pklog
   REAL, INTENT(IN), DIMENSION(Npkplt) :: Syspp
   REAL, INTENT(IN), DIMENSION(Npkplt) :: Wrcpp
   REAL, INTENT(IN) :: Weiba
   REAL, INTENT(IN), DIMENSION(Nplot) :: Sysrfc
   REAL, INTENT(IN), DIMENSION(Nplot) :: Wrcfc
   REAL, INTENT(IN), DIMENSION(Nplot) :: Fcxpg
   INTEGER, INTENT(IN) :: Hstflg
   INTEGER, INTENT(IN) :: Noclim
   REAL, INTENT(IN), DIMENSION(Nplot) :: Climl
   REAL, INTENT(IN), DIMENSION(Nplot) :: Climu
   !
   ! Local variable declarations
   !
   REAL, SAVE :: alen, epsiln, pp0, pp1, tics
   CHARACTER(1), SAVE :: blnk
   CHARACTER(1), DIMENSION(80), SAVE :: blnkln, yxlabl
   INTEGER, DIMENSION(MXCV), SAVE :: bvflg, color, pattrn
   CHARACTER(32), SAVE :: c1, c2, c3
   INTEGER :: cmptyp, cpr, i, iclos, idx, iwait, j, just, kntcv, lenobs, loc, lst, nchr, ncrv, &
         & nplot1, nplot2, nvar, olen, retcod, wsid, xtyp
   CHARACTER(1), DIMENSION(120) :: ctxt
   INTEGER, DIMENSION(MXCV) :: ctype, lntyp, symbl
   CHARACTER(33), SAVE :: cw
   REAL :: fxt, fyt, pmax, pmin, sizel, xlen, xpage, xphys, ylen, ypage, yphys
   INTEGER, SAVE :: l1, l10, l11, l12, l15, l2, l20, l21, l240, l3, l32, l33, l4, l40, l5, l50, &
         & l6, l7, l8, l80, l9
   CHARACTER(1), DIMENSION(20, MXCV) :: lbc
   CHARACTER(1), DIMENSION(160), SAVE :: lbv
   REAL, DIMENSION(2) :: loclgd
   REAL, DIMENSION(MXCV) :: plmn, plmx
   CHARACTER(50), SAVE :: s1
   CHARACTER(40), SAVE :: s2
   CHARACTER(20), SAVE :: s3, s4, s5, s6, s7, s8
   INTEGER, EXTERNAL :: strlnx
   CHARACTER(1), DIMENSION(240) :: titl
   INTEGER, DIMENSION(MXXY), SAVE :: transf, which
   REAL, DIMENSION(MXXY) :: vmax, vmin
   CHARACTER(1), DIMENSION(80) :: xlabl, ylabl
   INTEGER, DIMENSION(2) :: ytyp
   REAL, DIMENSION(MXPK) :: yx
   EXTERNAL anprgt, cvarar, decchr, gpcurv, gpdata, gplabl, gplbxb, gpledg, gpncrv, gpscle, &
         & gpsize, gptext, gpvar, gpwcxy, lftstr, pdnplt, pltone, pstupw, scalit, zipc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Log-normal frequency plot using GKS.  Plots four peak flow curves
   !     for the observed peaks and estimate peaks.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     HEADNG - 9 line header
   !     NPKPLT - number of observed peaks
   !     PKLOG  - log10 of observed peaks (plot with x and o)
   !     SYSPP  - systematic record standard deviates (-9999 for historic
   !              peaks) (plot with o) (prob non-exceedance)
   !     WRCPP  - WRC estimated standard deviates  (plot with x)
   !              (prob non-exceedance)
   !     WEIBA  - coefficient for plotting position
   !     NPLOT  - number of plot points in fitted curve
   !     SYSRFC - log10 ordinates of fitted curve, systematic record
   !              (plot with dashed line)
   !     WRCFC  - log10 ordinates of fitted curve, WRC estimates
   !              (plot with solid line)
   !     FCXPG  - tabular abscissa standard deviates for fitted curve
   !              (plot with dashed and solid line)
   !     HSPFLG - flag for use of historic info, 0-used, 1-not used
   !     NOCLIM - flag for confidence limits, 0-available, 1-not available
   !     CLIML  - log10 ordinates of fitted curve, lower confidence limits
   !     CLIMU  - log10 ordinates of fitted curve, upper confidence limits

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA pp1, pp0, epsiln/ -2.577, +2.879, 1.0E-6/
   DATA l15, l20, l21, l32, l33, l40, l50, l80, l240/15, 20, 21, 32, 33, 40, 50, 80, 240/
   DATA l1, l2, l3, l4, l5, l6, l7, l8, l9, l10, l11, l12/1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12/
   DATA tics, alen, blnk, blnkln, yxlabl, lbv/0, 0, " ", 80*" ", 80*" ", 160*" "/
   DATA pattrn/0, 0, 0, 0, 0, 0/
   DATA color/1, 1, 1, 1, 1, 1/
   DATA bvflg/4, 4, 4, 4, 4, 4/
   DATA which/1, 4, 1, 4, 1, 4, 1, 4, 1, 4, 1, 4/
   DATA transf/2, 0, 2, 0, 2, 0, 2, 0, 2, 0, 2, 0/
   DATA s1/"ANNUAL PEAK DISCHARGE & CUBIC FEET PER SECOND     "/
   DATA s2/"ANNUAL EXCEEDANCE PROBABILITY, PERCENT  "/
   DATA s3/"Bull. 17-B frequency"/
   DATA s4/"Systematic peaks    "/
   DATA s5/"Historical adjusted "/
   DATA s6/"Systematic frequency"/
   DATA s7/"Confidence limit up "/
   DATA s8/"Confidence limit low"/
   DATA c1/"NOTICE - Preliminary computation"/
   DATA c2/"User is responsible for         "/
   DATA c3/"assessment and interpretation.  "/
   DATA cw/"& Plotting position with WEIBA = "/

   !     + + + END SPECIFICATIONS + + +

   !     plot 8 variables and 4 curves
   !kmf  Nov 2000 add confidence limits
   ncrv = 4 - Hstflg
   !kmf  Nov 2000 add confidence limits
   !kmf  comment out for now
   !kmf  IF (NOCLIM .NE. 1) NCRV = NCRV + 2
   nvar = 2 * ncrv
   CALL gpncrv(ncrv, nvar)

   !     Y-axis label
   !     'ANNUAL PEAK DISCHARGE, IN CFS'
   CALL zipc(l80, blnk, ylabl)
   CALL cvarar(l50, s1, l50, ylabl)

   !     X-axis label
   !     'ANNUAL EXCEEDANCE PROBABILITY'
   CALL zipc(l80, blnk, xlabl)
   CALL cvarar(l40, s2, l40, xlabl)
   CALL gplbxb(xlabl)

   !     id, title, years
   CALL zipc(l240, blnk, titl)
   CALL cvarar(l80, Headng(9), l80, titl(1))
   CALL lftstr(l80, titl(1))

   IF (Weiba > epsiln) THEN
      !       non-standard coefficient for plotting position
      loc = strlnx(l80, titl) + 1
      CALL cvarar(l33, cw, l33, titl(loc))
      loc = loc + l33
      just = 1
      CALL decchr(Weiba, l7, just, olen, titl(loc))
   END IF

   !     add date to title
   loc = strlnx(l240, titl) + 1
   titl(loc) = "&"
   CALL cvarar(l21, Headng(7)(1:21), l21, titl(loc + 1))

   xtyp = 3
   ytyp(1) = 2
   ytyp(2) = 0
   CALL gplabl(xtyp, ytyp, alen, ylabl, yxlabl, blnkln, titl)

   loclgd(1) = 0.05
   loclgd(2) = 0.95
   CALL gpledg(loclgd)
   DO i = 1, ncrv
      ctype(i) = 6
   END DO

   nplot1 = 1
   nplot2 = Nplot
   !kmf  write (99,*) ' full wrc curve'
   !kmf  write (99,*) '            nplot =', nplot
   !kmf  write (99,*) '              pp0 =', pp0
   !kmf  write (99,*) '              pp1 =', pp1
   !kmf  write (99,*) '  wrc frequency courve:   fcxpg   wrcfc   sysrfc'
   DO i = 1, Nplot
      !       find last position to use for curve
      !kmf  write (99,3001) fcxpg(i), wrcfc(i), sysrfc(i)
      99001 FORMAT("                     ", 4F10.1)
      IF (Fcxpg(i) < pp0) nplot2 = i
      !       find first position to use for curve when log flow reasonable
      j = Nplot + 1 - i
      IF (Fcxpg(j) > pp1 .AND. Wrcfc(j) > -1.0) nplot1 = j
   END DO
   pmin = 1E20
   pmax = -1E20

   !     WRC frequency curve (solid line)

   !     'WRC FREQUENCY CURVE '
   CALL cvarar(l20, s3, l20, lbc(1, 1))
   lst = nplot2 - nplot1 + 1
   !kmf  write (99,*) ' '
   !kmf  write (99,*) '  ranges:  nplot1 =', nplot1
   !kmf  write (99,*) '           nplot2 =', nplot2
   !kmf  write (99,*) '            nplot =', nplot
   !kmf  write (99,*) '           npkplt =', npkplt
   !kmf  write (99,*) '  wrc frequency curve        yx    fcxpg   wrcfc'
   DO i = nplot1, nplot2
      yx(i) = 10.0**Wrcfc(i)
      IF (yx(i) > pmax) pmax = yx(i)
      IF (yx(i) < pmin) pmin = yx(i)
      !kmf  write (99,3001) yx(i), fcxpg(i), wrcfc(i)
   END DO
   symbl(1) = 0
   lntyp(1) = 1
   idx = 1
   CALL gpdata(idx, lst, yx(nplot1), retcod)
   idx = 2
   CALL gpdata(idx, lst, Fcxpg(nplot1), retcod)

   !     observed peaks

   !     'OBSERVED PEAKS      ' (plot o)
   CALL cvarar(l20, s4, l20, lbc(1, 2))
   lenobs = 0
   !kmf  write (99,*) '  observed peaks             yx    syspp   pklog'
   DO i = 1, Npkplt
      IF (Syspp(i) > -9.0 .AND. Syspp(i) < 9.0) THEN
         lenobs = lenobs + 1
         yx(i) = 10.0**Pklog(i)
         IF (yx(i) > pmax) pmax = yx(i)
         IF (yx(i) < pmin) pmin = yx(i)
         !kmf  write (99,3001) yx(i), syspp(i), pklog(i)
      END IF
   END DO
   symbl(2) = 8
   lntyp(2) = 0
   idx = 3
   CALL gpdata(idx, Npkplt, yx, retcod)
   idx = 4
   CALL gpdata(idx, Npkplt, Syspp, retcod)

   !     systematic record
   nplot1 = 1
   nplot2 = Nplot
   DO i = 1, Nplot
      !       find last position to use for curve
      IF (Fcxpg(i) < pp0) nplot2 = i
      !       find first position to use for curve when log flow reasonable
      j = Nplot + 1 - i
      IF (Fcxpg(j) > pp1 .AND. Sysrfc(j) > -1.0) nplot1 = j
   END DO
   lst = nplot2 - nplot1 + 1

   !     'SYSTEMATIC REC. FREQ' (dashed line)
   CALL cvarar(l20, s6, l20, lbc(1, 3))
   !kmf  write (99,*) '  systematic rec freq        yx    fcxpg   sysrfc'
   DO i = nplot1, nplot2
      yx(i) = 10.0**Sysrfc(i)
      IF (yx(i) > pmax) pmax = yx(i)
      IF (yx(i) < pmin) pmin = yx(i)
      !kmf  write (99,3001) yx(i), fcxpg(i), sysrfc(i)
   END DO
   symbl(3) = 0
   lntyp(3) = 2
   idx = 5
   CALL gpdata(idx, lst, yx(nplot1), retcod)
   idx = 6
   CALL gpdata(idx, lst, Fcxpg(nplot1), retcod)

   kntcv = 3

   !     Historic record

   IF (Hstflg == 0) THEN
      !       'HISTORICALLY ADJUST ' (plot x)
      kntcv = kntcv + 1
      CALL cvarar(l20, s5, l20, lbc(1, kntcv))
      !kmf  write (99,*) '  historically adjust        yx    wrcpp    pklog'
      DO i = 1, Npkplt
         yx(i) = 10.0**Pklog(i)
         IF (yx(i) > pmax) pmax = yx(i)
         IF (yx(i) < pmin) pmin = yx(i)
         !kmf  write (99,3001) yx(i), wrcpp(i), pklog(i)
      END DO
      symbl(kntcv) = 2
      lntyp(kntcv) = 0
      idx = idx + 1
      CALL gpdata(idx, Npkplt, yx, retcod)
      idx = idx + 1
      CALL gpdata(idx, Npkplt, Wrcpp, retcod)
   END IF
   !kmf  neither approach works, not sure what is wrong
   !kmf  may have to do with how data is shifted in arrays.
   !kmf  look at solving this at a later date for next release.
   !kmf  Nov 2000 - added option to plot confidence limits
   !kmf  IF (NOCLIM .NE. 1) THEN
   !       lower and upper confidence limits
   !kmf  write (99,*) '  confidence limits low      yx    fcxpg    climl'
   !kmf    J = 0
   !kmf    DO 70 I = NPLOT1, NPLOT2
   !kmf      IF (CLIML(I) .GT. -9.  .AND.  CLIML(I) .LT. 9) THEN
   !           good values
   !kmf  write (99,3001) yx(i), fcxpg(i), climl(i), climu(i)
   !kmf        J = J + 1
   !kmf        YX(J) = 10. ** CLIML(I)
   !kmf        IF (YX(J) .GT. PMAX) PMAX = YX(J)
   !kmf        IF (YX(J) .LT. PMIN) PMIN = YX(J)
   !kmf        YX(J+40) = 10. ** CLIMU(I)
   !kmf        IF (YX(J+40) .GT. PMAX) PMAX = YX(J+40)
   !kmf        IF (YX(J+40) .LT. PMIN) PMIN = YX(J+40)
   !kmf        YX(J+80) = FCXPG(I)
   !kmf      END IF
   !70     CONTINUE
   !       'confidence limits low' plot as dots
   !kmf    KNTCV = KNTCV + 1
   !kmf    CALL CVARAR ( L20, S7, L20, LBC(1,KNTCV) )
   !kmf    SYMBL(KNTCV) = 0
   !kmf    LNTYP(KNTCV) = 3
   !       'confidence limits up' plot as dots
   !kmf    KNTCV = KNTCV + 1
   !kmf    CALL CVARAR ( L20, S8, L20, LBC(1,KNTCV) )
   !kmf    SYMBL(KNTCV) = 0
   !kmf    LNTYP(KNTCV) = 3
   !       put data for both curves
   !kmf    IDX = IDX + 1
   !kmf    CALL GPDATA ( IDX, J, YX(1), RETCOD )
   !kmf    IDX = IDX + 1
   !kmf    CALL GPDATA ( IDX, J, YX(81), RETCOD )
   !kmf    IDX = IDX + 1
   !kmf    CALL GPDATA ( IDX, J, YX(41), RETCOD )
   !kmf    IDX = IDX + 1
   !kmf    CALL GPDATA ( IDX, J, YX(81), RETCOD )
   !kmf  END IF
   !kmf  save below for now
   !kmf  IF (NOCLIM .NE. 1) THEN
   !       'confidence limits low' plot as dots
   !kmf    KNTCV = KNTCV + 1
   !kmf    CALL CVARAR ( L20, S7, L20, LBC(1,KNTCV) )
   !kmf  write (99,*) '  confidence limits low      yx    fcxpg    climl'
   !kmf    DO 70 I = NPLOT1, NPLOT2
   !kmf      IF (CLIML(I) .GT. -9.  .AND.  CLIML(I) .LT. 9) THEN
   !kmf        YX(I) = 10. ** CLIML(I)
   !kmf        IF (YX(I) .GT. PMAX) PMAX = YX(I)
   !kmf        IF (YX(I) .LT. PMIN) PMIN = YX(I)
   !kmf  write (99,3001) yx(i), fcxpg(i), climl(i)
   !kmf      END IF
   !70     CONTINUE
   !kmf    SYMBL(KNTCV) = 0
   !kmf    LNTYP(KNTCV) = 3
   !kmf    IDX = IDX + 1
   !kmf    CALL GPDATA ( IDX, LST, YX(NPLOT1), RETCOD )
   !kmf    IDX = IDX + 1
   !kmf    CALL GPDATA ( IDX, LST, FCXPG(NPLOT1), RETCOD )
   !       'confidence limits up' plot as dots
   !kmf    KNTCV = KNTCV + 1
   !kmf    CALL CVARAR ( L20, S8, L20, LBC(1,KNTCV) )
   !kmf  write (99,*) '  confidence limits up       yx    fcxpg    climu'
   !kmf    DO 80 I = NPLOT1, NPLOT2
   !kmf      IF (CLIMU(I) .GT. -9.  .AND.  CLIMU(I) .LT. 9) THEN
   !kmf        YX(I) = 10. ** CLIMU(I)
   !kmf        IF (YX(I) .GT. PMAX) PMAX = YX(I)
   !kmf        IF (YX(I) .LT. PMIN) PMIN = YX(I)
   !kmf  write (99,3001) yx(i), fcxpg(i), climu(i)
   !kmf      END IF
   !80     CONTINUE
   !kmf    SYMBL(KNTCV) = 0
   !kmf    LNTYP(KNTCV) = 3
   !kmf    IDX = IDX + 1
   !kmf    CALL GPDATA ( IDX, LST, YX(NPLOT1), RETCOD )
   !kmf    IDX = IDX + 1
   !kmf    CALL GPDATA ( IDX, LST, FCXPG(NPLOT1), RETCOD )
   !kmf  END IF
   !kmf  Nov 2000 - end of new code for confidence limits

   !     set specs for each variable
   !kmf  vmin and vmax are never initialized               <-------
   CALL gpvar(vmin, vmax, which, transf, lbv)

   !     set which variable for which curve
   CALL gpwcxy(l1, l1, l2)
   CALL gpwcxy(l2, l3, l4)
   CALL gpwcxy(l3, l5, l6)
   CALL gpwcxy(l4, l7, l8)
   CALL gpwcxy(l5, l9, l10)
   CALL gpwcxy(l6, l11, l12)

   !     set specs for curves
   CALL gpcurv(ctype, lntyp, symbl, color, pattrn, lbc)

   !     set the min and max for the plot
   CALL scalit(ytyp(1), pmin, pmax, plmn(1), plmx(1))
   plmx(4) = 3.0
   plmn(4) = -3.0
   CALL gpscle(plmn, plmx, tics, bvflg)

   !     set plot sizes
   sizel = 0.11
   xpage = 10.0
   ypage = 8.0
   xphys = 1.5
   yphys = 1.5
   xlen = 7.0
   ylen = 5.0
   CALL gpsize(sizel, xpage, ypage, xphys, yphys, xlen, ylen, alen)

   !     put notice
   fyt = 6.0 * sizel / ylen
   fxt = ((32.0 + 7.0) * sizel * 0.7) / xlen
   cpr = 32
   nchr = 96
   CALL cvarar(l32, c1, l32, ctxt(1))
   CALL cvarar(l32, c2, l32, ctxt(33))
   CALL cvarar(l32, c3, l32, ctxt(65))
   CALL gptext(nchr, cpr, fyt, fxt, ctxt)

   !     do the plot
   wsid = 1
   CALL pstupw(wsid, retcod)
   CALL pltone
   !     exit from plot, dont wait
   iwait = 0
   CALL anprgt(l1, cmptyp)
   IF (cmptyp/=1) THEN
      !       dont close workstation
      iclos = 0
   ELSE
      !       close workstation on pc
      iclos = 1
   END IF
   CALL pdnplt(wsid, iclos, iwait)

END SUBROUTINE frqplg

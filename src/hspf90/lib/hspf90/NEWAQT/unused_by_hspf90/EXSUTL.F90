!

SUBROUTINE hsxini(Mxsite, Isubjc, Rertrm, Statdn, Rhsdt1)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXMAP.INC'
   INCLUDE 'PMXSEG.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxsite
   INTEGER, INTENT(INOUT), DIMENSION(23) :: Isubjc
   REAL, INTENT(INOUT), DIMENSION(10) :: Rertrm
   INTEGER, INTENT(INOUT), DIMENSION(Mxsite) :: Statdn
   REAL, INTENT(INOUT), DIMENSION(33 * Mxsite) :: Rhsdt1
   !
   ! Local variable declarations
   !
   INTEGER :: act, csl, cun, curmap, dtran, dtts, dttu, i0, i1, id, intact, inum, ival, mapbrd, &
         & mapdev, nmaps, sbcolr, sfcolr, sym, ubcolr, ufcolr
   CHARACTER(20) :: aname
   INTEGER, DIMENSION(MXSEG) :: atmaj, atmin, clr1, clr2, clr3
   INTEGER, DIMENSION(2) :: backcl, sedate, ssdate
   REAL, DIMENSION(MXMAP) :: basex, basey
   CHARACTER(64), DIMENSION(1) :: basnam
   CHARACTER(8) :: cblnk
   CHARACTER(8), DIMENSION(MXMAP) :: cmsid
   INTEGER, DIMENSION(6) :: edate, sdate
   INTEGER, DIMENSION(1) :: idsn, mapdum
   REAL, DIMENSION(1) :: lsize
   REAL :: msize, rval
   REAL, DIMENSION(2, MXMAP) :: rlat2, rlng2
   REAL, DIMENSION(MXSEG) :: rmax, rmin, wid1, wid2, wid3
   EXTERNAL cladd, clput, clputg, dtadd, dtinit, dtput, iniseg, mapini, modani, stcura, stnani, &
         & zipi, zipr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     initialize the state of the expert system

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MXSITE - max number of calibration sites
   !     ISUBJC - array of subjective judgements
   !     RERTRM - array of error terms
   !     STATDN - array of stats calculated flags
   !     RHSDT1 - array of error terms for each site

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     initialize error terms to defaults
   Rertrm(1) = 10.0
   Rertrm(2) = 0.01
   Rertrm(3) = 10.0
   Rertrm(4) = 15.0
   Rertrm(5) = 15.0
   Rertrm(6) = 2.5
   Rertrm(7) = 10.0
   Rertrm(8) = 15.0
   Rertrm(9) = 1.5
   Rertrm(10) = 30.0
   !     initialize subjective answers to undefined
   ival = -1
   inum = 23
   CALL zipi(inum, ival, Isubjc)
   !     initialize hspf output to undefined
   rval = -999.0
   inum = 33 * Mxsite
   CALL zipr(inum, rval, Rhsdt1)
   !     set all stat-done flags to zero since no stats have been
   !     calculated yet
   inum = Mxsite
   ival = 0
   CALL zipi(inum, ival, Statdn)

   i0 = 0
   i1 = 1
   !     init map border
   mapbrd = 2
   !     init map device
   mapdev = 1
   !     init map interact flag
   intact = 1
   rlat2(1, 1) = 24
   rlat2(2, 1) = 50
   rlng2(1, 1) = 66
   rlng2(2, 1) = 125
   !     init map
   nmaps = 1
   curmap = 1
   mapdum(1) = 0
   lsize(1) = 0.01
   sfcolr = 1
   ufcolr = 7
   sbcolr = 0
   ubcolr = 0
   backcl(1) = 0
   backcl(2) = 0
   basey(1) = 0.0
   basex(1) = 0.0
   basnam(1) = " "
   cmsid(1) = " "
   CALL mapini(nmaps, mapdev, mapbrd, intact, mapdum, mapdum, sfcolr, ufcolr, sbcolr, ubcolr, &
         & backcl, lsize, rlat2, rlng2, lsize(1), curmap, basnam, mapdum, basey, basex, &
         & lsize(1), mapdum, cmsid)
   !     init subsets of wdm file
   CALL cladd(i0, id)
   cblnk = "        "
   act = 1
   sym = 3
   cun = 4
   csl = 5
   msize = 2.0
   CALL clput(id, cblnk, cblnk, cblnk, act)
   CALL clputg(id, sym, cun, csl, msize)
   !     init date sets
   CALL dtinit
   act = 1
   sdate(1) = 1950
   sdate(2) = 1
   sdate(3) = 1
   sdate(4) = 0
   sdate(5) = 0
   sdate(6) = 0
   edate(1) = 1990
   edate(2) = 12
   edate(3) = 31
   edate(4) = 24
   edate(5) = 0
   edate(6) = 0
   ssdate(1) = 1
   ssdate(2) = 1
   sedate(1) = 12
   sedate(2) = 31
   dttu = 4
   dtts = 1
   dtran = 1
   CALL dtadd(i0, id)
   CALL dtput(id, act, cblnk, sdate, edate, ssdate, sedate, dttu, dtts, dtran)
   !     init animations
   CALL stnani(i1)
   CALL stcura(i1)
   atmaj(1) = 1
   atmin(1) = 1
   clr1(1) = 4
   clr2(1) = 3
   clr3(1) = 2
   idsn(1) = 101
   rmin(1) = 50
   rmax(1) = 100
   wid1(1) = 1
   wid2(1) = 1
   wid3(1) = 1
   CALL iniseg(i1, i1, atmaj, atmin, clr1, clr2, clr3, idsn, rmin, rmax, wid1, wid2, wid3)
   aname = "DEFAULT             "
   CALL modani(i1, aname)

END SUBROUTINE hsxini


SUBROUTINE hsxget(Ifl, Mxsen, Mxcov, Mxline, Mxcal, Mxsite, Mxstrm, Mxwdm, Emfg, Plclr, Plntyp, &
      & Psymbl, Ppatrn, Arhlog, Mapcov, Rlat, Rlng, Ucipth, Ivar, Rparm1, Rparm2, Rderr, &
      & Varcnt, Uncald, Rchnge, Rerror, Ipctfg, Isubjc, Rertrm, Nstats, Stat1, Sitenm, &
      & Calinm, Barea, Nsite, Cursit, Datcnt, Nwdm, Dcnvfg, Ststrm, Enstrm, Statdn, &
      & Sitnam, Pltpre, Lwdid, Lwdnam, Ccal, Dsn, Tcnv, Rhsdt1, Nanal, Adsn, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXMAP.INC'
   INCLUDE 'PMXSEG.INC'
   INCLUDE 'PMXWIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxsen
   INTEGER, INTENT(IN) :: Mxcov
   INTEGER, INTENT(IN) :: Mxline
   INTEGER, INTENT(IN) :: Mxcal
   INTEGER, INTENT(IN) :: Mxsite
   INTEGER, INTENT(IN) :: Mxstrm
   INTEGER, INTENT(IN) :: Mxwdm
   INTEGER, INTENT(IN) :: Ifl
   INTEGER, INTENT(IN) :: Emfg
   INTEGER, INTENT(OUT), DIMENSION(Mxsen) :: Plclr
   INTEGER, INTENT(OUT), DIMENSION(Mxsen) :: Plntyp
   INTEGER, INTENT(OUT), DIMENSION(Mxsen) :: Psymbl
   INTEGER, INTENT(OUT), DIMENSION(Mxsen) :: Ppatrn
   INTEGER, INTENT(OUT), DIMENSION(2) :: Arhlog
   INTEGER, INTENT(OUT), DIMENSION(Mxcov) :: Mapcov
   REAL, INTENT(INOUT), DIMENSION(2) :: Rlat
   REAL, INTENT(INOUT), DIMENSION(2) :: Rlng
   CHARACTER(64), INTENT(OUT) :: Ucipth
   INTEGER, INTENT(INOUT), DIMENSION(2) :: Ivar
   REAL, INTENT(OUT), DIMENSION(100) :: Rparm1
   REAL, INTENT(OUT), DIMENSION(100) :: Rparm2
   REAL, INTENT(OUT), DIMENSION(100, 19) :: Rderr
   INTEGER, INTENT(INOUT), DIMENSION(2) :: Varcnt
   INTEGER, INTENT(OUT) :: Uncald
   REAL, INTENT(OUT), DIMENSION(12) :: Rchnge
   REAL, INTENT(OUT), DIMENSION(12, 19) :: Rerror
   INTEGER, INTENT(OUT), DIMENSION(12) :: Ipctfg
   INTEGER, INTENT(OUT), DIMENSION(23) :: Isubjc
   REAL, INTENT(INOUT), DIMENSION(10) :: Rertrm
   INTEGER, INTENT(INOUT) :: Nstats
   REAL, INTENT(INOUT), DIMENSION(Mxcal * Mxsite, 33) :: Stat1
   CHARACTER(8), INTENT(INOUT), DIMENSION(Mxcal * Mxsite) :: Sitenm
   CHARACTER(8), INTENT(INOUT), DIMENSION(Mxcal * Mxsite) :: Calinm
   REAL, INTENT(INOUT), DIMENSION(Mxsite) :: Barea
   INTEGER, INTENT(INOUT) :: Nsite
   INTEGER, INTENT(INOUT) :: Cursit
   INTEGER, INTENT(INOUT) :: Datcnt
   INTEGER, INTENT(INOUT) :: Nwdm
   INTEGER, INTENT(INOUT) :: Dcnvfg
   INTEGER, INTENT(OUT), DIMENSION(6, Mxstrm) :: Ststrm
   INTEGER, INTENT(OUT), DIMENSION(6, Mxstrm) :: Enstrm
   INTEGER, INTENT(OUT), DIMENSION(Mxsite) :: Statdn
   CHARACTER(1), DIMENSION(20, Mxsite) :: Sitnam
   CHARACTER(8), INTENT(OUT) :: Pltpre
   CHARACTER(4), INTENT(OUT), DIMENSION(Mxwdm) :: Lwdid
   CHARACTER(64), INTENT(OUT), DIMENSION(Mxwdm) :: Lwdnam
   CHARACTER(8), INTENT(INOUT) :: Ccal
   INTEGER, DIMENSION(10, Mxsite) :: Dsn
   REAL, INTENT(OUT), DIMENSION(Mxsite) :: Tcnv
   REAL, INTENT(INOUT), DIMENSION(33 * Mxsite) :: Rhsdt1
   INTEGER, INTENT(INOUT) :: Nanal
   INTEGER, INTENT(OUT), DIMENSION(Mxline) :: Adsn
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: act, csl, cun, curani, curdat, curmap, dtran, dtts, dttu, found, i, i0, i1, i8, id, &
         & intact, ipos, isite, j, mapbrd, mapdev, mapwin, nanim, ndates, nline, nmaps, nseg, &
         & nwin, olen, pltwin, sbcolr, sfcolr, sym, tu, ubcolr, ufcolr
   CHARACTER(20) :: aname
   INTEGER, DIMENSION(MXSEG) :: atmaj, atmin, clr1, clr2, clr3, idsn
   INTEGER, DIMENSION(2) :: backcl, sedate, ssdate
   REAL, DIMENSION(MXMAP) :: basex, basey, lgsize, mpnmsz
   CHARACTER(1), SAVE :: blnk
   CHARACTER(8) :: cdsid, con, loc, sen, tmpsit
   CHARACTER(8), DIMENSION(MXMAP) :: cmsid
   REAL :: convrt, lsize, msize
   CHARACTER(1), DIMENSION(4), SAVE :: csite
   INTEGER, DIMENSION(6) :: edate, sdate
   CHARACTER(64), DIMENSION(MXMAP) :: lbasnm
   INTEGER, DIMENSION(MXMAP) :: legcol, legflg, mpnmcl, mpnmfg
   INTEGER, EXTERNAL :: lenstr
   REAL, DIMENSION(2, MXMAP) :: r2lat, r2lng
   REAL, DIMENSION(MXSEG) :: rmax, rmin, wid1, wid2, wid3
   REAL, DIMENSION(4, MXWIN) :: windim
   INTEGER, DIMENSION(MXWIN) :: wipeit, wtype
   EXTERNAL carvar, chrchr, cladd, clinit, clput, clputg, dtadd, dtinit, dtput, iniseg, intchr, &
         & mapini, modani, putwin, stcura, stnani, zipc, zipi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Get the state of the expert system for a basin from a file.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     EMFG   - english/metric flag
   !     IFL    - basin description file unit number
   !     RETCOD - return code
   !     MXSEN  - Maximum number of scenarios
   !     MXLINE - maximum lines on plot
   !     MXCAL  - maximum number of calibrations
   !     MXSITE - maximum number of sites
   !     MXCOV  - Maximum coverages on map
   !     MXSTRM - maximum number of storms
   !     MXWDM  - maximum number of wdm files
   !     ARHLOG - type of axis - 1- arith, 2-log
   !     MAPCOV - color for each map coverage
   !     PLCLR  - line colors for each line
   !     PLNTYP - line types for each line
   !     PPATRN - fill pattern for plots
   !     PSYMBL - symbol type for each line
   !     TCNV   - conversion factors for each site
   !     RLAT   - latitude limits for map
   !     RLNG   - longitude limits for map
   !     UCIPTH - path to uci files
   !     NANAL  - number of selected data sets
   !     ADSN   - array of selected dats sets
   !     RHSDT1 - array of current output stats for each site
   !     IVAR   - two variables for double sensitivity analysis
   !     RPARM1 - array of parameters for double sensitivity analysis
   !     RPARM2 - array of parameters for double sensitivity analysis
   !     RDERR  - array of error terms for double sensitivity analysis
   !     VARCNT - count of each variable in double sensitivity analysis
   !     UNCALD - uncalculated double sensitivity analysis flag
   !     RCHNGE - array of changes for sensitivity analysis
   !     RERROR - error terms from sensitivity analysis
   !     IPCTFG - flags indicating absolute or percent sens anal changes
   !     ISUBJC - array of subjectives
   !     RERTRM - array of real current error terms
   !     NSTATS - number of sets of stats calculated
   !     STAT1  - array of stats calculated per site and calibration run
   !     SITENM - array of site names for each sets of stats
   !     CALINM - array of calibration names for each set of stats
   !     BAREA  - array of basin areas for each site
   !     DSN    - array of data set numbers for each site
   !     NSITE  - number of sites for this basin
   !     CURSIT - current site number
   !     DATCNT - count of storm dates
   !     NWDM   - number of wdm files
   !     DCNVFG - data conversion flag
   !     STSTRM - storm start dates
   !     ENSTRM - storm end dates
   !     STATDN - array of flags indicating if stats calc for each site
   !     SITNAM - array of site names
   !     PLTPRE - plot file name prefix
   !     LWDID  - array of wdm ids
   !     LWDNAM - array of wdm file names
   !     CCAL   - name of current calibration

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA csite/"S", "i", "t", "e"/
   DATA blnk/" "/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i8 = 8

   !     read expert system file
   !     number of wdm files
   READ(Ifl, 99004, ERR=100) Nwdm
   DO i = 1, Nwdm
      !       read wdm id and file name
      READ(Ifl, 99009, ERR=100) Lwdid(i), Lwdnam(i)
      99009 FORMAT(a4, 1X, a64)
   END DO
   READ(Ifl, 99023, ERR=100) Ucipth
   99023 FORMAT(a64)

   !     plot file name prefix
   READ(Ifl, 99005, ERR=100) Pltpre, Nsite, Cursit, Rlat, Rlng
   99005 FORMAT(a8, 2I5, 4F8.1)
   !       number of sites not on exs file, set to 1
   IF (Nsite == 0) Nsite = 1
   !       current site not on exs file, set to 1
   IF (Cursit == 0) Cursit = 1

   DO i = 1, Mxsite
      !       initialize data sets and site names to blank
      j = 20
      CALL zipc(j, blnk, Sitnam(1, i))
      j = 10
      CALL zipi(j, i0, Dsn(1, i))
   END DO

   DO i = 1, Nsite
      !       read statistics calculated flag and site name for each site
      READ(Ifl, 99008, ERR=100) Statdn(i), (Sitnam(j, i), j = 1, 20)
      99008 FORMAT(41X, i2, 2X, 20A1)
   END DO

   DO i = 1, Mxsite
      !       fill in all site names left blank
      j = 20
      IF (lenstr(j, Sitnam(1, i)) == 0) THEN
         !         no site name in exs file, put in dummy
         j = 4
         CALL chrchr(j, csite, Sitnam(1, i))
         !         put order number in site name
         j = 2
         CALL intchr(i, j, i1, olen, Sitnam(6, i))
      END IF
   END DO
   !     number of storms, data convert flag
   READ(Ifl, 99004, ERR=100) Datcnt, Dcnvfg
   !     storm end/start dates
   DO i = 1, Datcnt
      READ(Ifl, 99006, ERR=100)(Ststrm(j, i), j = 1, 6), (Enstrm(j, i), j = 1, 6)
      99006 FORMAT(2(i5, 5I3))
   END DO
   IF (Nsite <= 10) THEN
      !       basin area
      READ(Ifl, 99007, ERR=100)(Barea(j), j = 1, Nsite)
   ELSE
      !       basin area
      READ(Ifl, 99007, ERR=100)(Barea(j), j = 1, 10)
      READ(Ifl, 99007, ERR=100)(Barea(j), j = 11, Mxsite)
   END IF
   !     calc conversion factors for sim data in cfs or inches
   IF (Dcnvfg == 1) THEN
      !       in cfs or m3/s
      IF (Emfg == 1) THEN
         !         conversion cfsd to acre-inches
         convrt = 24.0 * 3600.0 * 12.0 / 43560.0
      ELSE IF (Emfg == 2) THEN
         !         conversion m3/s-d to hectare-mm
         convrt = 24.0 * 3600.0 * 1000.0 / 10000.0
      END IF
      DO j = 1, Nsite
         Tcnv(j) = convrt / Barea(j)
      END DO
   ELSE
      !       in inches or mm
      DO j = 1, Nsite
         Tcnv(j) = 1.0
      END DO
   END IF
   !     error terms
   READ(Ifl, 99001, ERR=100) Rertrm

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(10F8.2)
   !       percent of time in baseflow read in as zero, change to 30
   IF (Rertrm(10) < 1.0E-6 .AND. Rertrm(10) > -1.0E-6) Rertrm(10) = 30.0
   !     name of current calibration, if any
   READ(Ifl, 99010, ERR=200) Ccal

   !     statistical data for history option
   READ(Ifl, 99004, ERR=100) Nstats
   IF (Nstats > 0) THEN
      DO i = 1, Nstats
         !         read calibration name and site name
         READ(Ifl, 99010, ERR=100) Calinm(i), Sitenm(i)
         READ(Ifl, 99002, ERR=100)(Stat1(i, j), j = 1, 8)
         READ(Ifl, 99002, ERR=100)(Stat1(i, j), j = 9, 16)
         READ(Ifl, 99002, ERR=100)(Stat1(i, j), j = 17, 22)
         READ(Ifl, 99002, ERR=100)(Stat1(i, j), j = 23, 27)
         READ(Ifl, 99002, ERR=100)(Stat1(i, j), j = 28, 33)
         IF (Calinm(i) == Ccal) THEN
            !           will want to store this with current stat values
            found = 0
            isite = 1
            Loop_2_1: DO
               CALL carvar(i8, Sitnam(1, isite), i8, tmpsit)
               IF (tmpsit == Sitenm(i)) found = isite
               isite = isite + 1
               IF (isite > Nsite .OR. found/=0) THEN
                  IF (found > 0) THEN
                     !             found where it belongs, put values in
                     DO j = 1, 33
                        ipos = ((j - 1) * Mxsite) + found
                        Rhsdt1(ipos) = Stat1(i, j)
                     END DO
                  END IF
                  EXIT Loop_2_1
               END IF
            END DO Loop_2_1
         END IF
      END DO
   END IF
   !     sensitivity analysis data
   DO i = 1, 12
      READ(Ifl, 99003, ERR=100) Rchnge(i), Ipctfg(i)
      99003 FORMAT(1F10.3, i5)
      READ(Ifl, 99002, ERR=100)(Rerror(i, j), j = 1, 7)
      READ(Ifl, 99002, ERR=100)(Rerror(i, j), j = 8, 13)
      READ(Ifl, 99002, ERR=100)(Rerror(i, j), j = 14, 19)
   END DO
   !     two-variable sensitivity data
   READ(Ifl, 99004, ERR=100) Ivar(1), Ivar(2), Varcnt(1), Varcnt(2)
   IF (Ivar(1) > 0 .AND. Ivar(2) > 0) THEN
      DO i = 1, Varcnt(1) * Varcnt(2)
         READ(Ifl, 99002, ERR=100) Rparm1(i), Rparm2(i), (Rderr(i, j), j = 1, 5)
         READ(Ifl, 99002, ERR=100)(Rderr(i, j), j = 6, 12)
         READ(Ifl, 99002, ERR=100)(Rderr(i, j), j = 13, 19)
      END DO
      Uncald = 0
   END IF

   !     subjective data
   READ(Ifl, 99004, ERR=100) Isubjc
   !     change subjective data based on other data
   IF (Rhsdt1(((Cursit - 1) * 33) + 9) > Rhsdt1(((Cursit - 1) * 33) + 10)) THEN
      !       simulated storm runoff volumes higher than obs
      Isubjc(5) = 1
   ELSE IF (Rhsdt1(((Cursit - 1) * 33) + 9) < Rhsdt1(((Cursit - 1) * 33) + 10)) THEN
      !       simulated storm runoff volumes lower than obs
      Isubjc(5) = 0
   END IF

   !     read the rest like genscn .sta file
   !     line defaults
   READ(Ifl, 99012, ERR=100) nline
   DO i = 1, nline
      READ(Ifl, 99012, ERR=100) Plclr(i), Plntyp(i), Psymbl(i), Ppatrn(i)
   END DO
   DO i = nline + 1, Mxline
      Plclr(i) = i
      Plntyp(i) = 1
      Psymbl(i) = 0
      Ppatrn(i) = 0
   END DO
   !     map device, border, map interation default
   READ(Ifl, 99012, ERR=100) mapdev, mapbrd, intact
   !     number of windows, current map window, current plot window
   READ(Ifl, 99012, ERR=100) nwin, mapwin, pltwin
   !     number of classes
   READ(Ifl, 99012, ERR=100) i
   CALL clinit
   !     class details
   DO j = 1, i
      !       sen, loc, const, activefg, symbol, unsel color, sel color
      READ(Ifl, 99014, ERR=100) sen, loc, con, act, sym, cun, csl, msize
      99014 FORMAT(3(2X, a8), 4I5, 1F10.3)
      CALL cladd(i0, id)
      CALL clput(id, sen, loc, con, act)
      CALL clputg(id, sym, cun, csl, msize)
   END DO
   !     timeseries data
   READ(Ifl, 99013, ERR=100) tu, Arhlog(1), Arhlog(2)
   99013 FORMAT(5X, i5, 10X, 1I5, 5X, 1I5)
   !     read number of dates
   READ(Ifl, 99012, ERR=100) ndates, curdat
   CALL dtinit
   DO j = 1, ndates
      !       read each set of starting and ending dates
      READ(Ifl, 99020, ERR=100) cdsid, sdate, edate, ssdate, sedate, dttu, dtts, dtran
      99020 FORMAT(a8, 2X, 2(i5, 5I3), 2(2X, 2I3), 2X, i2, i4, i2)
      IF (curdat == j) THEN
         !         this date set is active
         act = 1
      ELSE
         act = 0
      END IF
      CALL dtadd(i0, id)
      !       put specs for each date set into common
      CALL dtput(id, act, cdsid, sdate, edate, ssdate, sedate, dttu, dtts, dtran)
   END DO
   DO j = 1, nwin
      !       read window dimensions, type
      READ(Ifl, 99016, ERR=100)(windim(i, j), i = 1, 4), wtype(j)
      99016 FORMAT(4F10.3, i10)
      wipeit(j) = 0
   END DO
   !     put window info to common
   CALL putwin(MXWIN, wipeit, mapwin, pltwin, wtype, nwin, windim)
   !     read size of lettering for map options
   READ(Ifl, 99018, ERR=100) lsize, sfcolr, ufcolr, sbcolr, ubcolr
   99018 FORMAT(f10.3, 4I5)
   !     read background to fill in and colors for each coverage
   !     1-states,2-counties,3-regions,4-accunits,5-allhyd,6-majhyd
   READ(Ifl, 99012, ERR=100) backcl, Mapcov
   !     read number of maps
   READ(Ifl, 99012, ERR=100) nmaps, curmap
   DO i = 1, nmaps
      !       read map details
      READ(Ifl, 99017, ERR=100) mpnmfg(i), mpnmcl(i), mpnmsz(i)
      99017 FORMAT(2I5, f10.3)
      READ(Ifl, 99011, ERR=100) legflg(i), lbasnm(i)
      99011 FORMAT(i5, 10X, a64)
      READ(Ifl, 99015, ERR=100) r2lat(1, i), r2lat(2, i), r2lng(1, i), r2lng(2, i)
      READ(Ifl, 99015, ERR=100) basey(i), basex(i)
      READ(Ifl, 99019, ERR=100) legcol(i), lgsize(i), cmsid(i)
      99019 FORMAT(5X, i5, 1F10.3, a8)
   END DO
   !     read animation specifications
   !     read number of animations, current active animation
   READ(Ifl, 99012, ERR=100) nanim, curani
   CALL stnani(nanim)
   CALL stcura(curani)
   DO j = 1, nanim
      !       read number of map segment specs, name of this animation
      READ(Ifl, 99022, ERR=100) nseg, aname
      99022 FORMAT(i5, 5X, a20)
      DO i = 1, nseg
         !         read map segment details
         READ(Ifl, 99021, ERR=100) atmaj(i), atmin(i), clr1(i), clr2(i), clr3(i), idsn(i), &
               & rmin(i), rmax(i), wid1(i), wid2(i), wid3(i)
         99021 FORMAT(6I5, 5F10.3)
      END DO
      CALL iniseg(j, nseg, atmaj, atmin, clr1, clr2, clr3, idsn, rmin, rmax, wid1, wid2, wid3)
      CALL modani(j, aname)
   END DO
   !     put map info into common
   CALL mapini(nmaps, mapdev, mapbrd, intact, mpnmfg, mpnmcl, sfcolr, ufcolr, sbcolr, ubcolr, &
         & backcl, mpnmsz, r2lat, r2lng, lsize, curmap, lbasnm, legflg, basey, basex, lgsize, &
         & legcol, cmsid)
   !     read number of selected data sets
   READ(Ifl, 99012, ERR=100, END=100) Nanal
   !       too many selected, can only have mxline selected data sets
   IF (Nanal > Mxline) Nanal = Mxline
   !       some data sets selected, read selected data set numbers
   IF (Nanal > 0) READ(Ifl, 99012, ERR=100, END=100)(Adsn(i), i = 1, Nanal)

   Retcod = 0
   GOTO 300

   !       basin file read error
   100 Retcod = -2
   GOTO 300
   !       no current calibration name given
   200 Ccal = "        "
   Retcod = 0

   300 IF ((Rlat(1) < 0.01) .AND. (Rlat(1) > -0.01)) THEN
      !       default lat long values to whole united states
      WRITE(99, *) "rlat,rlng", Rlat, Rlng
      Rlat(1) = 24
   END IF
   IF ((Rlat(2) < 0.01) .AND. (Rlat(2) > -0.01)) Rlat(2) = 50
   IF ((Rlng(1) < 0.01) .AND. (Rlng(1) > -0.01)) Rlng(1) = 66
   IF ((Rlng(2) < 0.01) .AND. (Rlng(2) > -0.01)) Rlng(2) = 125
   99002 FORMAT(10F10.3)
   99004 FORMAT(20I4)
   99007 FORMAT(10F8.0)
   99010 FORMAT(a8, 2X, a8)
   99012 FORMAT(16I5)
   99015 FORMAT(4F10.3)

END SUBROUTINE hsxget


SUBROUTINE hsxput(Ifl, Mxsen, Mxcov, Mxline, Mxcal, Mxsite, Mxstrm, Mxwdm, Plclr, Plntyp, Psymbl, &
      & Ppatrn, Arhlog, Mapcov, Rlat, Rlng, Ucipth, Ivar, Rparm1, Rparm2, Rderr, Varcnt, &
      & Uncald, Rchnge, Rerror, Ipctfg, Isubjc, Rertrm, Nstats, Stat1, Sitenm, Calinm, &
      & Barea, Nsite, Cursit, Datcnt, Nwdm, Dcnvfg, Ststrm, Enstrm, Statdn, Sitnam, &
      & Pltpre, Lwdid, Lwdnam, Ccal, Nanal, Adsn, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXMAP.INC'
   INCLUDE 'PMXWIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxsen
   INTEGER, INTENT(IN) :: Mxcov
   INTEGER, INTENT(IN) :: Mxline
   INTEGER, INTENT(IN) :: Mxcal
   INTEGER, INTENT(IN) :: Mxsite
   INTEGER, INTENT(IN) :: Mxstrm
   INTEGER, INTENT(IN) :: Mxwdm
   INTEGER, INTENT(IN) :: Ifl
   INTEGER, INTENT(IN), DIMENSION(Mxsen) :: Plclr
   INTEGER, INTENT(IN), DIMENSION(Mxsen) :: Plntyp
   INTEGER, INTENT(IN), DIMENSION(Mxsen) :: Psymbl
   INTEGER, INTENT(IN), DIMENSION(Mxsen) :: Ppatrn
   INTEGER, INTENT(IN), DIMENSION(2) :: Arhlog
   INTEGER, INTENT(IN), DIMENSION(Mxcov) :: Mapcov
   REAL, INTENT(IN), DIMENSION(2) :: Rlat
   REAL, INTENT(IN), DIMENSION(2) :: Rlng
   CHARACTER(64), INTENT(IN) :: Ucipth
   INTEGER, INTENT(INOUT), DIMENSION(2) :: Ivar
   REAL, INTENT(IN), DIMENSION(100) :: Rparm1
   REAL, INTENT(IN), DIMENSION(100) :: Rparm2
   REAL, INTENT(IN), DIMENSION(100, 19) :: Rderr
   INTEGER, INTENT(INOUT), DIMENSION(2) :: Varcnt
   INTEGER, INTENT(IN) :: Uncald
   REAL, INTENT(IN), DIMENSION(12) :: Rchnge
   REAL, INTENT(IN), DIMENSION(12, 19) :: Rerror
   INTEGER, INTENT(IN), DIMENSION(12) :: Ipctfg
   INTEGER, INTENT(IN), DIMENSION(23) :: Isubjc
   REAL, INTENT(IN), DIMENSION(10) :: Rertrm
   INTEGER, INTENT(IN) :: Nstats
   REAL, INTENT(IN), DIMENSION(Mxcal * Mxsite, 33) :: Stat1
   CHARACTER(8), INTENT(IN), DIMENSION(Mxcal * Mxsite) :: Sitenm
   CHARACTER(8), INTENT(IN), DIMENSION(Mxcal * Mxsite) :: Calinm
   REAL, INTENT(IN), DIMENSION(Mxsite) :: Barea
   INTEGER, INTENT(IN) :: Nsite
   INTEGER, INTENT(IN) :: Cursit
   INTEGER, INTENT(IN) :: Datcnt
   INTEGER, INTENT(IN) :: Nwdm
   INTEGER, INTENT(IN) :: Dcnvfg
   INTEGER, INTENT(IN), DIMENSION(6, Mxstrm) :: Ststrm
   INTEGER, INTENT(IN), DIMENSION(6, Mxstrm) :: Enstrm
   INTEGER, INTENT(IN), DIMENSION(Mxsite) :: Statdn
   CHARACTER(1), INTENT(IN), DIMENSION(20, Mxsite) :: Sitnam
   CHARACTER(8), INTENT(IN) :: Pltpre
   CHARACTER(4), INTENT(IN), DIMENSION(Mxwdm) :: Lwdid
   CHARACTER(64), INTENT(IN), DIMENSION(Mxwdm) :: Lwdnam
   CHARACTER(8), INTENT(IN) :: Ccal
   INTEGER, INTENT(INOUT) :: Nanal
   INTEGER, INTENT(IN), DIMENSION(Mxline) :: Adsn
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: act, atmaj, atmin, clr1, clr2, clr3, csl, cun, curani, curdat, curmap, dtran, dtts, &
         & dttu, i, idsn, intact, j, mapbrd, mapdev, mapwin, nanim, ndates, nmaps, nseg, nwin, &
         & pltwin, sbcolr, sfcolr, sym, tu, ubcolr, ufcolr
   CHARACTER(20) :: aname
   INTEGER, DIMENSION(2) :: backcl, sedate, ssdate
   REAL, DIMENSION(MXMAP) :: basex, basey, lgsize, mpnmsz
   CHARACTER(8) :: cdsid, con, loc, sen
   CHARACTER(8), DIMENSION(MXMAP) :: cmsid
   INTEGER, DIMENSION(6) :: edate, sdate
   CHARACTER(64), DIMENSION(MXMAP) :: lbasnm
   INTEGER, DIMENSION(MXMAP) :: legcol, legflg, mpnmcl, mpnmfg
   REAL :: lsize, msize, rmax, rmin, wid1, wid2, wid3
   REAL, DIMENSION(2, MXMAP) :: r2lat, r2lng
   REAL, DIMENSION(4, MXWIN) :: windim
   INTEGER, DIMENSION(MXWIN) :: wipeit, wtype
   EXTERNAL clcnt, clget, clgetg, dtcnt, dtget, getan1, getseg, getwin, gtcura, gtnani, gtnseg, &
         & mapget
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Write the state of the expert system for a basin to a file.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     IFL    - basin description file unit number
   !     RETCOD - return code
   !     MXSEN  - Maximum number of scenarios
   !     MXLINE - maximum lines on plot
   !     MXCAL  - maximum number of calibrations
   !     MXSITE - maximum number of sites
   !     MXCOV  - Maximum coverages on map
   !     MXSTRM - maximum number of storms
   !     MXWDM  - maximum number of wdm files
   !     ARHLOG - type of axis - 1- arith, 2-log
   !     MAPCOV - color for each map coverage
   !     PLCLR  - line colors for each line
   !     PLNTYP - line types for each line
   !     PPATRN - fill pattern for plots
   !     PSYMBL - symbol type for each line
   !     RLAT   - latitude limits for map
   !     RLNG   - longitude limits for map
   !     UCIPTH - path to uci files
   !     IVAR   - two variables for double sensitivity analysis
   !     RPARM1 - array of parameters for double sensitivity analysis
   !     RPARM2 - array of parameters for double sensitivity analysis
   !     RDERR  - array of error terms for double sensitivity analysis
   !     VARCNT - count of each variable in double sensitivity analysis
   !     UNCALD - uncalculated double sensitivity analysis flag
   !     RCHNGE - array of changes for sensitivity analysis
   !     RERROR - error terms from sensitivity analysis
   !     IPCTFG - flags indicating absolute or percent sens anal changes
   !     ISUBJC - array of subjectives
   !     RERTRM - array of real current error terms
   !     NSTATS - number of sets of stats calculated
   !     STAT1  - array of stats calculated per site and calibration run
   !     SITENM - array of site names for each sets of stats
   !     CALINM - array of calibration names for each set of stats
   !     BAREA  - array of basin areas for each site
   !     NSITE  - number of sites for this basin
   !     CURSIT - current site number
   !     DATCNT - count of storm dates
   !     NWDM   - number of wdm files
   !     DCNVFG - data conversion flag
   !     STSTRM - storm start dates
   !     ENSTRM - storm end dates
   !     STATDN - array of flags indicating if stats calc for each site
   !     SITNAM - array of site names
   !     PLTPRE - plot file name prefix
   !     LWDID  - array of wdm ids
   !     LWDNAM - array of wdm file names
   !     NANAL  - number of selected data sets
   !     ADSN   - array of selected dats sets
   !     CCAL   - name of current calibration

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     write expert system file
   !     number of wdm files
   WRITE(Ifl, 99002, ERR=100) Nwdm
   DO i = 1, Nwdm
      !       read wdm id and file name
      WRITE(Ifl, 99007, ERR=100) Lwdid(i), Lwdnam(i)
      99007 FORMAT(a4, 1X, a64)
   END DO
   WRITE(Ifl, 99023, ERR=100) Ucipth
   99023 FORMAT(a64)

   !     plot file name prefix
   WRITE(Ifl, 99003, ERR=100) Pltpre, Nsite, Cursit, Rlat, Rlng
   99003 FORMAT(a8, 2I5, 4F8.1)
   DO i = 1, Nsite
      !       write stats calculated flag and site name for each site
      WRITE(Ifl, 99006, ERR=100) Statdn(i), (Sitnam(j, i), j = 1, 20)
      99006 FORMAT(41X, i2, 2X, 20A1)
   END DO
   !     number of storms, data convert flag
   WRITE(Ifl, 99002, ERR=100) Datcnt, Dcnvfg
   !     storm end/start dates
   DO i = 1, Datcnt
      WRITE(Ifl, 99004, ERR=100)(Ststrm(j, i), j = 1, 6), (Enstrm(j, i), j = 1, 6)
      99004 FORMAT(2(i5, 5I3))
   END DO
   IF (Nsite <= 10) THEN
      !       basin area
      WRITE(Ifl, 99005, ERR=100)(Barea(j), j = 1, Nsite)
   ELSE
      !       basin area
      WRITE(Ifl, 99005, ERR=100)(Barea(j), j = 1, 10)
      WRITE(Ifl, 99005, ERR=100)(Barea(j), j = 11, Nsite)
   END IF
   !     error terms
   WRITE(Ifl, 99001, ERR=100) Rertrm

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(10F8.2)

   !     name of current calibration, if any
   WRITE(Ifl, 99008, ERR=100) Ccal

   !     statistical data for history option
   WRITE(Ifl, 99002, ERR=100) Nstats
   IF (Nstats > 0) THEN
      DO i = 1, Nstats
         !         write calibration name and site name
         WRITE(Ifl, 99008, ERR=100) Calinm(i), Sitenm(i)
         WRITE(Ifl, 99009, ERR=100)(Stat1(i, j), j = 1, 8)
         WRITE(Ifl, 99009, ERR=100)(Stat1(i, j), j = 9, 16)
         WRITE(Ifl, 99009, ERR=100)(Stat1(i, j), j = 17, 22)
         WRITE(Ifl, 99009, ERR=100)(Stat1(i, j), j = 23, 27)
         WRITE(Ifl, 99009, ERR=100)(Stat1(i, j), j = 28, 33)
      END DO
   END IF
   !     sensitivity analysis data
   DO i = 1, 12
      WRITE(Ifl, 99010, ERR=100) Rchnge(i), Ipctfg(i)
      99010 FORMAT(1F10.3, i5)
      WRITE(Ifl, 99009, ERR=100)(Rerror(i, j), j = 1, 7)
      WRITE(Ifl, 99009, ERR=100)(Rerror(i, j), j = 8, 13)
      WRITE(Ifl, 99009, ERR=100)(Rerror(i, j), j = 14, 19)
   END DO
   !     two-variable sensitivity data
   IF (Uncald == 1) THEN
      !       dont write since calculations have not been performed
      Ivar(1) = 0
      Ivar(2) = 0
      Varcnt(1) = 0
      Varcnt(2) = 0
   END IF
   WRITE(Ifl, 99002, ERR=100) Ivar(1), Ivar(2), Varcnt(1), Varcnt(2)
   IF (Ivar(1) > 0 .AND. Ivar(2) > 0) THEN
      DO i = 1, Varcnt(1) * Varcnt(2)
         WRITE(Ifl, 99009, ERR=100) Rparm1(i), Rparm2(i), (Rderr(i, j), j = 1, 5)
         WRITE(Ifl, 99009, ERR=100)(Rderr(i, j), j = 6, 12)
         WRITE(Ifl, 99009, ERR=100)(Rderr(i, j), j = 13, 19)
      END DO
   END IF

   !     subjective data
   WRITE(Ifl, 99002, ERR=100) Isubjc

   !     write rest like genscn .sta file
   !     get map info from common
   CALL mapget(MXMAP, nmaps, mapdev, mapbrd, intact, mpnmfg, mpnmcl, sfcolr, ufcolr, sbcolr, &
         & ubcolr, backcl, mpnmsz, r2lat, r2lng, lsize, curmap, lbasnm, legflg, basey, basex, &
         & lgsize, legcol, cmsid)
   WRITE(Ifl, 99012, ERR=100) Mxline
   DO i = 1, Mxline
      WRITE(Ifl, 99012, ERR=100) Plclr(i), Plntyp(i), Psymbl(i), Ppatrn(i)
   END DO
   !     map device, border, map interation default
   WRITE(Ifl, 99012, ERR=100) mapdev, mapbrd, intact
   !     get window specs from common
   CALL getwin(MXWIN, wipeit, mapwin, pltwin, wtype, nwin, windim)
   !     number of windows, current map window, current plot window
   WRITE(Ifl, 99012, ERR=100) nwin, mapwin, pltwin
   !     number of classes
   CALL clcnt(i)
   WRITE(Ifl, 99012, ERR=100) i
   !     class details
   DO j = 1, i
      CALL clget(j, sen, loc, con, act)
      CALL clgetg(j, sym, cun, csl, msize)
      WRITE(Ifl, 99014, ERR=100) sen, loc, con, act, sym, cun, csl, msize
      99014 FORMAT(3(2X, a8), 4I5, 1F10.3)
   END DO
   !     timeseries data
   tu = 1
   WRITE(Ifl, 99013, ERR=100) tu, Arhlog(1), Arhlog(2)
   99013 FORMAT(5X, i5, 10X, 1I5, 5X, 1I5)
   !     number of dates and current date set
   !     number of classes
   CALL dtcnt(ndates)
   curdat = 0
   DO j = 1, ndates
      !       check for current date set
      CALL dtget(j, act, cdsid, sdate, edate, ssdate, sedate, dttu, dtts, dtran)
      IF (act == 1) curdat = j
   END DO
   WRITE(Ifl, 99012, ERR=100) ndates, curdat
   DO j = 1, ndates
      !       write each set of starting and ending dates
      CALL dtget(j, act, cdsid, sdate, edate, ssdate, sedate, dttu, dtts, dtran)
      WRITE(Ifl, 99020, ERR=100) cdsid, sdate, edate, ssdate, sedate, dttu, dtts, dtran
      99020 FORMAT(a8, 2X, 2(i5, 5I3), 2(2X, 2I3), 2X, i2, i4, i2)
   END DO
   DO j = 1, nwin
      WRITE(Ifl, 99016, ERR=100)(windim(i, j), i = 1, 4), wtype(j)
      99016 FORMAT(4F10.3, i10)
   END DO
   !     write size of lettering for map options
   WRITE(Ifl, 99018, ERR=100) lsize, sfcolr, ufcolr, sbcolr, ubcolr
   99018 FORMAT(f10.3, 4I5)
   !     write background to fill in and color
   WRITE(Ifl, 99012, ERR=100) backcl, Mapcov
   !     write number of maps
   WRITE(Ifl, 99012, ERR=100) nmaps, curmap
   DO i = 1, nmaps
      !       write map details
      WRITE(Ifl, 99017, ERR=100) mpnmfg(i), mpnmcl(i), mpnmsz(i)
      99017 FORMAT(2I5, f10.3)
      WRITE(Ifl, 99011, ERR=100) legflg(i), lbasnm(i)
      99011 FORMAT(i5, 10X, a64)
      WRITE(Ifl, 99015, ERR=100) r2lat(1, i), r2lat(2, i), r2lng(1, i), r2lng(2, i)
      !       write legend location for this map
      WRITE(Ifl, 99015, ERR=100) basey(i), basex(i)
      WRITE(Ifl, 99019, ERR=100) legcol(i), lgsize(i), cmsid(i)
      99019 FORMAT(5X, i5, 1F10.3, a8)
   END DO
   !     write animation specifications
   !     write number of animations, current active animation
   CALL gtnani(nanim)
   CALL gtcura(curani)
   WRITE(Ifl, 99012, ERR=100) nanim, curani
   DO j = 1, nanim
      !       write number of map segment specs, name of this animation
      CALL gtnseg(j, nseg)
      CALL getan1(j, aname)
      WRITE(Ifl, 99022, ERR=100) nseg, aname
      99022 FORMAT(i5, 5X, a20)
      DO i = 1, nseg
         !         write map segment details
         CALL getseg(j, i, atmaj, atmin, clr1, clr2, clr3, rmin, rmax, idsn, wid1, wid2, wid3)
         WRITE(Ifl, 99021, ERR=100) atmaj, atmin, clr1, clr2, clr3, idsn, rmin, rmax, wid1, wid2, &
               & wid3
         99021 FORMAT(6I5, 5F10.3)
      END DO
   END DO
   !       too many data sets selected
   IF (Nanal > Mxline) Nanal = Mxline
   !     write number of selected data sets
   WRITE(Ifl, 99012, ERR=100) Nanal
   !       some data sets selected, write selected data set numbers
   IF (Nanal > 0) WRITE(Ifl, 99012, ERR=100)(Adsn(i), i = 1, Nanal)

   Retcod = 0
   RETURN
   !       basin file write error
   100 Retcod = -2
   99002 FORMAT(20I4)
   99005 FORMAT(10F8.0)
   99008 FORMAT(a8, 2X, a8)
   99009 FORMAT(10F10.3)
   99012 FORMAT(16I5)
   99015 FORMAT(4F10.3)

END SUBROUTINE hsxput


SUBROUTINE exsnew(Nstats, Rchnge, Rerror, Ivar, Dcnvfg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Nstats
   REAL, INTENT(OUT), DIMENSION(12) :: Rchnge
   REAL, INTENT(OUT), DIMENSION(12, 19) :: Rerror
   INTEGER, INTENT(OUT), DIMENSION(2) :: Ivar
   INTEGER, INTENT(OUT) :: Dcnvfg
   !
   ! Local variable declarations
   !
   INTEGER :: i, j
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Initialize the exs parameters for history and sensitivity.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NSTATS - number of sets of stats calculated for history option
   !     RCHNGE - array of changes for single sens. anal.
   !     RERROR - array of error terms for single sens. anal.
   !     IVAR   - variables for two variable sens. anal.
   !     DCNVFG - data conversion flag

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   Nstats = 0
   !     initialize sensitivity analysis data
   DO i = 1, 12
      Rchnge(i) = 0.0
      DO j = 1, 19
         Rerror(i, j) = 0.0
      END DO
   END DO
   !     initialize two-variable sensitivity analysis data
   Ivar(1) = 0
   Ivar(2) = 0
   Dcnvfg = 0

END SUBROUTINE exsnew


SUBROUTINE cmstrm(Start, Enddt, Nstrm, Lstrm, Fstrm, Bufmax, Yx, Ts, Tu, Nvals, Indx, Cstrm, &
      & Ststrm, Enstrm, Trstrm, Strmpk, Avstvl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nstrm
   INTEGER, INTENT(IN) :: Bufmax
   INTEGER, DIMENSION(6) :: Start
   INTEGER, DIMENSION(6) :: Enddt
   INTEGER, INTENT(IN) :: Lstrm
   REAL, INTENT(IN) :: Fstrm
   REAL, DIMENSION(Bufmax) :: Yx
   INTEGER :: Ts
   INTEGER :: Tu
   INTEGER :: Nvals
   INTEGER, DIMENSION(Bufmax) :: Indx
   INTEGER, INTENT(INOUT) :: Cstrm
   INTEGER, INTENT(INOUT), DIMENSION(6, Nstrm) :: Ststrm
   INTEGER, INTENT(INOUT), DIMENSION(6, Nstrm) :: Enstrm
   REAL, INTENT(INOUT), DIMENSION(Nstrm) :: Trstrm
   REAL, INTENT(INOUT), DIMENSION(Nstrm) :: Strmpk
   REAL, INTENT(OUT), DIMENSION(Nstrm) :: Avstvl
   !
   ! Local variable declarations
   !
   INTEGER :: cntdys, enstrj, i, j, k, newflg, npos, opt, stpos, ststrj, totdys
   REAL :: rcnt, rtmp, xstrm
   EXTERNAL asrtr, timadd
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     computes storm dates

   !     + + + DUMMY ARGUENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     START  - Starting date array
   !     ENDDT  - Ending date array
   !     NSTRM  - Max number of storms to find
   !     LSTRM  - Number of storms to find
   !     CSTRM  - Number of storms found
   !     FSTRM  - If < 0 percent of peak which defines storm
   !              If > 0 flow duration percent which defines storm
   !     STSTRM - Start date of storms
   !     ENSTRM - End date of storms
   !     TRSTRM - Total runoff for each storm (total storm volume)
   !     STRMPK - storm peak volume
   !     AVSTVL - average storm volume
   !     BUFMAX - maximum number of values to search
   !     YX     - array of values to search
   !     INDX   - array of order numbers for values to search
   !     TS     -
   !     TU     -
   !     NVALS  -

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + INTRINSICS + + +

   !     + + + END SPECIFICATIONS + + +

   !     sort values in place
   opt = 0
   CALL asrtr(opt, Nvals, Yx, Indx)
   WRITE(99, *) "just sorted data", Nvals
   !     look for storms
   WRITE(99, *) "looking for ", Lstrm, " storms, tolr:", Fstrm
   IF (Fstrm > 0.0) THEN
      stpos = Nvals * (Fstrm / 100.0)
      IF (stpos > Bufmax) stpos = Bufmax
      xstrm = Yx(Indx(stpos))
      WRITE(99, *) "  STPOS,XSTRM:", stpos, xstrm
   ELSE
      stpos = 0
      xstrm = 0.0
   END IF
   Cstrm = 0
   npos = Nvals
   100 newflg = 1
   IF (Cstrm > 0) THEN
      !         see if this storm is in any existing ones
      i = 0
      Loop_1_1: DO
         i = i + 1
         !             already have it
         !             WRITE(99,*) 'fail storm:',NPOS,INDX(NPOS)
         IF (Indx(npos) >= Ststrm(1, i) .AND. Indx(npos) <= Enstrm(1, i)) newflg = 0
         IF (newflg/=1 .OR. i >= Cstrm) EXIT Loop_1_1
      END DO Loop_1_1
   END IF
   IF (newflg == 1) THEN
      !         a new storm, find beginning of storm
      IF (abs(xstrm) < 1E-4) THEN
         rtmp = Yx(Indx(npos)) * abs(Fstrm) / 100.0
      ELSE
         rtmp = xstrm
      END IF
      !         WRITE(99,*) 'new storm1:',NPOS,INDX(NPOS),YX(INDX(NPOS)),RTMP
      ststrj = Indx(npos) + 1
      Loop_1_2: DO
         ststrj = ststrj - 1
         IF (Yx(ststrj - 1) <= rtmp .OR. ststrj <= 1) THEN
            !         find end of storm
            enstrj = Indx(npos) - 1
            DO
               enstrj = enstrj + 1
               IF (enstrj >= Nvals .OR. Yx(enstrj + 1) <= rtmp) THEN
                  Cstrm = Cstrm + 1
                  Ststrm(1, Cstrm) = ststrj
                  Enstrm(1, Cstrm) = enstrj
                  EXIT Loop_1_2
               END IF
            END DO
         END IF
      END DO Loop_1_2
      !         WRITE (99,*) 'new storm2:',CSTRM,NPOS,INDX(NPOS),STSTRJ,ENSTRJ
   END IF
   npos = npos - 1
   IF (Cstrm < Lstrm .AND. npos > stpos) GOTO 100
   WRITE(99, *) "out of find loop:", Cstrm, Lstrm, npos
   totdys = 0
   DO i = 1, Cstrm
      !       WRITE(99,*)
      !       WRITE(99,*) 'storm:',I
      j = Ststrm(1, i) - 1
      !       WRITE(99,*) 'before:',J,YX(J)

      Trstrm(i) = 0.0
      !       initialize storm peak values
      Strmpk(i) = Yx(Ststrm(1, i))
      rcnt = 0.0
      DO j = Ststrm(1, i), Enstrm(1, i)
         rcnt = rcnt + 1.0
         Trstrm(i) = Trstrm(i) + Yx(j)
         !           new storm peak
         IF (Yx(j) > Strmpk(i)) Strmpk(i) = Yx(j)
      END DO
      !       compute average storm volume
      Avstvl(i) = Trstrm(i) / rcnt

      j = Enstrm(1, i) + 1
      !       WRITE(99,*) 'after :',J,YX(J)
      !       calculate calendar start day
      cntdys = Enstrm(1, i) - Ststrm(1, i) + 1
      totdys = totdys + cntdys
      !       WRITE(99,*) 'day cnt:',CNTDYS,TOTDYS
      k = Ststrm(1, i) - 1
      CALL timadd(Start, Tu, Ts, k, Ststrm(1, i))
      !       calculate calendar end day
      k = Enstrm(1, i) - 1
      CALL timadd(Start, Tu, Ts, k, Enstrm(1, i))
      Enstrm(4, i) = 24
   END DO

END SUBROUTINE cmstrm

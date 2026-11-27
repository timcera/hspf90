!

SUBROUTINE wsgen(Messfl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXWIN.INC'
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MXCOV = 7, MXSEN = 20, MXLOC = 500, MXLINE = 10, MXGEN = 10, MXWDM = 4, &
         & MXINTV = 10000, MXBASN = 5
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   !
   ! Local variable declarations
   !
   INTEGER :: act, bascur, brsfg, cmptyp, donfg, dtran, emfg, fe, gencnt, i, i0, i1, i78, im1, &
         & inidur, jstsav, lincnt, locxfg, lwdm, mapflg, modlid, nanal, nbasin, nclas, nloc, &
         & numhed, nwdm, pltdev, resp, retcod, sactiv, sclu, sctrid, sgrp, stacod, ts, tu, &
         & uedfg, unsave, usrlev, wdmerr, wdmpfl, wdmsfl
   INTEGER, DIMENSION(MXLINE) :: adsn
   INTEGER, DIMENSION(2) :: arhlog
   CHARACTER(64), DIMENSION(MXBASN) :: basdes, bucipa
   CHARACTER(8), DIMENSION(MXBASN) :: basnam
   CHARACTER(4), DIMENSION(MXBASN, MXWDM) :: bwdid
   CHARACTER(64), DIMENSION(MXBASN, MXWDM) :: bwdmnm
   CHARACTER(8), DIMENSION(MXLINE) :: cconnm, crchnm, cscenm
   CHARACTER(8) :: cdsid, tmpnam
   CHARACTER(1), DIMENSION(1) :: cdum
   INTEGER, DIMENSION(6) :: edate, sdate, sedate, ssdate
   INTEGER, DIMENSION(1) :: filun
   CHARACTER(1) :: flgchr
   CHARACTER(64) :: fname, ucipth
   INTEGER, DIMENSION(MXGEN) :: genbuf
   CHARACTER(78), DIMENSION(3) :: headnm
   REAL, DIMENSION(MXLOC) :: lat, lng
   INTEGER, DIMENSION(MXLOC) :: lcid
   CHARACTER(4), DIMENSION(MXWDM) :: lwdid, wdid
   CHARACTER(64), DIMENSION(MXWDM) :: lwdnam, wdname
   INTEGER, DIMENSION(MXCOV) :: mapcov
   INTEGER, DIMENSION(MXBASN) :: nbwdm
   INTEGER, DIMENSION(MXSEN) :: plclr, plntyp, ppatrn, psymbl
   CHARACTER(8), DIMENSION(1) :: pthnam
   CHARACTER(80), DIMENSION(MXLOC) :: tbuf80
   CHARACTER(1), DIMENSION(80, MXLOC) :: tbuff
   CHARACTER(64), DIMENSION(1) :: tfname
   EXTERNAL agener, anprgt, clcnt, clfdsn, dobann, drscan, dtact, dtget, gpclos, gpopen, gtadsn, &
         & inwseg, mltbas, pdnplt, pmxcnw, prntxi, prntxt, prwmap, q1edit, q1init, qgetf, qresp, &
         & qsetfn, sspeci, tsdrre, tsdsgn, wdboun, wdmset, wsgana, wsgsim, wsgsys, wstrd, wstwr, &
         & zbldwr, zmnsst, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     main scenario generator routine

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(tbuf80, tbuff)

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   sclu = 54
   i0 = 0
   i1 = 1
   im1 = -1
   i78 = 78
   fe = 99
   pltdev = 1
   inidur = 1
   OPEN(UNIT = fe, FILE="error.fil", STATUS="UNKNOWN")
   WRITE(fe, *) "about to open gks"
   CALL gpopen(fe)
   WRITE(fe, *) "just opened gks"
   !     initialize location change flag
   locxfg = 0
   !     set default units for simulation
   emfg = 1
   !     initialize scenario/simulate related variables
   sactiv = 0
   unsave = 0
   jstsav = 0
   tmpnam = " "
   !     initialize number of data sets for analysis
   nanal = 0

   !     open boundary data file
   CALL wdboun(wdmpfl, retcod, fname, numhed, headnm, sctrid, flgchr)
   IF (retcod/=0) THEN
      !       error on open or check of boundary data file
      sgrp = 10
      CALL prntxi(Messfl, sclu, sgrp, retcod)
      WRITE(fe, *) "no boundary data available", retcod
      mapflg = 0
      fname = "GENSCN.STA"
      numhed = 2
      headnm(1) = "GENSCN 2.b"
      headnm(2) = "generic version dated 12/94"
   ELSE
      WRITE(fe, *) "boundary data available", retcod
      mapflg = 1
   END IF

   !     send message to screen for pre-initialization, get sta file name
   cdum(1) = " "
   CALL zbldwr(i1, cdum, i1, i1, donfg)
   CALL zbldwr(i1, cdum, i0, i1, donfg)
   CALL zbldwr(i1, cdum, i0, i1, donfg)
   CALL dobann(Messfl, sclu, headnm, numhed, im1, flgchr)
   CALL zmnsst
   !     make previous available
   i = 4
   CALL zstcma(i, i1)
   sgrp = 25
   CALL q1init(Messfl, sclu, sgrp)
   tfname(1) = fname
   CALL qsetfn(i1, tfname)
   !     ask user to enter file name
   CALL q1edit(resp)
   !     make previous unavailable
   i = 4
   CALL zstcma(i, i0)
   IF (resp/=2) THEN
      !       get file name from screen
      CALL qgetf(i1, filun)
      INQUIRE(UNIT = filun(1), NAME=tfname(1))
      CLOSE(UNIT = filun(1))

      CALL dobann(Messfl, sclu, headnm, numhed, i1, flgchr)
      ts = 1

      !       read current state of system
      CALL wstrd(tfname(1), MXSEN, MXLINE, MXCOV, MXWDM, MXBASN, nwdm, wdname, wdid, modlid, &
            & uedfg, brsfg, tu, arhlog, dtran, plclr, plntyp, ppatrn, psymbl, sdate, edate, &
            & mapcov, stacod, nanal, adsn, nbasin, nbwdm, bwdid, basnam, basdes, bucipa, &
            & bwdmnm)

      IF (stacod == 1) THEN
         !         problem reading sta file, cant continue
         sgrp = 14
         CALL prntxt(Messfl, sclu, sgrp)
      ELSE
         !         okay to continue
         !           save screen text
         IF (nbasin > 1) CALL zmnsst
         !         do menu for multiple basins
         sgrp = 20
         CALL mltbas(Messfl, sclu, sgrp, MXBASN, MXWDM, nbasin, basnam, basdes, nwdm, nbwdm, &
               & wdname, wdid, bwdmnm, bwdid, bucipa, lwdm, lwdnam, lwdid, ucipth, bascur)

         !         display initializing message
         !           need to do header again
         IF (nbasin > 1) CALL dobann(Messfl, sclu, headnm, numhed, i1, flgchr)
         sgrp = 13
         CALL pmxcnw(Messfl, sclu, sgrp, i1, im1, i1, lincnt)

         !         set wdm files for scenario generator including global names
         sgrp = 6
         CALL wdmset(Messfl, sclu, sgrp, MXINTV, MXWDM, lwdm, lwdnam, lwdid, wdmsfl, wdmerr)

         IF (wdmerr == 0) THEN
            !           pass wdm unit number to segment drawing routines
            CALL inwseg(wdmsfl)

            !           scan time series directory
            CALL drscan(wdmsfl, MXLOC, MXLINE, nanal, adsn, ucipth, i1, nloc, lat, lng, lcid)

            !           set class dataset information
            CALL clcnt(nclas)
            DO i = 1, nclas
               CALL clfdsn(i)
            END DO

            !             welcome message and main loop
            10 CALL dobann(Messfl, sclu, headnm, numhed, i1, flgchr)
            CALL zmnsst
            !             display option menu
            sgrp = 1
            CALL qresp(Messfl, sclu, sgrp, resp)
            SELECT CASE (resp)
            CASE (1)
            CASE (2)

               !               pick scenario, location, constituent data sets
               locxfg = 1
               pthnam(1) = " "
               CALL sspeci(Messfl, pthnam)
               !               get active and selected datasets
               CALL gtadsn(MXLINE, nanal, adsn)
               GOTO 20
            CASE (3)

               !               analysis
               CALL wsgana(Messfl, sclu, MXLINE, wdmsfl, brsfg, mapflg, MXLOC, wdmpfl, MXCOV, &
                     & MXSEN, nanal, adsn, tu, ts, sdate, edate, inidur, plntyp, plclr, &
                     & ppatrn, psymbl, dtran, pltdev, arhlog, nloc, lcid, lat, lng, locxfg, &
                     & mapcov, cscenm, crchnm, cconnm)
               GOTO 20
            CASE (4)

               !               query
               sgrp = 4
               CALL prntxt(Messfl, sclu, sgrp)
               GOTO 20
            CASE (5)

               !               change system specifications
               CALL wsgsys(Messfl, fname, MXSEN, MXLOC, MXLINE, MXCOV, MXWDM, MXBASN, nwdm, &
                     & wdname, wdid, modlid, arhlog, plclr, plntyp, ppatrn, psymbl, mapcov, &
                     & nanal, adsn, MXINTV, uedfg, brsfg, nbasin, nbwdm, bwdid, basnam, &
                     & basdes, bucipa, bwdmnm, lwdm, lwdnam, lwdid, ucipth, bascur, wdmsfl, &
                     & nloc, lat, lng, lcid, tu, sdate, edate, sactiv, unsave, jstsav)
               !               get dates for current active date set in case they changed
               CALL dtact(i)
               CALL dtget(i, act, cdsid, sdate, edate, ssdate, sedate, tu, ts, dtran)
               GOTO 20
            CASE (6)

               !               check user level to see if simulate available
               i = 45
               CALL anprgt(i, usrlev)
               IF (usrlev == 0) THEN
                  !                 user not experienced, don't allow in
                  sgrp = 11
                  CALL prntxt(Messfl, sclu, sgrp)
               ELSE IF (usrlev == 2) THEN
                  !                 experienced user, allow in
                  IF (modlid == 0) THEN
                     !                   perform hspf simulation
                     CALL wsgsim(Messfl, wdmsfl, MXSEN, ucipth, sctrid, uedfg, sactiv, unsave, &
                           & jstsav, tmpnam, emfg)
                     !                   get active and selected datasets, may have changed
                     CALL gtadsn(MXLINE, nanal, adsn)
                  ELSE IF (modlid == 2) THEN
                     !                   perform daflow simulation, cant yet
                     sgrp = 7
                     CALL prntxt(Messfl, sclu, sgrp)
                  ELSE
                     !                   dont know about model
                     sgrp = 8
                     CALL prntxi(Messfl, sclu, sgrp, modlid)
                  END IF
               END IF
               GOTO 20
            CASE (7)

               !               gener
               pthnam(1) = " "
               CALL agener(Messfl, wdmsfl, MXGEN, pthnam, gencnt, genbuf)
               IF (gencnt > 0) THEN
                  IF (gencnt < MXGEN) THEN
                     !                   we've added some data sets, add to time series directory
                     DO i = 1, gencnt
                        CALL tsdsgn(wdmsfl, genbuf(i))
                     END DO
                  ELSE IF (gencnt == MXGEN) THEN
                     !                   we've filled the buffer, rescan directory
                     CALL tsdrre(wdmsfl, i0, i0)
                  END IF
               END IF
               GOTO 20
            CASE (8)

               !               done, return to DOS
               !               make previous available
               i = 4
               CALL zstcma(i, i1)
               sgrp = 110
               CALL q1init(Messfl, sclu, sgrp)
               tfname(1) = fname
               CALL qsetfn(i1, tfname)
               !               ask user to enter file name
               CALL q1edit(resp)
               IF (resp/=2) THEN
                  !                 go ahead and exit
                  CALL qgetf(i1, filun)
                  INQUIRE(UNIT = filun(1), NAME=tfname(1))
                  CLOSE(UNIT = filun(1))
                  resp = 8
                  !                 put up exit screen
                  sgrp = 111
                  CALL pmxcnw(Messfl, sclu, sgrp, i1, i1, i1, i)
               END IF
               !               make previous unavailable
               i = 4
               CALL zstcma(i, i0)
               GOTO 20
            END SELECT

            !               map
            IF (mapflg == 1) THEN
               !                 map data exists, do map
               pthnam(1) = " "
               CALL prwmap(Messfl, MXLOC, im1, wdmpfl, MXCOV, pthnam(1), brsfg, nloc, lcid, lat, &
                     & lng, locxfg, mapcov)
            ELSE
               !                 no boundaries to map
               sgrp = 9
               CALL prntxt(Messfl, sclu, sgrp)
               resp = 2
            END IF
            !               get active and selected datasets
            CALL gtadsn(MXLINE, nanal, adsn)

            20 IF (resp <= 7) GOTO 10

            !           what type computer
            CALL anprgt(i1, cmptyp)
            IF (cmptyp/=1) THEN
               !             close all windows
               DO i = 1, MXWIN
                  CALL pdnplt(i, i1, i0)
               END DO
            END IF
            !           get active and selected datasets
            CALL gtadsn(MXLINE, nanal, adsn)

            !           shut down GKS
            CALL gpclos(fe)

            !           write current state of system
            CALL wstwr(tfname(1), MXSEN, MXLINE, MXCOV, MXWDM, MXBASN, nwdm, wdname, wdid, modlid, &
                  & uedfg, brsfg, tu, arhlog, plclr, plntyp, ppatrn, psymbl, sdate, edate, &
                  & mapcov, nanal, adsn, nbasin, nbwdm, bwdid, basnam, basdes, bucipa, bwdmnm)
         END IF
      END IF
   END IF

END SUBROUTINE wsgen


SUBROUTINE wstrd(Fname, Mxsen, Mxline, Mxcov, Mxwdm, Mxbasn, Nwdm, Wdname, Wdid, Modlid, Uedfg, &
      & Brsfg, Tu, Arhlog, Dtran, Plclr, Plntyp, Ppatrn, Psymbl, Sdate, Edate, Mapcov, &
      & Stacod, Nselec, Seldsn, Nbasin, Nbwdm, Bwdid, Basnam, Basdes, Bucipa, Bwdmnm)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXMAP.INC'
   INCLUDE 'PMXSEG.INC'
   INCLUDE 'PMXWIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxsen
   INTEGER, INTENT(IN) :: Mxline
   INTEGER, INTENT(IN) :: Mxcov
   INTEGER, INTENT(IN) :: Mxwdm
   INTEGER, INTENT(IN) :: Mxbasn
   CHARACTER(64), INTENT(IN) :: Fname
   INTEGER, INTENT(INOUT) :: Nwdm
   CHARACTER(64), INTENT(OUT), DIMENSION(Mxwdm) :: Wdname
   CHARACTER(4), INTENT(INOUT), DIMENSION(Mxwdm) :: Wdid
   INTEGER, INTENT(OUT) :: Modlid
   INTEGER, INTENT(OUT) :: Uedfg
   INTEGER, INTENT(OUT) :: Brsfg
   INTEGER :: Tu
   INTEGER, INTENT(OUT), DIMENSION(2) :: Arhlog
   INTEGER :: Dtran
   INTEGER, INTENT(OUT), DIMENSION(Mxsen) :: Plclr
   INTEGER, INTENT(OUT), DIMENSION(Mxsen) :: Plntyp
   INTEGER, INTENT(OUT), DIMENSION(Mxsen) :: Ppatrn
   INTEGER, INTENT(OUT), DIMENSION(Mxsen) :: Psymbl
   INTEGER, DIMENSION(6) :: Sdate
   INTEGER, DIMENSION(6) :: Edate
   INTEGER, INTENT(OUT), DIMENSION(Mxcov) :: Mapcov
   INTEGER, INTENT(OUT) :: Stacod
   INTEGER, INTENT(INOUT) :: Nselec
   INTEGER, INTENT(OUT), DIMENSION(Mxline) :: Seldsn
   INTEGER, INTENT(INOUT) :: Nbasin
   INTEGER, INTENT(INOUT), DIMENSION(Mxbasn) :: Nbwdm
   CHARACTER(4), DIMENSION(Mxbasn, Mxwdm) :: Bwdid
   CHARACTER(8), INTENT(OUT), DIMENSION(Mxwdm) :: Basnam
   CHARACTER(64), INTENT(OUT), DIMENSION(Mxbasn) :: Basdes
   CHARACTER(64), INTENT(OUT), DIMENSION(Mxbasn) :: Bucipa
   CHARACTER(64), INTENT(OUT), DIMENSION(Mxbasn, Mxwdm) :: Bwdmnm
   !
   ! Local variable declarations
   !
   INTEGER :: act, csl, cun, curani, curdat, curmap, dtts, dttu, i, i0, i1, i4, id, ifl, intact, &
         & j, mapbrd, mapdev, mapwin, nanim, ndates, nline, nmaps, nseg, nwin, pltwin, sbcolr, &
         & sfcolr, sym, ubcolr, ufcolr
   CHARACTER(20) :: aname
   INTEGER, DIMENSION(MXSEG) :: atmaj, atmin, clr1, clr2, clr3, dsn
   INTEGER, DIMENSION(2) :: backcl, sedate, ssdate
   REAL, DIMENSION(MXMAP) :: basex, basey, lgsize, mpnmsz
   CHARACTER(8) :: cdsid, con, loc, sen
   CHARACTER(1), DIMENSION(1) :: cint
   CHARACTER(8), DIMENSION(MXMAP) :: cmsid
   CHARACTER(1), DIMENSION(2) :: ctmp
   CHARACTER(64), DIMENSION(MXMAP) :: lbasnm
   INTEGER, DIMENSION(MXMAP) :: legcol, legflg, mpnmcl, mpnmfg
   REAL :: lsize, msize
   REAL, DIMENSION(2, MXMAP) :: rlat, rlng
   REAL, DIMENSION(MXSEG) :: rmax, rmin, wid1, wid2, wid3
   CHARACTER(1), DIMENSION(4) :: wdid1
   REAL, DIMENSION(4, MXWIN) :: windim
   INTEGER, DIMENSION(MXWIN) :: wipeit, wtype
   EXTERNAL carvar, cladd, clinit, clput, clputg, cvarar, dtadd, dtget, dtinit, dtput, iniseg, &
         & intchr, mapini, modani, putwin, qupcas, stcura, stnani
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     read current state of system

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     FNAME  - Status file name
   !     MXSEN  - Maximum number of scenarios
   !     MXLINE - maximum lines on plot
   !     MXCOV  - Maximum coverages on map
   !     MXWDM  - Maximum number of wdm files
   !     WDNAME - Name of each wdm data file
   !     NWDM   - number of wdm data files
   !     WDID   - id for each wdm data file
   !     MODLID - Model ID code - 0:HSPF, 2:DAFLOW
   !     UEDFG  - user allowed to edit UCI file flag
   !     BRSFG  - browse flag: 1-go to browse screen from map click
   !     TU     - time units (1-sec, 2-min, 3-hour, 4-day....)
   !     ARHLOG - type of axis - 1- arith, 2-log
   !     PLCLR  - line colors for each line
   !     PLNTYP - line types for each line
   !     PPATRN - fill pattern for plots
   !     PSYMBL - symbol type for each line
   !     SDATE  - start of plot (yr,mo,dy,hr,mn,sec)
   !     EDATE  - end of plot (yr,mo,dy,hr,mn,sec)
   !     DTRAN  - data transformation flag
   !     MAPCOV - color for each map coverage
   !     STACOD - return code from sta file read
   !     NSELEC - number of selected data sets
   !     SELDSN - array of selected data set numbers
   !     NBASIN - number of basins available
   !     NBWDM  - number of wdm files for this basin
   !     BASNAM - basin name
   !     BASDES - basin description
   !     BUCIPA - basin uci path
   !     BWDID  - basin wdm file ids
   !     BWDMNM - basin wdm file names

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   Stacod = 0
   i0 = 0
   i1 = 1
   i4 = 4
   ifl = 98
   OPEN(UNIT = ifl, FILE=Fname, STATUS="OLD")

   !     model ID, number of wdm files, WDM file name, WDM file id
   READ(ifl, 99001, ERR=100, END=100) Modlid, Nwdm, Wdid(1), Wdname(1)

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(2I5, 1X, a4, a64)
   CALL cvarar(i4, Wdid(1), i4, wdid1)
   CALL qupcas(i4, wdid1)
   CALL carvar(i4, wdid1, i4, Wdid(1))
   !       no wdm id given, give default name
   IF (Wdid(1) == "    ") Wdid(1) = "WDM1"
   IF (Nwdm > 1) THEN
      !       using multiple wdm files, read in all the names
      DO i = 2, Nwdm
         READ(ifl, 99002, ERR=100, END=100) Wdid(i), Wdname(i)
         99002 FORMAT(11X, a4, a64)
         CALL cvarar(i4, Wdid(i), i4, wdid1)
         CALL qupcas(i4, wdid1)
         CALL carvar(i4, wdid1, i4, Wdid(i))
         IF (Wdid(i) == "    ") THEN
            !           no wdm id given, give default name
            CALL intchr(i, i1, i1, j, cint)
            Wdid(i) = "WDM" // cint(1)
         END IF
      END DO
   END IF
   !     line defaults, allow user to edit flag, browse from map click flag
   READ(ifl, 99004, ERR=100, END=100) nline, ctmp
   99004 FORMAT(1I5, 4X, a1, 4X, a1)
   IF (ctmp(1) == " " .OR. ctmp(1) == "1") THEN
      Uedfg = 1
   ELSE
      Uedfg = 0
   END IF
   IF (ctmp(2) == " " .OR. ctmp(2) == "0") THEN
      Brsfg = 0
   ELSE
      Brsfg = 1
   END IF
   DO i = 1, nline
      READ(ifl, 99005, ERR=100, END=100) Plclr(i), Plntyp(i), Psymbl(i), Ppatrn(i)
   END DO
   DO i = nline + 1, Mxline
      Plclr(i) = i
      Plntyp(i) = 1
      Psymbl(i) = 0
      Ppatrn(i) = 0
   END DO
   !     map device, border, map interation default
   READ(ifl, 99005, ERR=100, END=100) mapdev, mapbrd, intact
   !     number of windows, current map window, current plot window
   READ(ifl, 99005, ERR=100, END=100) nwin, mapwin, pltwin
   !     number of classes
   READ(ifl, 99005, ERR=100, END=100) i
   CALL clinit
   !     class details
   DO j = 1, i
      !       sen, loc, const, activefg, symbol, unsel color, sel color
      READ(ifl, 99007, ERR=100, END=100) sen, loc, con, act, sym, cun, csl, msize
      99007 FORMAT(3(2X, a8), 4I5, 1F10.3)
      CALL cladd(i0, id)
      CALL clput(id, sen, loc, con, act)
      CALL clputg(id, sym, cun, csl, msize)
   END DO
   !     timeseries data
   READ(ifl, 99006, ERR=100, END=100) Tu, Arhlog(1), Arhlog(2)
   99006 FORMAT(5X, i5, 10X, 1I5, 5X, 1I5)
   !     read number of dates
   READ(ifl, 99005, ERR=100, END=100) ndates, curdat
   CALL dtinit
   DO j = 1, ndates
      !       read each set of starting and ending dates
      READ(ifl, 99013, ERR=100, END=100) cdsid, Sdate, Edate, ssdate, sedate, dttu, dtts, Dtran
      99013 FORMAT(a8, 2X, 2(i5, 5I3), 2(2X, 2I3), 2X, i2, i4, i2)
      IF (curdat == j) THEN
         !         this date set is active
         act = 1
      ELSE
         act = 0
      END IF
      CALL dtadd(i0, id)
      !       put specs for each date set into common
      CALL dtput(id, act, cdsid, Sdate, Edate, ssdate, sedate, dttu, dtts, Dtran)
   END DO
   !     get dates for current active date set
   CALL dtget(curdat, act, cdsid, Sdate, Edate, ssdate, sedate, Tu, dtts, Dtran)
   DO j = 1, nwin
      !       read window dimensions, type
      READ(ifl, 99009, ERR=100, END=100)(windim(i, j), i = 1, 4), wtype(j)
      99009 FORMAT(4F10.3, i10)
      wipeit(j) = 0
   END DO
   !     put window info to common
   CALL putwin(MXWIN, wipeit, mapwin, pltwin, wtype, nwin, windim)
   !     read size of lettering for map options
   READ(ifl, 99011, ERR=100, END=100) lsize, sfcolr, ufcolr, sbcolr, ubcolr
   99011 FORMAT(f10.3, 4I5)
   !     read background to fill in and colors for each coverage
   !     1-states,2-counties,3-regions,4-accunits,5-allhyd,6-majhyd
   READ(ifl, 99005, ERR=100, END=100) backcl, Mapcov
   !     read number of maps
   READ(ifl, 99005, ERR=100, END=100) nmaps, curmap
   DO i = 1, nmaps
      !       read map details
      READ(ifl, 99010, ERR=100, END=100) mpnmfg(i), mpnmcl(i), mpnmsz(i)
      99010 FORMAT(2I5, f10.3)
      READ(ifl, 99003, ERR=100, END=100) legflg(i), lbasnm(i)
      99003 FORMAT(i5, 10X, a64)
      READ(ifl, 99008, ERR=100, END=100) rlat(1, i), rlat(2, i), rlng(1, i), rlng(2, i)
      READ(ifl, 99008, ERR=100, END=100) basey(i), basex(i)
      READ(ifl, 99012, ERR=100, END=100) legcol(i), lgsize(i), cmsid(i)
      99012 FORMAT(5X, i5, 1F10.3, a8)
   END DO

   !     read animation specifications
   !     read number of animations, current active animation
   READ(ifl, 99005, ERR=100, END=100) nanim, curani
   CALL stnani(nanim)
   CALL stcura(curani)
   DO j = 1, nanim
      !       read number of map segment specs, name of this animation
      READ(ifl, 99015, ERR=100, END=100) nseg, aname
      99015 FORMAT(i5, 5X, a20)
      DO i = 1, nseg
         !         read map segment details
         READ(ifl, 99014, ERR=100, END=100) atmaj(i), atmin(i), clr1(i), clr2(i), clr3(i), dsn(i) &
               & , rmin(i), rmax(i), wid1(i), wid2(i), wid3(i)
         99014 FORMAT(6I5, 5F10.3)
      END DO
      CALL iniseg(j, nseg, atmaj, atmin, clr1, clr2, clr3, dsn, rmin, rmax, wid1, wid2, wid3)
      CALL modani(j, aname)
   END DO

   !     read number of selected data sets
   READ(ifl, 99005, ERR=100, END=100) Nselec
   !       too many selected, can only have mxline selected data sets
   IF (Nselec > Mxline) Nselec = Mxline
   !       some data sets selected, read selected data set numbers
   IF (Nselec > 0) READ(ifl, 99005, ERR=100, END=100)(Seldsn(i), i = 1, Nselec)

   !     read number of basins available
   READ(ifl, 99005, ERR=100, END=100) Nbasin
   !     clear out character strings
   DO j = 1, Mxbasn
      DO i = 1, Mxwdm
         Bwdid(j, i) = " "
         Bwdmnm(j, i) = " "
      END DO
   END DO
   DO j = 1, Nbasin
      !       read each set of basin specs
      READ(ifl, 99016, ERR=100, END=100) Basnam(j), Basdes(j), Nbwdm(j)
      99016 FORMAT(a8, 2X, a64, 1X, i5)
      IF (Nbwdm(j) > 0) THEN
         DO i = 1, Nbwdm(j)
            READ(ifl, 99017, ERR=100, END=100) Bwdid(j, i), Bwdmnm(j, i)
            99017 FORMAT(4X, a4, 2X, a64)
            CALL cvarar(i4, Bwdid(j, i), i4, wdid1)
            CALL qupcas(i4, wdid1)
            CALL carvar(i4, wdid1, i4, Bwdid(j, i))
         END DO
      END IF
      READ(ifl, 99018, ERR=100, END=100) Bucipa(j)
      99018 FORMAT(10X, a64)
   END DO

   !     put map info into common
   CALL mapini(nmaps, mapdev, mapbrd, intact, mpnmfg, mpnmcl, sfcolr, ufcolr, sbcolr, ubcolr, &
         & backcl, mpnmsz, rlat, rlng, lsize, curmap, lbasnm, legflg, basey, basex, lgsize, &
         & legcol, cmsid)

   GOTO 200

   !     return error code
   100 Stacod = 1
   200 CLOSE(UNIT = 98)
   99005 FORMAT(16I5)
   99008 FORMAT(4F10.3)

END SUBROUTINE wstrd


SUBROUTINE wstwr(Fname, Mxsen, Mxline, Mxcov, Mxwdm, Mxbasn, Nwdm, Wdname, Wdid, Modlid, Uedfg, &
      & Brsfg, Tu, Arhlog, Plclr, Plntyp, Ppatrn, Psymbl, Sdate, Edate, Mapcov, Nselec, &
      & Seldsn, Nbasin, Nbwdm, Bwdid, Basnam, Basdes, Bucipa, Bwdmnm)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXMAP.INC'
   INCLUDE 'PMXWIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxsen
   INTEGER, INTENT(IN) :: Mxline
   INTEGER, INTENT(IN) :: Mxcov
   INTEGER, INTENT(IN) :: Mxwdm
   INTEGER, INTENT(IN) :: Mxbasn
   CHARACTER(64), INTENT(IN) :: Fname
   INTEGER, INTENT(IN) :: Nwdm
   CHARACTER(64), INTENT(IN), DIMENSION(Mxwdm) :: Wdname
   CHARACTER(4), INTENT(IN), DIMENSION(Mxwdm) :: Wdid
   INTEGER, INTENT(IN) :: Modlid
   INTEGER, INTENT(IN) :: Uedfg
   INTEGER, INTENT(IN) :: Brsfg
   INTEGER, INTENT(IN) :: Tu
   INTEGER, INTENT(IN), DIMENSION(2) :: Arhlog
   INTEGER, INTENT(IN), DIMENSION(Mxsen) :: Plclr
   INTEGER, INTENT(IN), DIMENSION(Mxsen) :: Plntyp
   INTEGER, INTENT(IN), DIMENSION(Mxsen) :: Ppatrn
   INTEGER, INTENT(IN), DIMENSION(Mxsen) :: Psymbl
   INTEGER, DIMENSION(6) :: Sdate
   INTEGER, DIMENSION(6) :: Edate
   INTEGER, INTENT(IN), DIMENSION(Mxcov) :: Mapcov
   INTEGER, INTENT(IN) :: Nselec
   INTEGER, INTENT(IN), DIMENSION(Mxline) :: Seldsn
   INTEGER, INTENT(IN) :: Nbasin
   INTEGER, INTENT(IN), DIMENSION(Mxbasn) :: Nbwdm
   CHARACTER(4), INTENT(IN), DIMENSION(Mxbasn, Mxwdm) :: Bwdid
   CHARACTER(8), INTENT(IN), DIMENSION(Mxwdm) :: Basnam
   CHARACTER(64), INTENT(IN), DIMENSION(Mxbasn) :: Basdes
   CHARACTER(64), INTENT(IN), DIMENSION(Mxbasn) :: Bucipa
   CHARACTER(64), INTENT(IN), DIMENSION(Mxbasn, Mxwdm) :: Bwdmnm
   !
   ! Local variable declarations
   !
   INTEGER :: act, atmaj, atmin, clr1, clr2, clr3, csl, cun, curani, curdat, curmap, dsn, dtran, &
         & dtts, dttu, i, ifl, intact, j, mapbrd, mapdev, mapwin, nanim, ndates, nmaps, nseg, &
         & nwin, pltwin, sbcolr, sfcolr, sym, ubcolr, ufcolr
   CHARACTER(20) :: aname
   INTEGER, DIMENSION(2) :: backcl, sedate, ssdate
   REAL, DIMENSION(MXMAP) :: basex, basey, lgsize, mpnmsz
   CHARACTER(8) :: cdsid, con, loc, sen
   CHARACTER(8), DIMENSION(MXMAP) :: cmsid
   CHARACTER(64), DIMENSION(MXMAP) :: lbasnm
   INTEGER, DIMENSION(MXMAP) :: legcol, legflg, mpnmcl, mpnmfg
   REAL :: lsize, msize, rmax, rmin, wid1, wid2, wid3
   REAL, DIMENSION(2, MXMAP) :: rlat, rlng
   REAL, DIMENSION(4, MXWIN) :: windim
   INTEGER, DIMENSION(MXWIN) :: wipeit, wtype
   EXTERNAL clcnt, clget, clgetg, dtcnt, dtget, getan1, getseg, getwin, gtcura, gtnani, gtnseg, &
         & mapget
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     write current state of system

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     FNAME  - Status file name
   !     MXSEN  - Maximum number of scenarios
   !     MXLINE - maximum lines on plot
   !     MXCOV  - Maximum coverages on map
   !     MXWDM  - Maximum number of wdm files
   !     WDNAME - Name of each wdm data file
   !     NWDM   - number of wdm data files
   !     WDID   - id of each wdm data file
   !     MODLID - Model ID code - 0:HSPF, 2:DAFLOW
   !     UEDFG  - user allowed to edit UCI file flag
   !     BRSFG  - browse flag: 1-go to browse screen from map click
   !     TU     - time units (1-sec, 2-min, 3-hour, 4-day....)
   !     ARHLOG - type of axis - 1- arith, 2-log
   !     PLCLR  - line colors for each line
   !     PLNTYP - line types for each line
   !     PPATRN - fill pattern for plots
   !     PSYMBL - symbol type for each line
   !     SDATE  - start of plot (yr,mo,dy,hr,mn,sec)
   !     EDATE  - end of plot (yr,mo,dy,hr,mn,sec)
   !     MAPCOV - color for each map coverage
   !     NSELEC - number of selected data sets
   !     SELDSN - array of selected data set numbers
   !     NBASIN - number of basins available
   !     NBWDM  - number of wdm files for this basin
   !     BASNAM - basin name
   !     BASDES - basin description
   !     BUCIPA - basin uci path
   !     BWDID  - basin wdm file ids
   !     BWDMNM - basin wdm file names

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     get map info from common
   CALL mapget(MXMAP, nmaps, mapdev, mapbrd, intact, mpnmfg, mpnmcl, sfcolr, ufcolr, sbcolr, &
         & ubcolr, backcl, mpnmsz, rlat, rlng, lsize, curmap, lbasnm, legflg, basey, basex, &
         & lgsize, legcol, cmsid)

   ifl = 98
   OPEN(UNIT = ifl, FILE=Fname, STATUS="OLD")

   !     model ID and WDM file name
   WRITE(ifl, 99001) Modlid, Nwdm, Wdid(1), Wdname(1)

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(2I5, 1X, a4, a64)
   IF (Nwdm > 1) THEN
      !       multiple wdm files exist
      DO i = 2, Nwdm
         WRITE(ifl, 99002) Wdid(i), Wdname(i)
         99002 FORMAT(11X, a4, a64)
      END DO
   END IF
   WRITE(ifl, 99004) Mxline, Uedfg, Brsfg
   DO i = 1, Mxline
      WRITE(ifl, 99004) Plclr(i), Plntyp(i), Psymbl(i), Ppatrn(i)
   END DO

   !     map device, border, map interation default
   WRITE(ifl, 99004) mapdev, mapbrd, intact
   !     get window specs from common
   CALL getwin(MXWIN, wipeit, mapwin, pltwin, wtype, nwin, windim)
   !     number of windows, current map window, current plot window
   WRITE(ifl, 99004) nwin, mapwin, pltwin
   !     number of classes
   CALL clcnt(i)
   WRITE(ifl, 99004) i
   !     class details
   DO j = 1, i
      CALL clget(j, sen, loc, con, act)
      CALL clgetg(j, sym, cun, csl, msize)
      WRITE(ifl, 99006) sen, loc, con, act, sym, cun, csl, msize
      99006 FORMAT(3(2X, a8), 4I5, 1F10.3)
   END DO
   !     timeseries data
   WRITE(ifl, 99005) Tu, Arhlog(1), Arhlog(2)
   99005 FORMAT(5X, i5, 10X, 1I5, 5X, 1I5)
   !     number of dates and current date set
   !     number of classes
   CALL dtcnt(ndates)
   curdat = 0
   DO j = 1, ndates
      !       check for current date set
      CALL dtget(j, act, cdsid, Sdate, Edate, ssdate, sedate, dttu, dtts, dtran)
      IF (act == 1) curdat = j
   END DO
   WRITE(ifl, 99004) ndates, curdat
   DO j = 1, ndates
      !       write each set of starting and ending dates
      CALL dtget(j, act, cdsid, Sdate, Edate, ssdate, sedate, dttu, dtts, dtran)
      WRITE(ifl, 99012) cdsid, Sdate, Edate, ssdate, sedate, dttu, dtts, dtran
      99012 FORMAT(a8, 2X, 2(i5, 5I3), 2(2X, 2I3), 2X, i2, i4, i2)
   END DO
   DO j = 1, nwin
      WRITE(ifl, 99008, ERR=100)(windim(i, j), i = 1, 4), wtype(j)
      99008 FORMAT(4F10.3, i10)
   END DO
   !     write size of lettering for map options
   WRITE(ifl, 99010) lsize, sfcolr, ufcolr, sbcolr, ubcolr
   99010 FORMAT(f10.3, 4I5)
   !     write background to fill in and color
   WRITE(ifl, 99004) backcl, Mapcov
   !     write number of maps
   WRITE(ifl, 99004) nmaps, curmap
   DO i = 1, nmaps
      !       write map details
      WRITE(ifl, 99009) mpnmfg(i), mpnmcl(i), mpnmsz(i)
      99009 FORMAT(2I5, f10.3)
      WRITE(ifl, 99003) legflg(i), lbasnm(i)
      99003 FORMAT(i5, 10X, a64)
      WRITE(ifl, 99007) rlat(1, i), rlat(2, i), rlng(1, i), rlng(2, i)
      !       write legend location for this map
      WRITE(ifl, 99007) basey(i), basex(i)
      WRITE(ifl, 99011) legcol(i), lgsize(i), cmsid(i)
      99011 FORMAT(5X, i5, 1F10.3, a8)
   END DO

   !     write animation specifications
   !     write number of animations, current active animation
   CALL gtnani(nanim)
   CALL gtcura(curani)
   WRITE(ifl, 99004) nanim, curani
   DO j = 1, nanim
      !       write number of map segment specs, name of this animation
      CALL gtnseg(j, nseg)
      CALL getan1(j, aname)
      WRITE(ifl, 99014) nseg, aname
      99014 FORMAT(i5, 5X, a20)
      DO i = 1, nseg
         !         write map segment details
         CALL getseg(j, i, atmaj, atmin, clr1, clr2, clr3, rmin, rmax, dsn, wid1, wid2, wid3)
         WRITE(ifl, 99013) atmaj, atmin, clr1, clr2, clr3, dsn, rmin, rmax, wid1, wid2, wid3
         99013 FORMAT(6I5, 5F10.3)
      END DO
   END DO

   !     write number of selected data set numbers to save
   WRITE(ifl, 99004) Nselec
   !       have some active data sets, write data set numbers
   IF (Nselec > 0) WRITE(ifl, 99004)(Seldsn(i), i = 1, Nselec)

   !     write number of basins available
   WRITE(ifl, 99004) Nbasin
   DO j = 1, Nbasin
      !       write each set of basin specs
      WRITE(ifl, 99015) Basnam(j), Basdes(j), Nbwdm(j)
      99015 FORMAT(a8, 2X, a64, 1X, i5)
      IF (Nbwdm(j) > 0) THEN
         DO i = 1, Nbwdm(j)
            WRITE(ifl, 99016) Bwdid(j, i), Bwdmnm(j, i)
            99016 FORMAT(4X, a4, 2X, a64)
         END DO
      END IF
      WRITE(ifl, 99017) Bucipa(j)
      99017 FORMAT(10X, a64)
   END DO

   100 CLOSE(UNIT = 98)
   99004 FORMAT(16I5)
   99007 FORMAT(4F10.3)

END SUBROUTINE wstwr


SUBROUTINE wsgout(Messfl, Sclu, Wdmsfl, Nanal, Adsn, Cscenm, Clocnm, Cconnm)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Nanal
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Wdmsfl
   INTEGER, DIMENSION(Nanal) :: Adsn
   CHARACTER(8), DIMENSION(Nanal) :: Cscenm
   CHARACTER(8), DIMENSION(Nanal) :: Clocnm
   CHARACTER(8), DIMENSION(Nanal) :: Cconnm
   !
   ! Local variable declarations
   !
   CHARACTER(8), DIMENSION(1) :: pthnam
   INTEGER :: resp, sgrp
   EXTERNAL qresp, sglist, sgwmtt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Perform output analysis options for scenario generators.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     WDMSFL - Fortran unit number for WDM file
   !     NANAL  - number of data sets selected for analysis
   !     ADSN   - array of data-set numbers
   !     CSCENM - Scenario name assoc with data in dataset
   !     CLOCNM - Location name assoc with data in dataset
   !     CCONNM - Constituent name assoc with data in dataset

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   pthnam(1) = "AO"

   !       do main output menu
   100 sgrp = 71
   CALL qresp(Messfl, Sclu, sgrp, resp)

   SELECT CASE (resp)
   CASE (1)
   CASE (2)

      !         table time-series values
      CALL sgwmtt(Messfl, Wdmsfl, pthnam, Nanal, Adsn, Cscenm, Clocnm, Cconnm)

      !         all done with Output
      GOTO 200
   CASE (3)
      GOTO 200
   END SELECT

   !         list time-series values
   CALL sglist(Messfl, Wdmsfl, pthnam, Nanal, Adsn, Cscenm, Clocnm, Cconnm)

   200 IF (resp/=3) GOTO 100

END SUBROUTINE wsgout


SUBROUTINE mltbas(Messfl, Sclu, Sgrp, Mxbasn, Mxwdm, Nbasin, Basnam, Basdes, Nwdm, Nbwdm, Wdname, &
      & Wdid, Bwdmnm, Bwdid, Bucipa, Lwdm, Lwdnam, Lwdid, Ucipth, Bascur)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxbasn
   INTEGER, INTENT(IN) :: Mxwdm
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Sgrp
   INTEGER :: Nbasin
   CHARACTER(8), DIMENSION(Mxbasn) :: Basnam
   CHARACTER(64), DIMENSION(Mxbasn) :: Basdes
   INTEGER, INTENT(IN) :: Nwdm
   INTEGER, INTENT(IN), DIMENSION(Mxbasn) :: Nbwdm
   CHARACTER(64), INTENT(IN), DIMENSION(Mxwdm) :: Wdname
   CHARACTER(4), INTENT(IN), DIMENSION(Mxwdm) :: Wdid
   CHARACTER(64), INTENT(IN), DIMENSION(Mxbasn, Mxwdm) :: Bwdmnm
   CHARACTER(4), INTENT(IN), DIMENSION(Mxbasn, Mxwdm) :: Bwdid
   CHARACTER(64), INTENT(IN), DIMENSION(Mxbasn) :: Bucipa
   INTEGER, INTENT(OUT) :: Lwdm
   CHARACTER(64), INTENT(OUT), DIMENSION(Mxwdm) :: Lwdnam
   CHARACTER(4), INTENT(OUT), DIMENSION(Mxwdm) :: Lwdid
   CHARACTER(64), INTENT(OUT) :: Ucipth
   INTEGER, INTENT(INOUT) :: Bascur
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(63, 5) :: basops
   INTEGER :: i, i52, i8, iret
   EXTERNAL cvarar, qresp, qrspin, zgtret
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Do menu for multiple basins.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     SGRP   - group number on message file
   !     MXBASN - maximum number of basins
   !     MXWDM  - maximum number of wdm files
   !     NBASIN - number of basins
   !     BASNAM - basin names
   !     BASDES - basin decriptions
   !     NWDM   - number of wdm files (global)
   !     NBWDM  - number of wdm files for each basin
   !     WDNAME - wdm file names (global)
   !     WDID   - wdm file ids (global)
   !     BWDMNM - wdm file names for each basin
   !     BWDID  - wdm file ids for each basin
   !     LWDM   - number of wdm files available
   !     LWDNAM - names of each available wdm file
   !     LWDID  - ids of each available wdm file
   !     BUCIPA - path to each basin's uci files
   !     UCIPTH - path to uci files for this basin
   !     BASCUR - current basin number

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i8 = 8
   i52 = 52

   IF (Nbasin > 1) THEN
      !       do menu to choose which basin to make active
      !       build basin option character strings
      DO i = 1, Nbasin
         CALL cvarar(i8, Basnam(i), i8, basops(1, i))
         basops(9, i) = " "
         basops(10, i) = "-"
         basops(11, i) = " "
         CALL cvarar(i52, Basdes(i), i52, basops(12, i))
      END DO
      i = 63
      CALL qrspin(Nbasin, i, basops)
      CALL qresp(Messfl, Sclu, Sgrp, Bascur)
      CALL zgtret(iret)
   ELSE
      !       only one basin available
      Bascur = 1
      iret = 1
   END IF

   IF (iret == 1) THEN
      !       update wdm file variables to include basin specific files
      Lwdm = Nwdm + Nbwdm(Bascur)
      DO i = 1, Nwdm
         Lwdnam(i) = Wdname(i)
         Lwdid(i) = Wdid(i)
      END DO
      IF (Nbwdm(Bascur) > 0) THEN
         DO i = 1, Nbwdm(Bascur)
            IF (Nwdm + i <= Mxwdm) THEN
               Lwdnam(Nwdm + i) = Bwdmnm(Bascur, i)
               Lwdid(Nwdm + i) = Bwdid(Bascur, i)
            END IF
         END DO
      END IF
      Ucipth = Bucipa(Bascur)
   END IF

END SUBROUTINE mltbas


SUBROUTINE wdmset(Messfl, Sclu, Sgrp, Mxintv, Mxwdm, Lwdm, Lwdnam, Lwdid, Wdmsfl, Wdmerr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxwdm
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Sgrp
   INTEGER :: Mxintv
   INTEGER :: Lwdm
   CHARACTER(64), DIMENSION(Mxwdm) :: Lwdnam
   CHARACTER(4), DIMENSION(Mxwdm) :: Lwdid
   INTEGER :: Wdmsfl
   INTEGER, INTENT(OUT) :: Wdmerr
   !
   ! Local variable declarations
   !
   CHARACTER(8) :: gloid
   INTEGER :: i, i1, i4, ilen, ipos, retcod
   LOGICAL :: iopen
   INTEGER, DIMENSION(5) :: ival
   CHARACTER(1), DIMENSION(20) :: strin1
   EXTERNAL cvarar, getfun, gstglv, prntxi, wch2ud, wdbopn, wdflcl, widadd
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Set wdm files for scenario generator including global names.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     SGRP   - group number for message
   !     MXINTV - interval of data set numbers on each wdm file
   !     MXWDM  - maximum number of wdm files
   !     LWDM   - number of wdm files available
   !     LWDNAM - names of each available wdm file
   !     LWDID  - ids of each available wdm file
   !     WDMSFL - wdm file unit number, returned as zero if more than one
   !     WDMERR - wdm opening error code

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1
   i4 = 4

   Wdmerr = 0
   DO i = 1, Lwdm
      !       close any file that is already open
      INQUIRE(FILE=Lwdnam(i), OPENED=iopen)
      IF (iopen) THEN
         !         close this wdm file
         CALL wch2ud(Lwdid(i), Wdmsfl)
         CALL wdflcl(Wdmsfl, retcod)
      END IF
   END DO
   DO i = 1, Lwdm
      !       open all files with attributes and data
      CALL getfun(i1, Wdmsfl)
      CALL wdbopn(Wdmsfl, Lwdnam(i), i1, retcod)
      IF (retcod/=0) THEN
         CALL prntxi(Messfl, Sclu, Sgrp, retcod)
         WRITE(99, *) "Error opening WDM data file.", retcod
         WRITE(99, *) "  name: ", Lwdnam(i)
         Wdmerr = 1
      END IF
      !       send this unit number, spacing interval and wdm file id to common
      CALL widadd(Wdmsfl, Mxintv, Lwdid(i))
      !       prepare global variable arrays
      ipos = ((i - 1) * 4) + 1
      CALL cvarar(i4, Lwdid(i), i4, strin1(ipos))
      ival(i) = 0
   END DO
   !     set global variable for wdm file ids
   gloid = "WDID    "
   ilen = 4 * Mxwdm
   CALL gstglv(gloid, i4, ilen, strin1, Lwdm, ival)
   !       multiple wdm files in use, set unit number to zero
   IF (Lwdm > 1) Wdmsfl = 0

END SUBROUTINE wdmset


SUBROUTINE drscan(Wdmsfl, Mxloc, Mxline, Nanal, Adsn, Ucipth, Dostus, Nloc, Lat, Lng, Lcid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Mxloc
   INTEGER, INTENT(IN) :: Mxline
   INTEGER :: Wdmsfl
   INTEGER, INTENT(IN) :: Nanal
   INTEGER, DIMENSION(Mxline) :: Adsn
   CHARACTER(64) :: Ucipth
   INTEGER :: Dostus
   INTEGER :: Nloc
   REAL, DIMENSION(Mxloc) :: Lat
   REAL, DIMENSION(Mxloc) :: Lng
   INTEGER, DIMENSION(Mxloc) :: Lcid
   !
   ! Local variable declarations
   !
   CHARACTER(8), DIMENSION(500) :: clocid
   INTEGER :: i, i0, i1
   CHARACTER(40), DIMENSION(500) :: lcname
   INTEGER, DIMENSION(500) :: mkstat
   EXTERNAL stacom, tsdrre, tsdsas, tsdsvl
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Scan time series directory.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMSFL - wdm file unit number
   !     MXLOC  - max number of map station locations
   !     NANAL  - number of selected analysis data sets
   !     ADSN   - arruy of selected data sets
   !     NLOC   - number of locations
   !     LAT    - latitude of each location
   !     LNG    - longitude of each location
   !     LCID   - integer id for each location
   !     UCIPTH - path to uci files
   !     DOSTUS - do status bar flag

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   !     fill timeseries directory common block (dont worry about dates)
   CALL tsdrre(Wdmsfl, i0, Dostus)
   !     activate saved data sets
   IF (Nanal > 0) THEN
      !       have some active
      DO i = 1, Nanal
         CALL tsdsas(Adsn(i), i1)
      END DO
   END IF
   !     put valid scen, location, and constit names in global valid
   !     and return number of locations, lat/lngs, station names for map
   CALL tsdsvl(Wdmsfl, Mxloc, Dostus, Ucipth, Nloc, Lat, Lng, mkstat, Lcid, lcname, clocid)
   !     put location info into common for mapping
   CALL stacom(Nloc, lcname, clocid)

END SUBROUTINE drscan


SUBROUTINE anaset(Mxline, Nanal, Adsn, Tu, Ts, Sdate, Edate, Cscenm, Crchnm, Cconnm, Grpmax)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxline
   INTEGER :: Nanal
   INTEGER, DIMENSION(Mxline) :: Adsn
   INTEGER :: Tu
   INTEGER :: Ts
   INTEGER, DIMENSION(6) :: Sdate
   INTEGER, DIMENSION(6) :: Edate
   CHARACTER(8), DIMENSION(Mxline) :: Cscenm
   CHARACTER(8), DIMENSION(Mxline) :: Crchnm
   CHARACTER(8), DIMENSION(Mxline) :: Cconnm
   INTEGER :: Grpmax
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(6) :: dedate, dsdate
   INTEGER :: dflag, dts, dtu, tcdcmp, tstepf
   EXTERNAL ckdate, cmptim, sgtsut
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Set up analysis getting needed info from selected data sets.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MXLINE - max number of analysis sets
   !     NANAL  - number of analysis sets
   !     ADSN   - array of analysis sets
   !     TU     - time units for analysis
   !     TS     - time step for analysis
   !     SDATE  - starting date
   !     EDATE  - ending date
   !     CSCENM - scenario names for each analysis set
   !     CRCHNM - location names for each analysis set
   !     CCONNM - constituent names for each analysis set
   !     GRPMAX - Max group size

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (Nanal > 0) THEN
      !       set up analysis
      !       get info about selected datasets
      CALL sgtsut(Nanal, Adsn, Cscenm, Crchnm, Cconnm, dtu, dts, dsdate, dedate, Grpmax)
      !       check time step, time units, start/end dates versus user prefs.
      CALL cmptim(dtu, dts, Tu, Ts, tstepf, tcdcmp)
      IF (tcdcmp == 2) THEN
         !         user pref. time step too small for data, use default
         Ts = dts
         Tu = dtu
      END IF
      CALL ckdate(dsdate, Sdate, dflag)
      IF (dflag == 1) THEN
         !         user pref. starting date too early, use default
         Sdate(1) = dsdate(1)
         Sdate(2) = dsdate(2)
         Sdate(3) = dsdate(3)
         Sdate(4) = dsdate(4)
         Sdate(5) = dsdate(5)
         Sdate(6) = dsdate(6)
      END IF
      CALL ckdate(dedate, Edate, dflag)
      IF (dflag == -1) THEN
         !         user pref. ending date too late, use default
         Edate(1) = dedate(1)
         Edate(2) = dedate(2)
         Edate(3) = dedate(3)
         Edate(4) = dedate(4)
         Edate(5) = dedate(5)
         Edate(6) = dedate(6)
      END IF
   END IF

END SUBROUTINE anaset


SUBROUTINE sgtsut(Ndsn, Dsn, Cscenm, Crchnm, Cconnm, Tu, Ts, Sdate, Edate, Grpmax)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MAXD = 10
   !
   ! Dummy argument declarations
   !
   INTEGER :: Ndsn
   INTEGER, DIMENSION(Ndsn) :: Dsn
   CHARACTER(8), DIMENSION(Ndsn) :: Cscenm
   CHARACTER(8), DIMENSION(Ndsn) :: Crchnm
   CHARACTER(8), DIMENSION(Ndsn) :: Cconnm
   INTEGER, INTENT(OUT) :: Tu
   INTEGER, INTENT(OUT) :: Ts
   INTEGER, DIMENSION(6) :: Sdate
   INTEGER, DIMENSION(6) :: Edate
   INTEGER, INTENT(INOUT) :: Grpmax
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(6, MAXD) :: edatim, sdatim
   INTEGER :: flg, grpsiz, i, j, mts, mtu, tcdcmp, tstepf
   INTEGER, DIMENSION(MAXD) :: lts, ltu
   EXTERNAL ckdate, cmptim, dlimit, tsdspc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     determine information about specified data sets

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NDSN   - Number of datasets to list
   !     DSN    - Dataset numbers containing data to list
   !     CSCENM - Name of scenario associated with DSN
   !     CRCHNM - Name of reach associated with DSN
   !     CCONNM - Name of constituent associated with DSN
   !     TU     - Default timeunits
   !     TS     - Default timestep
   !     SDATE  - Default start date
   !     EDATE  - Default end date
   !     GRPMAX - Max group size

   !     + + + PARAMETERS + + +
   !     maximum number of datasets

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   DO i = 1, MAXD
      edatim(6, i) = 0
      sdatim(6, i) = 0
   END DO

   Grpmax = 1
   DO i = 1, Ndsn
      !       get info about dataset
      CALL tsdspc(Dsn(i), Cscenm(i), Crchnm(i), Cconnm(i), ltu(i), lts(i), sdatim(1, i), &
            & edatim(1, i), grpsiz)
      !         new max group size
      IF (grpsiz > Grpmax) Grpmax = grpsiz
   END DO

   !     find smallest delta time
   mts = lts(1)
   mtu = ltu(1)
   IF (Ndsn > 1) THEN
      DO i = 2, Ndsn
         CALL cmptim(mtu, mts, ltu(i), lts(i), tstepf, tcdcmp)
         IF (tcdcmp == 2) THEN
            !           next timestep shorter, so change minimum
            mts = lts(i)
            mtu = ltu(i)
         END IF
      END DO
   END IF
   Tu = mtu
   Ts = mts

   !     find latest start date
   j = 2
   CALL dlimit(sdatim, Ndsn, j, Sdate)

   !     find earliest end date
   j = 1
   CALL dlimit(edatim, Ndsn, j, Edate)

   !     check start vs end date
   CALL ckdate(Sdate, Edate, flg)
   IF (flg == 1) THEN
      !       end date before start date, default to first dsn
      DO i = 1, 6
         Sdate(i) = sdatim(i, 1)
         Edate(i) = edatim(i, 1)
      END DO
   END IF

END SUBROUTINE sgtsut


SUBROUTINE wsgana(Messfl, Sclu, Mxline, Wdmsfl, Brsfg, Mapflg, Mxloc, Wdmpfl, Mxcov, Mxsen, Nanal, &
      & Adsn, Tu, Ts, Sdate, Edate, Inidur, Plntyp, Plclr, Ppatrn, Psymbl, Dtran, &
      & Pltdev, Arhlog, Nloc, Lcid, Lat, Lng, Locxfg, Mapcov, Cscenm, Crchnm, Cconnm)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Mxline
   INTEGER :: Mxloc
   INTEGER :: Mxcov
   INTEGER, INTENT(IN) :: Mxsen
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Wdmsfl
   INTEGER :: Brsfg
   INTEGER, INTENT(IN) :: Mapflg
   INTEGER :: Wdmpfl
   INTEGER :: Nanal
   INTEGER, DIMENSION(Mxline) :: Adsn
   INTEGER :: Tu
   INTEGER :: Ts
   INTEGER, DIMENSION(6) :: Sdate
   INTEGER, DIMENSION(6) :: Edate
   INTEGER :: Inidur
   INTEGER, DIMENSION(Mxsen) :: Plntyp
   INTEGER, DIMENSION(Mxsen) :: Plclr
   INTEGER, DIMENSION(Mxsen) :: Ppatrn
   INTEGER, DIMENSION(Mxsen) :: Psymbl
   INTEGER :: Dtran
   INTEGER :: Pltdev
   INTEGER, DIMENSION(2) :: Arhlog
   INTEGER :: Nloc
   INTEGER, DIMENSION(Mxloc) :: Lcid
   REAL, DIMENSION(Mxloc) :: Lat
   REAL, DIMENSION(Mxloc) :: Lng
   INTEGER :: Locxfg
   INTEGER, DIMENSION(Mxcov) :: Mapcov
   CHARACTER(8), DIMENSION(Mxline) :: Cscenm
   CHARACTER(8), DIMENSION(Mxline) :: Crchnm
   CHARACTER(8), DIMENSION(Mxline) :: Cconnm
   !
   ! Local variable declarations
   !
   INTEGER :: grpmax, i0, i1, im1, resp, sgrp
   CHARACTER(8), DIMENSION(1) :: pthnam
   EXTERNAL anaset, durani, gtadsn, prntxt, prwmap, qresp, seldsn, sgfreq, sgplot, sspeci, tscmpr, &
         & wsgout
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     do analysis menu

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - screen cluster number
   !     WDMPFL - map boundary file unit number
   !     MXSEN  - Maximum number of scenarios
   !     MXLOC  - Maximum number of locations
   !     MXLINE - maximum lines on plot
   !     BRSFG  - browse flag: 1-go to browse screen from map click
   !     MXCOV  - Maximum coverages on map
   !     NLOC   - number of active locations
   !     LCID   - location ids
   !     LAT    - latitude of each location
   !     LNG    - longitude of each location
   !     TU     - time units (1-sec, 2-min, 3-hour, 4-day....)
   !     TS     - time step
   !     ARHLOG - type of axis - 1- arith, 2-log
   !     PLCLR  - line colors for each line
   !     PLNTYP - line types for each line
   !     PPATRN - fill pattern for plots
   !     PSYMBL - symbol type for each line
   !     SDATE  - start of plot (yr,mo,dy,hr,mn,sec)
   !     EDATE  - end of plot (yr,mo,dy,hr,mn,sec)
   !     MAPCOV - color for each map coverage
   !     NANAL  - number of selected data sets
   !     ADSN   - array of selected data set numbers
   !     WDMSFL - wdm file unit number

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   im1 = -1
   !     set up analysis getting needed info from selected data sets
   CALL anaset(Mxline, Nanal, Adsn, Tu, Ts, Sdate, Edate, Cscenm, Crchnm, Cconnm, grpmax)

   !       display analysis option menu
   100 sgrp = 30
   CALL qresp(Messfl, Sclu, sgrp, resp)
   SELECT CASE (resp)
   CASE (1)
   CASE (2)

      !         duration
      IF (Nanal > 0) THEN
         !           analysis items specified, ok to do duranl
         CALL durani(Messfl, Wdmsfl, Cscenm(1), Crchnm(1), Cconnm(1), Inidur, Nanal, Mxline, Adsn)
      ELSE
         !           tell user no analysis specified yet
         sgrp = 92
         CALL prntxt(Messfl, Sclu, sgrp)
      END IF
      GOTO 200
   CASE (3)

      !         output
      IF (Nanal > 0) THEN
         !           analysis items specified, ok to do output
         CALL wsgout(Messfl, Sclu, Wdmsfl, Nanal, Adsn, Cscenm, Crchnm, Cconnm)
      ELSE
         !           tell user no analysis specified yet
         sgrp = 91
         CALL prntxt(Messfl, Sclu, sgrp)
      END IF
      GOTO 200
   CASE (4)

      !         compare two time series
      IF (Nanal > 0) THEN
         !           analysis items specified, ok to compare
         pthnam(1) = "A"
         CALL tscmpr(Messfl, Wdmsfl, i1, i0, pthnam, Nanal, Mxline, Adsn)
      ELSE
         !           tell user no analysis specified yet
         sgrp = 93
         CALL prntxt(Messfl, Sclu, sgrp)
      END IF
      GOTO 200
   CASE (5)

      !         frequency
      IF (Nanal > 0) THEN
         !           analysis items specified, ok to do frequency analysis
         CALL sgfreq(Messfl, Wdmsfl, Nanal, Adsn, i1, Cscenm, Crchnm, Cconnm)
      ELSE
         !           tell user no analysis specified yet
         sgrp = 94
         CALL prntxt(Messfl, Sclu, sgrp)
      END IF
      GOTO 200
   CASE (6)

      !         map
      IF (Mapflg == 1) THEN
         !           map data exists, do map
         pthnam(1) = "A"
         CALL prwmap(Messfl, Mxloc, im1, Wdmpfl, Mxcov, pthnam(1), Brsfg, Nloc, Lcid, Lat, Lng, &
               & Locxfg, Mapcov)
      ELSE
         !           no boundaries to map
         sgrp = 9
         CALL prntxt(Messfl, Sclu, sgrp)
         resp = 2
      END IF
      !         get active and selected datasets
      CALL gtadsn(Mxline, Nanal, Adsn)
      !         set up analysis getting needed info from selected data sets
      CALL anaset(Mxline, Nanal, Adsn, Tu, Ts, Sdate, Edate, Cscenm, Crchnm, Cconnm, grpmax)
      GOTO 200
   CASE (7)

      !         pick scenario, location, constituent data sets
      Locxfg = 1
      pthnam(1) = "A"
      CALL sspeci(Messfl, pthnam)
      !         get active and selected datasets
      CALL gtadsn(Mxline, Nanal, Adsn)
      !         set up analysis getting needed info from selected data sets
      CALL anaset(Mxline, Nanal, Adsn, Tu, Ts, Sdate, Edate, Cscenm, Crchnm, Cconnm, grpmax)
      GOTO 200
   CASE (8)

      !         select data sets for analysis by number
      CALL seldsn(Messfl, Sclu, Mxline, Nanal, Adsn)
      !         set up analysis getting needed info from selected data sets
      CALL anaset(Mxline, Nanal, Adsn, Tu, Ts, Sdate, Edate, Cscenm, Crchnm, Cconnm, grpmax)

      !         done, return one level up
      GOTO 200
   CASE (9)
      GOTO 200
   END SELECT

   !         graph selected stations timeseries data
   IF (Nanal > 0) THEN
      !           analysis has been specified, okay to graph
      CALL sgplot(Messfl, Wdmsfl, Nanal, Adsn, Cscenm, Crchnm, Cconnm, grpmax, Plntyp, Plclr, &
            & Ppatrn, Psymbl, Tu, Ts, Sdate, Edate, Dtran, Pltdev, Arhlog)
   ELSE
      !           tell user no analysis specified yet
      sgrp = 90
      CALL prntxt(Messfl, Sclu, sgrp)
   END IF

   200 IF (resp <= 8) GOTO 100

END SUBROUTINE wsgana


SUBROUTINE dobann(Messfl, Sclu, Headnm, Numhed, Initfg, Flgchr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(78), DIMENSION(3) :: Headnm
   INTEGER, INTENT(IN) :: Numhed
   INTEGER :: Initfg
   CHARACTER(1), INTENT(IN) :: Flgchr
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(1) :: clen
   CHARACTER(1), DIMENSION(78) :: cval1
   INTEGER :: i1, i78, im1, lincnt, sgrp
   EXTERNAL cvarar, pmxcnw, pmxtxa
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     do usgs banner

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - screen cluster number
   !     HEADNM - header text
   !     NUMHED - number of headers needed
   !     INITFG - flag indicating if screen needs to be initialized
   !     FLGCHR - flag character for special situations

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1
   im1 = -1
   i78 = 78
   IF (Flgchr == " " .OR. Flgchr == "a") THEN
      !       send first line of header (hard coded version) to screen
      IF (Flgchr == " ") THEN
         !         normal usgs banner needed
         IF (Initfg == -1) THEN
            !           need different groups to handle spacing differently
            sgrp = 15
         ELSE
            sgrp = 2
         END IF
      ELSE IF (Flgchr == "a") THEN
         !         aqua terra banner needed
         IF (Initfg == -1) THEN
            !           need different groups to handle spacing differently
            sgrp = 61
         ELSE
            sgrp = 60
         END IF
      END IF
      CALL pmxcnw(Messfl, Sclu, sgrp, i1, Initfg, im1, lincnt)
      !       send second line of header to screen
      IF (Initfg == -1) THEN
         !         need different groups to handle spacing differently
         sgrp = 16
      ELSE
         sgrp = 3
      END IF
      CALL cvarar(i78, Headnm(1), i78, cval1)
      clen(1) = 78
      CALL pmxtxa(Messfl, Sclu, sgrp, i1, im1, im1, i1, clen, cval1)
      IF (Numhed == 2) THEN
         !         send third line of header to screen
         CALL cvarar(i78, Headnm(2), i78, cval1)
         clen(1) = 78
         CALL pmxtxa(Messfl, Sclu, sgrp, i1, im1, im1, i1, clen, cval1)
      END IF
   ELSE IF (Flgchr == "c") THEN
      !       custom header
      IF (Initfg == -1) THEN
         !         need different groups to handle spacing differently
         sgrp = 16
      ELSE
         sgrp = 3
      END IF
      CALL cvarar(i78, Headnm(1), i78, cval1)
      clen(1) = 78
      CALL pmxtxa(Messfl, Sclu, sgrp, i1, Initfg, im1, i1, clen, cval1)
      IF (Numhed > 1) THEN
         !         send second line of header to screen
         CALL cvarar(i78, Headnm(2), i78, cval1)
         clen(1) = 78
         CALL pmxtxa(Messfl, Sclu, sgrp, i1, im1, im1, i1, clen, cval1)
      END IF
      IF (Numhed > 2) THEN
         !         send third line of header to screen
         CALL cvarar(i78, Headnm(3), i78, cval1)
         clen(1) = 78
         CALL pmxtxa(Messfl, Sclu, sgrp, i1, im1, im1, i1, clen, cval1)
      END IF
   END IF

END SUBROUTINE dobann


SUBROUTINE seldsn(Messfl, Sclu, Mxline, Nanal, Adsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Mxline
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Nanal
   INTEGER, DIMENSION(Mxline) :: Adsn
   !
   ! Local variable declarations
   !
   INTEGER :: chgfg, exflg, i, i0, i1, i4, iret, sgrp
   INTEGER, DIMENSION(10) :: ldsn, sdsn
   EXTERNAL copyi, gtadsn, pmxtxi, q1edit, q1init, qgeti, qseti, tsdsas, tsdsex, zipi, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     do screen to select data sets by number

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - screen cluster number
   !     MXLINE - max number of data sets
   !     NANAL  - number of data sets for analysis
   !     ADSN   - array of data set numbers for analysis

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i4 = 4

   !     initialize local array of data sets
   CALL zipi(Mxline, i0, ldsn)

   !     make previous available
   i = 4
   CALL zstcma(i, i1)

   sgrp = 40
   CALL q1init(Messfl, Sclu, sgrp)

   IF (Nanal > 0) THEN
      !       have some selected data sets, put in buffer
      DO i = 1, Nanal
         ldsn(i) = Adsn(i)
      END DO
   END IF
   !     save copy of dsn array
   CALL copyi(Mxline, ldsn, sdsn)

   CALL qseti(Mxline, ldsn)

   CALL q1edit(iret)
   IF (iret/=2) THEN
      !       user wants to continue
      CALL qgeti(Mxline, ldsn)
      !       check to see if user changed anything
      chgfg = 0
      DO i = 1, Mxline
         IF (ldsn(i)/=sdsn(i)) THEN
            !           user changed this
            chgfg = 1
            !           unselect the old dsn
            CALL tsdsas(sdsn(i), i0)
            IF (ldsn(i) > 0) THEN
               !             see if this data set exists
               CALL tsdsex(ldsn(i), exflg)
               IF (exflg > 0) THEN
                  !               select this new dsn
                  CALL tsdsas(ldsn(i), i1)
               ELSE
                  !               cant select this data set, give message
                  !               make previous unavailable
                  CALL zstcma(i4, i0)
                  sgrp = 41
                  CALL pmxtxi(Messfl, Sclu, sgrp, Mxline, i1, i0, i1, ldsn(i))
                  !               make previous available
                  CALL zstcma(i4, i1)
               END IF
            END IF
         END IF
      END DO

      !         return active and selected datasets in case list changed
      IF (chgfg == 1) CALL gtadsn(Mxline, Nanal, Adsn)
   END IF

   !     make previous unavailable
   i = 4
   CALL zstcma(i, i0)

END SUBROUTINE seldsn

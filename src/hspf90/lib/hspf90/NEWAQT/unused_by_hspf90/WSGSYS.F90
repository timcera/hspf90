!

SUBROUTINE wsgsys(Messfl, Fname, Mxsen, Mxloc, Mxline, Mxcov, Mxwdm, Mxbasn, Nwdm, Wdname, Wdid, &
      & Modlid, Arhlog, Plclr, Plntyp, Ppatrn, Psymbl, Mapcov, Nselec, Seldsn, Mxintv, &
      & Uedfg, Brsfg, Nbasin, Nbwdm, Bwdid, Basnam, Basdes, Bucipa, Bwdmnm, Lwdm, &
      & Lwdnam, Lwdid, Ucipth, Bascur, Wdmsfl, Nloc, Lat, Lng, Lcid, Tu, Sdate, Edate, &
      & Sactiv, Unsave, Jstsav)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxsen
   INTEGER, INTENT(IN) :: Mxloc
   INTEGER, INTENT(IN) :: Mxline
   INTEGER, INTENT(IN) :: Mxcov
   INTEGER, INTENT(IN) :: Mxwdm
   INTEGER, INTENT(IN) :: Mxbasn
   INTEGER, INTENT(IN) :: Messfl
   CHARACTER(64), INTENT(INOUT) :: Fname
   INTEGER, INTENT(INOUT) :: Nwdm
   CHARACTER(64), INTENT(INOUT), DIMENSION(Mxwdm) :: Wdname
   CHARACTER(4), INTENT(INOUT), DIMENSION(Mxwdm) :: Wdid
   INTEGER, INTENT(IN) :: Modlid
   INTEGER, INTENT(INOUT), DIMENSION(2) :: Arhlog
   INTEGER, INTENT(INOUT), DIMENSION(Mxsen) :: Plclr
   INTEGER, INTENT(INOUT), DIMENSION(Mxsen) :: Plntyp
   INTEGER, INTENT(INOUT), DIMENSION(Mxsen) :: Ppatrn
   INTEGER, INTENT(INOUT), DIMENSION(Mxsen) :: Psymbl
   INTEGER, INTENT(INOUT), DIMENSION(Mxcov) :: Mapcov
   INTEGER, INTENT(INOUT) :: Nselec
   INTEGER, INTENT(INOUT), DIMENSION(Mxline) :: Seldsn
   INTEGER, INTENT(IN) :: Mxintv
   INTEGER, INTENT(IN) :: Uedfg
   INTEGER, INTENT(IN) :: Brsfg
   INTEGER, INTENT(INOUT) :: Nbasin
   INTEGER, INTENT(INOUT), DIMENSION(Mxbasn) :: Nbwdm
   CHARACTER(4), INTENT(INOUT), DIMENSION(Mxbasn, Mxwdm) :: Bwdid
   CHARACTER(8), INTENT(INOUT), DIMENSION(Mxwdm) :: Basnam
   CHARACTER(64), INTENT(INOUT), DIMENSION(Mxbasn) :: Basdes
   CHARACTER(64), INTENT(INOUT), DIMENSION(Mxbasn) :: Bucipa
   CHARACTER(64), INTENT(INOUT), DIMENSION(Mxbasn, Mxwdm) :: Bwdmnm
   INTEGER, INTENT(INOUT) :: Lwdm
   CHARACTER(64), INTENT(INOUT), DIMENSION(Mxwdm) :: Lwdnam
   CHARACTER(4), INTENT(INOUT), DIMENSION(Mxwdm) :: Lwdid
   CHARACTER(64), INTENT(INOUT) :: Ucipth
   INTEGER, INTENT(INOUT) :: Bascur
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(INOUT) :: Nloc
   REAL, INTENT(INOUT), DIMENSION(Mxloc) :: Lat
   REAL, INTENT(INOUT), DIMENSION(Mxloc) :: Lng
   INTEGER, INTENT(INOUT), DIMENSION(Mxloc) :: Lcid
   INTEGER, INTENT(IN) :: Tu
   INTEGER, INTENT(INOUT), DIMENSION(6) :: Sdate
   INTEGER, INTENT(INOUT), DIMENSION(6) :: Edate
   INTEGER, INTENT(INOUT) :: Sactiv
   INTEGER, INTENT(INOUT) :: Unsave
   INTEGER, INTENT(INOUT) :: Jstsav
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(1) :: filun
   INTEGER :: i, i0, i1, iret, resp, sclu, sgrp
   CHARACTER(8), DIMENSION(1) :: pthnam
   CHARACTER(64), DIMENSION(1) :: tfname
   EXTERNAL q1edit, q1init, qgetf, qresp, qsetfn, sbasin, sgdate, wstwr, wswloc, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     modify system specifications

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     MESSFL - message file containing screen definitions
   !     FNAME  - Status file name
   !     MXSEN  - Maximum number of scenarios
   !     MXLOC  - Maximum number of locations
   !     MXLINE - maximum lines on plot
   !     MXCOV  - Maximum coverages on map
   !     MXWDM  - Maximum number of wdm files
   !     MXINTV - maximum number of data sets in each wdm file
   !     NLOC   - number of active locations
   !     LCID   - location ids
   !     LAT    - latitude of each location
   !     LNG    - longitude of each location
   !     WDNAME - Name of each wdm data file
   !     NWDM   - number of wdm data files
   !     WDID   - id of each wdm data file
   !     MODLID - Model ID code - 0:HSPF, 2:DAFLOW
   !     TU     - time units (1-sec, 2-min, 3-hour, 4-day....)
   !     ARHLOG - type of axis - 1- arith, 2-log
   !     UEDFG  - user allowed to edit UCI file flag
   !     BRSFG  - browse flag: 1-go to browse screen from map click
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
   !     LWDM   - number of wdm files available
   !     LWDNAM - names of each available wdm file
   !     LWDID  - ids of each available wdm file
   !     UCIPTH - path to uci files for this basin
   !     BASCUR - current basin number
   !     WDMSFL - wdm file unit number
   !     SACTIV - scenario active flag
   !     UNSAVE - unsaved scenario flag
   !     JSTSAV - just saved this scenario flag

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   sclu = 64
   i0 = 0
   i1 = 1

   !       display option menu
   100 sgrp = 1
   CALL qresp(Messfl, sclu, sgrp, resp)
   SELECT CASE (resp)
   CASE (1)
   CASE (2)

      !         window locations
      pthnam(1) = "C"
      CALL wswloc(Messfl, pthnam)
      GOTO 200
   CASE (3)

      !         save state of system
      !         make previous available
      i = 4
      CALL zstcma(i, i1)
      sgrp = 70
      CALL q1init(Messfl, sclu, sgrp)
      tfname(1) = Fname
      CALL qsetfn(i1, tfname)
      !         ask user to enter file name
      CALL q1edit(iret)
      IF (iret/=2) THEN
         !           go ahead and write file
         CALL qgetf(i1, filun)
         INQUIRE(UNIT = filun(1), NAME=tfname(1))
         CLOSE(UNIT = filun(1))
         CALL wstwr(tfname(1), Mxsen, Mxline, Mxcov, Mxwdm, Mxbasn, Nwdm, Wdname, Wdid, Modlid, &
               & Uedfg, Brsfg, Tu, Arhlog, Plclr, Plntyp, Ppatrn, Psymbl, Sdate, Edate, Mapcov, &
               & Nselec, Seldsn, Nbasin, Nbwdm, Bwdid, Basnam, Basdes, Bucipa, Bwdmnm)
      END IF
      !         make previous unavailable
      i = 4
      CALL zstcma(i, i0)
      GOTO 200
   CASE (4)

      !         change basins or basin specifications
      CALL sbasin(Messfl, sclu, Mxbasn, Mxwdm, Nwdm, Wdname, Wdid, Mxintv, Mxloc, Mxline, Nselec, &
            & Seldsn, Nbasin, Nbwdm, Bwdid, Basnam, Basdes, Bucipa, Bwdmnm, Lwdm, Lwdnam, &
            & Lwdid, Ucipth, Bascur, Wdmsfl, Nloc, Lat, Lng, Lcid, Sactiv, Unsave, Jstsav)
      GOTO 200
   CASE (5)
      GOTO 200
   END SELECT

   !         date sets
   pthnam(1) = "C"
   CALL sgdate(Messfl, sclu, pthnam)

   200 IF (resp <= 4) GOTO 100

END SUBROUTINE wsgsys


SUBROUTINE sgdate(Messfl, Sclu, Pthnam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXDAT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(8), DIMENSION(1) :: Pthnam
   !
   ! Local variable declarations
   !
   INTEGER :: act, activ, dtag, dtid, dtts, dttu, i, i0, i1, i11, i15, i3, i4, i7, i8, id, iret, &
         & j, lpth, ndate, resp, retflg, sgrp
   CHARACTER(1) :: blnk
   CHARACTER(8) :: cdsid
   INTEGER, DIMENSION(7, MXDATE) :: cval
   INTEGER, DIMENSION(4) :: cval1
   INTEGER, DIMENSION(6) :: edate, sdate
   INTEGER, DIMENSION(11, MXDATE) :: ival
   INTEGER, DIMENSION(15) :: ival1
   INTEGER, DIMENSION(2) :: sedate, ssdate
   CHARACTER(1), DIMENSION(8, MXDATE) :: tbuff
   CHARACTER(1), DIMENSION(8) :: tbuff1
   CHARACTER(48) :: wndnam
   INTEGER, EXTERNAL :: zlntxt
   EXTERNAL carvar, cvarar, dtadd, dtcnt, dtdel, dtget, dtput, dtseta, dtseti, pmxtxi, prntxt, &
         & q1edit, q1init, q2edit, q2gtco, q2init, q2sctf, q2seti, q2stco, qgetco, qgeti, qgtctf, &
         & qsetco, qseti, qstctf, zipc, zipi, zstcma, zwnset, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     specify date sets

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - screen cluster
   !     PTHNAM - character string of path of options selected to get here

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1
   i3 = 3
   i0 = 0
   i7 = 7
   i8 = 8
   i11 = 11
   i15 = 15
   i4 = 4
   blnk = " "

   !     make previous available
   i = 4
   CALL zstcma(i, i1)

   !     set prefix to window names
   CALL zwnsop(i1, Pthnam(1))
   !     length of path name
   lpth = zlntxt(Pthnam(1))

   !       assume wont need to return to this screen
   100 retflg = 0
   !       get number of date sets
   CALL dtcnt(ndate)
   !       clear screen buffer arrays
   CALL zipi(7 * ndate, i0, cval)
   CALL zipc(8 * ndate, blnk, tbuff)
   DO i = 1, ndate
      !         fill in screen for each set
      CALL dtget(i, act, cdsid, sdate, edate, ssdate, sedate, dttu, dtts, dtag)
      cval(1, i) = 1
      cval(2, i) = 1
      IF (act == 0) THEN
         !           not active, set to inactive
         cval(3, i) = 1
      ELSE
         !           active, set that way
         cval(3, i) = 2
         activ = i
      END IF
      cval(4, i) = 0
      IF (ssdate(1) == 1 .AND. ssdate(2) == 1 .AND. sedate(1) == 12 .AND. sedate(2) == 31) THEN
         !           no seasons specified
         cval(5, i) = 1
      ELSE
         !           seasons specified
         cval(5, i) = 2
      END IF
      cval(6, i) = dttu
      cval(7, i) = dtag + 1
      ival(1, i) = sdate(1)
      ival(2, i) = sdate(2)
      ival(3, i) = sdate(3)
      ival(4, i) = sdate(4)
      ival(5, i) = sdate(5)
      ival(6, i) = edate(1)
      ival(7, i) = edate(2)
      ival(8, i) = edate(3)
      ival(9, i) = edate(4)
      ival(10, i) = edate(5)
      ival(11, i) = dtts
      CALL cvarar(i8, cdsid, i8, tbuff(1, i))
   END DO
   IF (lpth > 0) THEN
      !         path name available
      wndnam = "Dates (" // Pthnam(1)(1:lpth) // "D)"
   ELSE
      !         no pathname
      wndnam = "Dates (D)"
   END IF
   CALL zwnset(wndnam)
   sgrp = 2
   CALL q2init(Messfl, Sclu, sgrp)
   CALL q2seti(i11, ndate, ival)
   CALL q2stco(i7, ndate, cval)
   CALL q2sctf(i4, i8, ndate, tbuff)
   CALL q2edit(ndate, iret)
   IF (iret == 1) THEN
      !         accept
      CALL q2gtco(i7, ndate, cval)
      dtid = ndate
      i = 1
      Loop_1_1: DO
         !           check each date set for action desired, active/inactive
         CALL dtget(i, act, cdsid, sdate, edate, ssdate, sedate, dttu, dtts, dtag)
         IF (cval(1, i) == 2) THEN
            !             this date set is active, set it that way
            act = 1
            retflg = 1
            !             deactivate current active date set
            CALL dtseti(activ)
            activ = i
         END IF
         !           put date set specs back to common
         CALL dtput(i, act, cdsid, sdate, edate, ssdate, sedate, dttu, dtts, dtag)
         IF (cval(1, i) == 3) THEN
            !             modify this date set
            retflg = 1
            sgrp = 23
            IF (lpth > 0) THEN
               !               path name available
               wndnam = "Modify (" // Pthnam(1)(1:lpth) // "DM)"
            ELSE
               !               no pathname
               wndnam = "Modify (DM)"
            END IF
            CALL zwnset(wndnam)
            CALL q1init(Messfl, Sclu, sgrp)
            ival1(1) = sdate(1)
            ival1(2) = sdate(2)
            ival1(3) = sdate(3)
            ival1(4) = sdate(4)
            ival1(5) = sdate(5)
            ival1(6) = ssdate(1)
            ival1(7) = ssdate(2)
            ival1(8) = edate(1)
            ival1(9) = edate(2)
            ival1(10) = edate(3)
            ival1(11) = edate(4)
            ival1(12) = edate(5)
            ival1(13) = sedate(1)
            ival1(14) = sedate(2)
            ival1(15) = dtts
            CALL qseti(i15, ival1)
            cval1(2) = dttu
            cval1(3) = dtag + 1
            CALL qsetco(i3, cval1)
            CALL cvarar(i8, cdsid, i8, tbuff1(1))
            CALL qstctf(i1, i8, tbuff1)
            !             edit values
            CALL q1edit(resp)
            IF (resp == 1) THEN
               !               user wants to continue
               CALL qgeti(i15, ival1)
               sdate(1) = ival1(1)
               sdate(2) = ival1(2)
               sdate(3) = ival1(3)
               sdate(4) = ival1(4)
               sdate(5) = ival1(5)
               sdate(6) = 0
               ssdate(1) = ival1(6)
               ssdate(2) = ival1(7)
               edate(1) = ival1(8)
               edate(2) = ival1(9)
               edate(3) = ival1(10)
               edate(4) = ival1(11)
               edate(5) = ival1(12)
               edate(6) = 0
               sedate(1) = ival1(13)
               sedate(2) = ival1(14)
               dtts = ival1(15)
               CALL qgetco(i3, cval1)
               dttu = cval1(2)
               dtag = cval1(3) - 1
               CALL qgtctf(i1, i8, tbuff1)
               CALL carvar(i8, tbuff1(1), i8, cdsid)
               !               put date set specs back to common
               CALL dtput(i, act, cdsid, sdate, edate, ssdate, sedate, dttu, dtts, dtag)
            END IF
            i = i + 1
         ELSE IF (cval(1, i) == 4) THEN
            !             drop this date set
            retflg = 1
            CALL dtcnt(j)
            IF (j <= 1) THEN
               !               can't drop if only one, tell user
               sgrp = 24
               IF (lpth > 0) THEN
                  !                 path name available
                  wndnam = "Drop (" // Pthnam(1)(1:lpth) // "DD)"
               ELSE
                  !                 no pathname
                  wndnam = "Drop (DD)"
               END IF
               CALL zwnset(wndnam)
               CALL prntxt(Messfl, Sclu, sgrp)
               i = i + 1
            ELSE
               CALL dtdel(i)
               ndate = ndate - 1
               IF (ndate >= i) THEN
                  !                 there are more lines to follow, move actions up
                  DO id = i, ndate
                     cval(1, id) = cval(1, id + 1)
                  END DO
               END IF
               IF (activ == i) THEN
                  !                 dropping active date set, make first active
                  activ = 1
                  CALL dtseta(activ)
               ELSE IF (activ > i) THEN
                  !                 need to decrement active date set
                  activ = activ - 1
                  CALL dtseta(activ)
               END IF
            END IF
         ELSE IF (cval(1, i) == 5) THEN
            !             want to copy this date set
            retflg = 1
            CALL dtadd(i, dtid)
            IF (dtid == 0) THEN
               !               no room for a new date set, tell user
               sgrp = 25
               IF (lpth > 0) THEN
                  !                 path name available
                  wndnam = "Copy (" // Pthnam(1)(1:lpth) // "DC) Problem"
               ELSE
                  !                 no pathname
                  wndnam = "Copy (DC) Problem"
               END IF
               CALL zwnset(wndnam)
               ival1(1) = MXDATE
               CALL pmxtxi(Messfl, Sclu, sgrp, i8, i1, i0, i1, ival1)
            END IF
            i = i + 1
         ELSE
            !             look at the next date set
            i = i + 1
         END IF
         IF (i > ndate) EXIT Loop_1_1
      END DO Loop_1_1
   END IF
   IF (iret == 1 .AND. retflg == 1) GOTO 100

   !     make previous unavailable
   i = 4
   CALL zstcma(i, i0)

END SUBROUTINE sgdate


SUBROUTINE wswloc(Messfl, Pthnam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXWIN.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   CHARACTER(8), DIMENSION(1) :: Pthnam
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(4, MXWIN) :: cval
   INTEGER :: cwncnt, i, i0, i1, i4, im1, iret, j, lincnt, lpth, mapwin, nwin, pltwin, resp, &
         & retflg, rnum, sclu, sgrp, tmptyp, wid
   INTEGER, DIMENSION(1, MXWIN) :: ival
   INTEGER, DIMENSION(1) :: ival1, msel, opval
   REAL, DIMENSION(4, MXWIN) :: olddim, rval, windim
   REAL :: r0
   REAL, DIMENSION(4) :: rval1
   INTEGER, DIMENSION(MXWIN) :: tellit, wipeit, wtype
   CHARACTER(48) :: wndnam
   INTEGER, EXTERNAL :: zlntxt
   EXTERNAL copyr, getwin, pmxcnw, pmxtxi, prntxt, putwin, q1edit, q1init, q2edit, q2gtco, q2init, &
         & q2seti, q2setr, q2stco, qgetop, qgetr, qsetop, qsetr, zipi, zipr, zstcma, zwnset, &
         & zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     modify window locations

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     MESSFL - message file containing screen definition
   !     PTHNAM - path chosen to get here

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   sclu = 64
   r0 = 0.0
   im1 = -1
   i0 = 0
   i1 = 1
   i4 = 4

   !     make previous command available
   CALL zstcma(i4, i1)

   !     set prefix to window names
   CALL zwnsop(i1, Pthnam(1))
   !     length of path name
   lpth = zlntxt(Pthnam(1))

   !     get window specs from common
   CALL getwin(MXWIN, wipeit, mapwin, pltwin, wtype, nwin, windim)

   !     copy original window dimensions
   rnum = 4 * MXWIN
   CALL copyr(rnum, windim, olddim)
   !     initialize flags for window changed messages
   CALL zipi(MXWIN, i0, tellit)

   !       assume wont need to return to this screen
   100 retflg = 0
   !       clear screen buffer arrays
   CALL zipi(4 * nwin, i0, cval)
   CALL zipi(nwin, i0, ival)
   CALL zipr(4 * nwin, r0, rval)
   DO i = 1, nwin
      !         fill in screen for each set
      cval(1, i) = 1
      cval(2, i) = 1
      IF (mapwin/=i .AND. pltwin/=i) THEN
         !           not active, set to inactive
         cval(3, i) = 1
      ELSE
         !           active, set that way
         cval(3, i) = 2
      END IF
      IF (wtype(i) == 1) THEN
         !           map window
         cval(4, i) = 1
      ELSE
         !           graph window
         cval(4, i) = 2
      END IF
      ival(1, i) = i
   END DO
   IF (lpth > 0) THEN
      !         path name available
      wndnam = "Windows (" // Pthnam(1)(1:lpth) // "W)"
   ELSE
      !         no pathname
      wndnam = "Windows (W)"
   END IF
   CALL zwnset(wndnam)
   sgrp = 30
   CALL q2init(Messfl, sclu, sgrp)
   CALL q2seti(i1, nwin, ival)
   CALL q2stco(i4, nwin, cval)
   CALL q2setr(i4, nwin, windim)
   CALL q2edit(nwin, iret)
   IF (iret == 1) THEN
      !         accept
      CALL q2gtco(i4, nwin, cval)
      wid = nwin
      i = 1
      Loop_1_1: DO
         !           check each row for action desired, active/inactive
         IF (cval(1, i) == 2) THEN
            !             this window is active, set it that way
            IF (wtype(i) == 1) THEN
               !               this is active map window
               mapwin = i
            ELSE IF (wtype(i) == 2) THEN
               !               this is active graph window
               pltwin = i
            END IF
            retflg = 1
         END IF
         IF (cval(1, i) == 3) THEN
            !             modify this window set
            retflg = 1
            sgrp = 31
            IF (lpth > 0) THEN
               !               path name available
               wndnam = "Modify (" // Pthnam(1)(1:lpth) // "WM)"
            ELSE
               !               no pathname
               wndnam = "Modify (WM)"
            END IF
            CALL zwnset(wndnam)
            CALL q1init(Messfl, sclu, sgrp)
            rval1(1) = windim(1, i)
            rval1(2) = windim(2, i)
            rval1(3) = windim(3, i)
            rval1(4) = windim(4, i)
            CALL qsetr(i4, rval1)
            msel(1) = 1
            opval(1) = wtype(i)
            CALL qsetop(i1, i1, msel, msel, opval)
            !             edit values
            CALL q1edit(resp)
            IF (resp == 1) THEN
               !               user wants to continue
               CALL qgetr(i4, rval1)
               windim(1, i) = rval1(1)
               windim(2, i) = rval1(2)
               windim(3, i) = rval1(3)
               windim(4, i) = rval1(4)
               CALL qgetop(i1, opval)
               tmptyp = wtype(i)
               wtype(i) = opval(1)
               IF ((i == mapwin .AND. opval(1) == 2) .OR. (i == pltwin .AND. opval(1) == 1)) THEN
                  !                 problem, cant change type of active window
                  sgrp = 37
                  IF (lpth > 0) THEN
                     !                   path name available
                     wndnam = "Modify (" // Pthnam(1)(1:lpth) // "WM) Problem"
                  ELSE
                     !                   no pathname
                     wndnam = "Modify (WM) Problem"
                  END IF
                  CALL zwnset(wndnam)
                  CALL prntxt(Messfl, sclu, sgrp)
                  IF (i == mapwin .AND. opval(1) == 2) THEN
                     !                   set type back to what it used to be
                     wtype(i) = 1
                  ELSE IF (i == pltwin .AND. opval(1) == 1) THEN
                     !                   set type back to what it used to be
                     wtype(i) = 2
                  END IF
               END IF
               !                 changed type for this window, need to wipe from screen
               IF (tmptyp/=wtype(i)) wipeit(i) = 1
            END IF
            i = i + 1
         ELSE IF (cval(1, i) == 4) THEN
            !             drop this window
            retflg = 1
            IF (i == mapwin .OR. i == pltwin) THEN
               !               can't drop if current window, tell user
               sgrp = 34 + wtype(i)
               IF (lpth > 0) THEN
                  !                 path name available
                  wndnam = "Drop (" // Pthnam(1)(1:lpth) // "WD)"
               ELSE
                  !                 no pathname
                  wndnam = "Drop (WD)"
               END IF
               CALL zwnset(wndnam)
               CALL prntxt(Messfl, sclu, sgrp)
               i = i + 1
            ELSE
               !               go ahead and drop
               IF (i < nwin) THEN
                  !                 move later window sets
                  DO wid = i, nwin - 1
                     wipeit(wid) = wipeit(wid + 1)
                     wtype(wid) = wtype(wid + 1)
                     windim(1, wid) = windim(1, wid + 1)
                     windim(2, wid) = windim(2, wid + 1)
                     windim(3, wid) = windim(3, wid + 1)
                     windim(4, wid) = windim(4, wid + 1)
                     olddim(1, wid) = olddim(1, wid + 1)
                     olddim(2, wid) = olddim(2, wid + 1)
                     olddim(3, wid) = olddim(3, wid + 1)
                     olddim(4, wid) = olddim(4, wid + 1)
                  END DO
               END IF
               !               set to clear the dropped window off screen
               wipeit(i) = 1
               nwin = nwin - 1
               IF (nwin >= i) THEN
                  !                 there are more lines to follow, move actions up
                  DO wid = i, nwin
                     cval(1, wid) = cval(1, wid + 1)
                  END DO
               END IF
               !                 need to decrement active windows
               IF (mapwin > i) mapwin = mapwin - 1
               !                 need to decrement active windows
               IF (pltwin > i) pltwin = pltwin - 1
            END IF
         ELSE IF (cval(1, i) == 5) THEN
            !             want to copy this window set
            retflg = 1
            wid = nwin + 1
            IF (wid <= MXWIN) THEN
               !               room for a new window set
               wipeit(wid) = wipeit(i)
               wtype(wid) = wtype(i)
               windim(1, wid) = windim(1, i)
               windim(2, wid) = windim(2, i)
               windim(3, wid) = windim(3, i)
               windim(4, wid) = windim(4, i)
               olddim(1, wid) = windim(1, i)
               olddim(2, wid) = windim(2, i)
               olddim(3, wid) = windim(3, i)
               olddim(4, wid) = windim(4, i)
               cval(1, wid) = 1
               !               update number of window sets
               nwin = wid
            ELSE
               !               no room for a new window set, tell user
               sgrp = 38
               IF (lpth > 0) THEN
                  !                 path name available
                  wndnam = "Copy (" // Pthnam(1)(1:lpth) // "WC) Problem"
               ELSE
                  !                 no pathname
                  wndnam = "Copy (WC) Problem"
               END IF
               CALL zwnset(wndnam)
               ival1(1) = MXWIN
               CALL pmxtxi(Messfl, sclu, sgrp, i4, i1, i0, i1, ival1)
            END IF
            i = i + 1
         ELSE
            !             look at the next window set
            i = i + 1
         END IF
         IF (i > nwin) EXIT Loop_1_1
      END DO Loop_1_1
   END IF
   IF (iret == 1 .AND. retflg == 1) GOTO 100

   cwncnt = 0
   DO j = 1, nwin
      DO i = 1, 4
         !         check to see if window dimension has changed
         IF ((windim(i, j) - olddim(i, j)) > 0.001 .OR. (windim(i, j) - olddim(i, j)) < -0.001) THEN
            !           dimension has changed, flag it
            wipeit(j) = 1
            tellit(j) = 1
         END IF
      END DO
      IF (tellit(j) == 1) THEN
         !         send message that window dimensions will change
         !         next time something is drawn in that window.
         !         increment counter of changed windows
         cwncnt = cwncnt + 1
         ival1(1) = j
         IF (cwncnt == 1) THEN
            !           first window altered, give first line of message
            IF (lpth > 0) THEN
               !             path name available
               wndnam = "Window (" // Pthnam(1)(1:lpth) // "W) Note"
            ELSE
               !             no pathname
               wndnam = "Window (W) Note"
            END IF
            CALL zwnset(wndnam)
            sgrp = 32
            CALL pmxtxi(Messfl, sclu, sgrp, i4, i1, i1, i1, ival1)
         ELSE IF (cwncnt >= 2) THEN
            !           additional windows altered, give additional messages
            sgrp = 33
            CALL pmxtxi(Messfl, sclu, sgrp, i4, im1, i1, i1, ival1)
         END IF
      END IF
   END DO
   IF (cwncnt > 0) THEN
      !       at least one window has been altered, complete screen message
      sgrp = 34
      CALL pmxcnw(Messfl, sclu, sgrp, i4, im1, i0, lincnt)
   END IF

   !     put window specs to common
   CALL putwin(MXWIN, wipeit, mapwin, pltwin, wtype, nwin, windim)

   !     turn off previous command
   CALL zstcma(i4, i0)

END SUBROUTINE wswloc


SUBROUTINE animan(Messfl, Wdmpfl, Sclu)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXANI.INC'
   INCLUDE 'CMAPRM.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Wdmpfl
   INTEGER :: Sclu
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(200) :: att1, att2, idum, type
   CHARACTER(8) :: cnone, gloid
   INTEGER :: curani, flen, i, i0, i1, i20, i3, i4, i8, id, ilen, inum, ipos, iret, j, nani, olen, &
         & resp, retcod, retflg, sgrp
   INTEGER, DIMENSION(3, MXANI) :: cval
   REAL, DIMENSION(8) :: dlgbuf
   CHARACTER(8), DIMENSION(200) :: dlghed
   CHARACTER(1), DIMENSION(20, MXANI) :: naman1
   CHARACTER(20), DIMENSION(MXANI) :: namani
   CHARACTER(1), DIMENSION(8 * 200) :: strin1
   EXTERNAL carvar, copani, cvarar, delani, getani, gstglv, gtcura, gtnani, mindiv, modani, &
         & prntxt, q1edit, q1init, q2edit, q2gtco, q2init, q2sctf, q2stco, qgtctf, qstctf, &
         & stcura, wdlget, wdllsu, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     manage individual map segments specifications for animation

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     MESSFL - message file containing screen definition
   !     WDMPFL - map boundary file unit number
   !     SCLU   - screen cluster number

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1
   i3 = 3
   i4 = 4
   i8 = 8
   i0 = 0
   i20 = 20

   !     get atmaj, atmin pairs for segments
   i = 200
   !     need to call once to clear out previous use of this routine
   CALL wdllsu(Wdmpfl, i1, i, inum, type, att1, att2, retcod)
   CALL wdllsu(Wdmpfl, DSnmaj, i, inum, type, att1, att2, retcod)
   IF (retcod/=0) THEN
      !       no segments available, tell user
      sgrp = 14
      CALL prntxt(Messfl, Sclu, sgrp)
   ELSE
      !       some segments available, go ahead
      ilen = 8
      id = 1
      DO i = 1, inum
         !         for each attribute pair get header
         CALL wdlget(Wdmpfl, DSnmaj, type(i), att1(i), att2(i), ilen, id, olen, dlgbuf, retcod)
         !         put header into character array
         WRITE(dlghed(i), 99001)(dlgbuf(j), j = 4, 5)

         !     + + + READ FORMATS + + +
         99001 FORMAT(2A4)
      END DO
      !       now put those names into global valid values
      cnone = "NONE    "
      CALL cvarar(i8, cnone, i8, strin1(1))
      ipos = 9
      DO i = 1, inum
         !         put valid responses into global valid array
         CALL cvarar(i8, dlghed(i), i8, strin1(ipos))
         ipos = ipos + 8
      END DO
      flen = 8
      ilen = 8 * (inum + 1)
      gloid = "REACHNAM"
      CALL gstglv(gloid, flen, ilen, strin1, inum + 1, idum)

      !       make previous available
      i = 4
      CALL zstcma(i, i1)

      !         assume wont need to return to this screen
      50 retflg = 0
      !         get current number of animations
      CALL gtnani(nani)
      !         get active animation
      CALL gtcura(curani)
      !         get animation names
      CALL getani(nani, namani)
      !         clear screen buffer arrays
      DO i = 1, nani
         !           fill in screen for each set
         cval(1, i) = 1
         cval(2, i) = 1
         IF (curani == i) THEN
            cval(3, i) = 2
         ELSE
            cval(3, i) = 1
         END IF
         CALL cvarar(i20, namani(i), i20, naman1(1, i))
      END DO
      sgrp = 5
      CALL q2init(Messfl, Sclu, sgrp)
      CALL q2stco(i3, nani, cval)
      CALL q2sctf(i4, i20, nani, naman1)
      CALL q2edit(nani, iret)
      IF (iret == 1) THEN
         !           accept
         CALL q2gtco(i3, nani, cval)
         i = 1
         Loop_1_1: DO
            !             check each row for action desired
            IF (cval(1, i) == 2) THEN
               !               activate this animation
               CALL stcura(i)
               i = i + 1
               retflg = 1
            ELSE IF (cval(1, i) == 3) THEN
               !               list these map segment set specifications
               retflg = 1
               CALL mindiv(Messfl, Sclu, i, inum, att1, att2, dlghed)
               i = i + 1
            ELSE IF (cval(1, i) == 4) THEN
               !               drop this animation
               retflg = 1
               CALL gtnani(j)
               IF (j <= 1) THEN
                  !                 can't drop if only one, tell user
                  sgrp = 7
                  CALL prntxt(Messfl, Sclu, sgrp)
                  i = i + 1
               ELSE
                  CALL delani(i)
                  nani = nani - 1
                  IF (nani >= i) THEN
                     !                   there are more lines to follow, move actions up
                     DO id = i, nani
                        cval(1, id) = cval(1, id + 1)
                     END DO
                  END IF
                  IF (curani == i) THEN
                     !                   just dropped current animation, make first current
                     CALL stcura(i1)
                  ELSE IF (curani > i) THEN
                     !                   need to decrement current animation
                     curani = curani - 1
                     CALL stcura(curani)
                  END IF
               END IF
            ELSE IF (cval(1, i) == 5) THEN
               !               want to copy this animation
               retflg = 1
               IF (nani == MXANI) THEN
                  !                 no room to add another
                  sgrp = 8
                  CALL prntxt(Messfl, Sclu, sgrp)
               ELSE
                  !                 okay to add another
                  CALL copani(i)
               END IF
               i = i + 1
            ELSE IF (cval(1, i) == 6) THEN
               !               identify this animation
               retflg = 1
               sgrp = 6
               CALL q1init(Messfl, Sclu, sgrp)
               CALL qstctf(i1, i20, naman1(1, i))
               !               edit values
               CALL q1edit(resp)
               IF (resp == 1) THEN
                  !                 user wants to continue
                  CALL qgtctf(i1, i20, naman1(1, i))
                  CALL carvar(i20, naman1(1, i), i20, namani(i))
                  !                 put new name to common
                  CALL modani(i, namani(i))
               END IF
               i = i + 1
            ELSE
               !               look at the next row
               i = i + 1
            END IF
            IF (i > nani) EXIT Loop_1_1
         END DO Loop_1_1
      END IF
      IF (iret == 1 .AND. retflg == 1) GOTO 50
      !       make previous unavailable
      i = 4
      CALL zstcma(i, i0)

   END IF

END SUBROUTINE animan


SUBROUTINE mindiv(Messfl, Sclu, Anaid, Inum, Att1, Att2, Dlghed)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXSEG.INC'
   INCLUDE 'CMAPRM.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Inum
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Anaid
   INTEGER, INTENT(IN), DIMENSION(Inum) :: Att1
   INTEGER, INTENT(IN), DIMENSION(Inum) :: Att2
   CHARACTER(8), DIMENSION(Inum) :: Dlghed
   !
   ! Local variable declarations
   !
   INTEGER :: atmaj, atmin, clr1, clr2, clr3, dsn, dsnid, dtid, i, i0, i1, i11, i2, i3, i4, i5, &
         & i7, i8, id, iret, j, k, kname, nseg, resp, retflg, sgrp, tatmaj, tatmin, tclr1, &
         & tclr2, tclr3, tdsn, tkname
   CHARACTER(8) :: cnone
   CHARACTER(1), DIMENSION(4) :: ctxt
   INTEGER, DIMENSION(7, MXSEG) :: cval
   INTEGER, DIMENSION(5) :: cval1
   INTEGER, DIMENSION(1, MXSEG) :: ival
   INTEGER, DIMENSION(3) :: ival1
   INTEGER, DIMENSION(1) :: mnsel, mxsel
   INTEGER, DIMENSION(11) :: opval
   REAL :: rmax, rmin, trmax, trmin, twid1, twid2, twid3, wid1, wid2, wid3
   REAL, DIMENSION(5, MXSEG) :: rval
   REAL, DIMENSION(5) :: rval1
   CHARACTER(1), DIMENSION(8, MXSEG) :: seghd1
   CHARACTER(4) :: twdid, wdid
   CHARACTER(1), DIMENSION(4, MXSEG) :: wdid1
   EXTERNAL carvar, copseg, cvarar, delseg, getseg, gtnseg, modseg, pmxtxi, prntxt, q1edit, &
         & q1init, q2edit, q2gtco, q2init, q2sctf, q2seti, q2setr, q2stco, qgetco, qgeti, qgetop, &
         & qgetr, qgtctf, qsetco, qseti, qsetop, qsetr, qstctf, wid2ua, wua2id, zipi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     manage individual map segments specifications for animation

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     MESSFL - message file containing screen definition
   !     SCLU   - screen cluster number
   !     ANAID  - animation id
   !     INUM   - number of possible segment names
   !     ATT1   - major attribute for each segment
   !     ATT2   - minor attribute for each segment
   !     DLGHED - array of segment names

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1
   i2 = 2
   i3 = 3
   i4 = 4
   i5 = 5
   i7 = 7
   i8 = 8
   i11 = 11
   i0 = 0

   !       assume wont need to return to this screen
   100 retflg = 0
   !       get current number of map segment specifications
   CALL gtnseg(Anaid, nseg)
   !       clear screen buffer arrays
   CALL zipi(7 * nseg, i0, cval)
   DO i = 1, nseg
      !         fill in screen for each set
      CALL getseg(Anaid, i, atmaj, atmin, clr1, clr2, clr3, rmin, rmax, dsnid, wid1, wid2, wid3)
      !         translate dsn as an id to a wdm file and data set number
      CALL wid2ua(i0, dsnid, j, dsn, wdid)
      !         translate atmaj and atmin into a segment name
      IF (atmaj == 0 .AND. atmin == 0) THEN
         !           want 'none' here
         CALL cvarar(i8, cnone, i8, seghd1(1, i))
      ELSE
         !           find this segment name
         DO j = 1, Inum
            !               found the segment name
            IF (atmaj == Att1(j) .AND. atmin == Att2(j)) CALL cvarar(i8, Dlghed(j), i8, seghd1(1, i&
                  ))
         END DO
      END IF
      CALL cvarar(i4, wdid, i4, wdid1(1, i))
      ival(1, i) = dsn
      rval(1, i) = rmin
      rval(2, i) = rmax
      rval(3, i) = wid1
      rval(4, i) = wid2
      rval(5, i) = wid3
      cval(1, i) = 1
      cval(2, i) = 1
      cval(3, i) = 0
      cval(4, i) = 0
      cval(5, i) = clr1 + 1
      cval(6, i) = clr2 + 1
      cval(7, i) = clr3 + 1
   END DO
   sgrp = 10
   CALL q2init(Messfl, Sclu, sgrp)
   CALL q2seti(i1, nseg, ival)
   CALL q2stco(i7, nseg, cval)
   CALL q2sctf(i3, i8, nseg, seghd1)
   CALL q2sctf(i4, i4, nseg, wdid1)
   CALL q2setr(i5, nseg, rval)
   CALL q2edit(nseg, iret)
   IF (iret == 1) THEN
      !         accept
      CALL q2gtco(i7, nseg, cval)
      dtid = nseg
      i = 1
      Loop_1_1: DO
         !           check each spec for action desired
         IF (cval(1, i) == 2) THEN
            !             modify this map segment set
            retflg = 1
            sgrp = 11
            CALL q1init(Messfl, Sclu, sgrp)
            CALL getseg(Anaid, i, atmaj, atmin, clr1, clr2, clr3, rmin, rmax, dsnid, wid1, wid2, &
                  & wid3)
            !             translate dsn as an id to a wdm file and data set number
            CALL wid2ua(i0, dsnid, j, dsn, wdid)
            !             translate atmaj and atmin to a segment name
            kname = 0
            DO j = 1, Inum
               !                 found the segment name
               IF (atmaj == Att1(j) .AND. atmin == Att2(j)) kname = j
            END DO
            ival1(1) = dsn
            rval1(1) = rmin
            rval1(2) = rmax
            rval1(3) = wid1
            rval1(4) = wid2
            rval1(5) = wid3
            cval1(1) = kname + 1
            cval1(2) = 0
            cval1(3) = clr1 + 1
            cval1(4) = clr2 + 1
            cval1(5) = clr3 + 1
            CALL qseti(i1, ival1)
            CALL qsetr(i5, rval1)
            CALL qsetco(i5, cval1)
            CALL cvarar(i4, wdid, i4, ctxt(1))
            CALL qstctf(i2, i4, ctxt)
            !             edit values
            CALL q1edit(resp)
            IF (resp == 1) THEN
               !               user wants to continue
               CALL qgeti(i1, ival1)
               CALL qgetr(i5, rval1)
               CALL qgetco(i5, cval1)
               CALL qgtctf(i2, i4, ctxt)
               dsn = ival1(1)
               rmin = rval1(1)
               rmax = rval1(2)
               wid1 = rval1(3)
               wid2 = rval1(4)
               wid3 = rval1(5)
               kname = cval1(1) - 1
               clr1 = cval1(3) - 1
               clr2 = cval1(4) - 1
               clr3 = cval1(5) - 1
               CALL carvar(i4, ctxt, i4, wdid)
               IF (kname > 0) THEN
                  !                 translate segment name back to atmaj, atmin
                  atmaj = Att1(kname)
                  atmin = Att2(kname)
               ELSE
                  atmaj = 0
                  atmin = 0
               END IF
               !               translate dsn and wdm file id to a dsnid
               j = 0
               CALL wua2id(j, dsn, wdid, dsnid)
               !               put specs back to common
               CALL modseg(Anaid, i, atmaj, atmin, clr1, clr2, clr3, rmin, rmax, dsnid, wid1, &
                     & wid2, wid3)
            END IF
            i = i + 1
         ELSE IF (cval(1, i) == 3) THEN
            !             drop this segment set
            retflg = 1
            CALL gtnseg(Anaid, j)
            IF (j <= 1) THEN
               !               can't drop if only one, tell user
               sgrp = 12
               CALL prntxt(Messfl, Sclu, sgrp)
               i = i + 1
            ELSE
               CALL delseg(Anaid, i)
               nseg = nseg - 1
               IF (nseg >= i) THEN
                  !                 there are more lines to follow, move actions up
                  DO id = i, nseg
                     cval(1, id) = cval(1, id + 1)
                  END DO
               END IF
            END IF
         ELSE IF (cval(1, i) == 4) THEN
            !             want to copy this segment set
            retflg = 1
            CALL copseg(Anaid, i, dtid)
            IF (dtid == 0) THEN
               !               no room for a new animation line, tell user
               sgrp = 15
               ival1(1) = MXSEG
               CALL pmxtxi(Messfl, Sclu, sgrp, i8, i1, i0, i1, ival1)
            END IF
            i = i + 1
         ELSE IF (cval(1, i) == 5) THEN
            !             want to perform a global action
            retflg = 1
            sgrp = 13
            CALL q1init(Messfl, Sclu, sgrp)
            !             get specs for defaults
            CALL getseg(Anaid, i, atmaj, atmin, clr1, clr2, clr3, rmin, rmax, dsnid, wid1, wid2, &
                  & wid3)
            !             translate dsn as an id to a wdm file and data set number
            CALL wid2ua(i0, dsnid, j, dsn, wdid)
            !             translate atmaj and atmin to a segment name
            kname = 0
            DO j = 1, Inum
               !                 found the segment name
               IF (atmaj == Att1(j) .AND. atmin == Att2(j)) kname = j
            END DO
            ival1(1) = dsn
            rval1(1) = rmin
            rval1(2) = rmax
            rval1(3) = wid1
            rval1(4) = wid2
            rval1(5) = wid3
            cval1(1) = kname + 1
            cval1(2) = 0
            cval1(3) = clr1 + 1
            cval1(4) = clr2 + 1
            cval1(5) = clr3 + 1
            CALL qseti(i1, ival1)
            CALL qsetr(i5, rval1)
            CALL qsetco(i5, cval1)
            CALL cvarar(i4, wdid, i4, ctxt(1))
            CALL qstctf(i2, i4, ctxt)
            !             set option fields
            mxsel(1) = 11
            mnsel(1) = 0
            CALL zipi(i11, i0, opval)
            CALL qsetop(i1, i11, mxsel, mnsel, opval)
            !             edit values
            CALL q1edit(resp)
            IF (resp == 1) THEN
               !               user wants to continue
               CALL qgetop(i11, opval)
               CALL qgeti(i1, ival1)
               CALL qgetr(i5, rval1)
               CALL qgetco(i5, cval1)
               CALL qgtctf(i2, i4, ctxt)
               tdsn = ival1(1)
               trmin = rval1(1)
               trmax = rval1(2)
               twid1 = rval1(3)
               twid2 = rval1(4)
               twid3 = rval1(5)
               tkname = cval1(1) - 1
               tclr1 = cval1(3) - 1
               tclr2 = cval1(4) - 1
               tclr3 = cval1(5) - 1
               CALL carvar(i4, ctxt, i4, wdid)
               IF (tkname > 0) THEN
                  !                 translate segment name back to atmaj, atmin
                  tatmaj = Att1(tkname)
                  tatmin = Att2(tkname)
               ELSE
                  tatmaj = 0
                  tatmin = 0
               END IF
               IF (opval(1) == 1) THEN
                  !                 user wants global segment name
                  DO j = 1, nseg
                     CALL getseg(Anaid, j, atmaj, atmin, clr1, clr2, clr3, rmin, rmax, dsn, wid1, &
                           & wid2, wid3)
                     !                   put specs back to common
                     CALL modseg(Anaid, j, tatmaj, tatmin, clr1, clr2, clr3, rmin, rmax, dsn, &
                           & wid1, wid2, wid3)
                  END DO
               END IF
               IF (opval(1) == 2 .OR. opval(2) == 2) THEN
                  !                 user wants global WDM file
                  DO j = 1, nseg
                     CALL getseg(Anaid, j, atmaj, atmin, clr1, clr2, clr3, rmin, rmax, dsnid, &
                           & wid1, wid2, wid3)
                     !                   translate dsn as an id to a wdm file and dsn
                     CALL wid2ua(i0, dsnid, k, dsn, twdid)
                     !                   translate dsn and wdm file number to a dsnid
                     k = 0
                     CALL wua2id(j, dsn, wdid, dsnid)
                     !                   put specs back to common
                     CALL modseg(Anaid, j, atmaj, atmin, clr1, clr2, clr3, rmin, rmax, dsnid, &
                           & wid1, wid2, wid3)
                  END DO
               END IF
               IF (opval(1) == 3 .OR. opval(2) == 3 .OR. opval(3) == 3) THEN
                  !                 user wants global data set number
                  !                 translate dsn and wdm file number to a dsnid
                  j = 0
                  CALL wua2id(j, tdsn, wdid, dsnid)
                  DO j = 1, nseg
                     CALL getseg(Anaid, j, atmaj, atmin, clr1, clr2, clr3, rmin, rmax, dsn, wid1, &
                           & wid2, wid3)
                     !                   put specs back to common
                     CALL modseg(Anaid, j, atmaj, atmin, clr1, clr2, clr3, rmin, rmax, dsnid, &
                           & wid1, wid2, wid3)
                  END DO
               END IF
               IF (opval(1) == 4 .OR. opval(2) == 4 .OR. opval(3) == 4 .OR. opval(4) == 4) THEN
                  !                 user wants global min value
                  DO j = 1, nseg
                     CALL getseg(Anaid, j, atmaj, atmin, clr1, clr2, clr3, rmin, rmax, dsn, wid1, &
                           & wid2, wid3)
                     !                   put specs back to common
                     CALL modseg(Anaid, j, atmaj, atmin, clr1, clr2, clr3, trmin, rmax, dsn, wid1, &
                           & wid2, wid3)
                  END DO
               END IF
               IF (opval(1) == 5 .OR. opval(2) == 5 .OR. opval(3) == 5 .OR. opval(4) == 5 .OR. &
                     opval(5) &
                     & == 5) THEN
                  !                 user wants global max value
                  DO j = 1, nseg
                     CALL getseg(Anaid, j, atmaj, atmin, clr1, clr2, clr3, rmin, rmax, dsn, wid1, &
                           & wid2, wid3)
                     !                   put specs back to common
                     CALL modseg(Anaid, j, atmaj, atmin, clr1, clr2, clr3, rmin, trmax, dsn, wid1, &
                           & wid2, wid3)
                  END DO
               END IF
               IF (opval(1) == 6 .OR. opval(2) == 6 .OR. opval(3) == 6 .OR. opval(4) == 6 .OR. &
                     opval(5) &
                     & == 6 .OR. opval(6) == 6) THEN
                  !                 user wants global first color
                  DO j = 1, nseg
                     CALL getseg(Anaid, j, atmaj, atmin, clr1, clr2, clr3, rmin, rmax, dsn, wid1, &
                           & wid2, wid3)
                     !                   put specs back to common
                     CALL modseg(Anaid, j, atmaj, atmin, tclr1, clr2, clr3, rmin, rmax, dsn, wid1, &
                           & wid2, wid3)
                  END DO
               END IF
               IF (opval(1) == 7 .OR. opval(2) == 7 .OR. opval(3) == 7 .OR. opval(4) == 7 .OR. &
                     opval(5) &
                     & == 7 .OR. opval(6) == 7 .OR. opval(7) == 7) THEN
                  !                 user wants global second color
                  DO j = 1, nseg
                     CALL getseg(Anaid, j, atmaj, atmin, clr1, clr2, clr3, rmin, rmax, dsn, wid1, &
                           & wid3, wid3)
                     !                   put specs back to common
                     CALL modseg(Anaid, j, atmaj, atmin, clr1, tclr2, clr3, rmin, rmax, dsn, wid1, &
                           & wid2, wid3)
                  END DO
               END IF
               IF (opval(1) == 8 .OR. opval(2) == 8 .OR. opval(3) == 8 .OR. opval(4) == 8 .OR. &
                     opval(5) &
                     & == 8 .OR. opval(6) == 8 .OR. opval(7) == 8 .OR. opval(8) == 8) THEN
                  !                 user wants global third color
                  DO j = 1, nseg
                     CALL getseg(Anaid, j, atmaj, atmin, clr1, clr2, clr3, rmin, rmax, dsn, wid1, &
                           & wid3, wid3)
                     !                   put specs back to common
                     CALL modseg(Anaid, j, atmaj, atmin, clr1, clr2, tclr3, rmin, rmax, dsn, wid1, &
                           & wid2, wid3)
                  END DO
               END IF
               IF (opval(1) == 9 .OR. opval(2) == 9 .OR. opval(3) == 9 .OR. opval(4) == 9 .OR. &
                     opval(5) &
                     & == 9 .OR. opval(6) == 9 .OR. opval(7) == 9 .OR. opval(8) == 9 .OR. opval(9) &
                     == 9) THEN
                  !                 user wants global width 1
                  DO j = 1, nseg
                     CALL getseg(Anaid, j, atmaj, atmin, clr1, clr2, clr3, rmin, rmax, dsn, wid1, &
                           & wid2, wid3)
                     !                   put specs back to common
                     CALL modseg(Anaid, j, atmaj, atmin, clr1, clr2, clr3, rmin, rmax, dsn, twid1, &
                           & wid2, wid3)
                  END DO
               END IF
               IF (opval(1) == 10 .OR. opval(2) == 10 .OR. opval(3) == 10 .OR. opval(4) == 10 .OR. &
                     & opval(5) == 10 .OR. opval(6) == 10 .OR. opval(7) == 10 .OR. opval(8) == 10 &
                     .OR. &
                     & opval(9) == 10 .OR. opval(10) == 10) THEN
                  !                 user wants global width 2
                  DO j = 1, nseg
                     CALL getseg(Anaid, j, atmaj, atmin, clr1, clr2, clr3, rmin, rmax, dsn, wid1, &
                           & wid2, wid3)
                     !                   put specs back to common
                     CALL modseg(Anaid, j, atmaj, atmin, clr1, clr2, clr3, rmin, rmax, dsn, wid1, &
                           & twid2, wid3)
                  END DO
               END IF
               IF (opval(1) == 11 .OR. opval(2) == 11 .OR. opval(3) == 11 .OR. opval(4) == 11 .OR. &
                     & opval(5) == 11 .OR. opval(6) == 11 .OR. opval(7) == 11 .OR. opval(8) == 11 &
                     .OR. &
                     & opval(9) == 11 .OR. opval(10) == 11 .OR. opval(11) == 11) THEN
                  !                 user wants global width 3
                  DO j = 1, nseg
                     CALL getseg(Anaid, j, atmaj, atmin, clr1, clr2, clr3, rmin, rmax, dsn, wid1, &
                           & wid2, wid3)
                     !                   put specs back to common
                     CALL modseg(Anaid, j, atmaj, atmin, clr1, clr2, clr3, rmin, rmax, dsn, wid1, &
                           & wid2, twid3)
                  END DO
               END IF
            END IF
            i = i + 1
         ELSE
            !             look at the next set of specs
            i = i + 1
         END IF
         IF (i > nseg) EXIT Loop_1_1
      END DO Loop_1_1
   END IF
   IF (iret == 1 .AND. retflg == 1) GOTO 100

END SUBROUTINE mindiv


SUBROUTINE sbasin(Messfl, Sclu, Mxbasn, Mxwdm, Nwdm, Wdname, Wdid, Mxintv, Mxloc, Mxline, Nanal, &
      & Adsn, Nbasin, Nbwdm, Bwdid, Basnam, Basdes, Bucipa, Bwdmnm, Lwdm, Lwdnam, Lwdid, &
      & Ucipth, Bascur, Wdmsfl, Nloc, Lat, Lng, Lcid, Sactiv, Unsave, Jstsav)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxbasn
   INTEGER :: Mxwdm
   INTEGER :: Mxloc
   INTEGER :: Mxline
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER, INTENT(IN) :: Nwdm
   CHARACTER(64), INTENT(IN), DIMENSION(Mxwdm) :: Wdname
   CHARACTER(4), INTENT(IN), DIMENSION(Mxwdm) :: Wdid
   INTEGER :: Mxintv
   INTEGER :: Nanal
   INTEGER, DIMENSION(Mxline) :: Adsn
   INTEGER, INTENT(INOUT) :: Nbasin
   INTEGER, INTENT(INOUT), DIMENSION(Mxbasn) :: Nbwdm
   CHARACTER(4), INTENT(INOUT), DIMENSION(Mxbasn, Mxwdm) :: Bwdid
   CHARACTER(8), INTENT(INOUT), DIMENSION(Mxbasn) :: Basnam
   CHARACTER(64), INTENT(INOUT), DIMENSION(Mxbasn) :: Basdes
   CHARACTER(64), INTENT(INOUT), DIMENSION(Mxbasn) :: Bucipa
   CHARACTER(64), INTENT(INOUT), DIMENSION(Mxbasn, Mxwdm) :: Bwdmnm
   INTEGER :: Lwdm
   CHARACTER(64), DIMENSION(Mxwdm) :: Lwdnam
   CHARACTER(4), DIMENSION(Mxwdm) :: Lwdid
   CHARACTER(64) :: Ucipth
   INTEGER, INTENT(INOUT) :: Bascur
   INTEGER :: Wdmsfl
   INTEGER :: Nloc
   REAL, DIMENSION(Mxloc) :: Lat
   REAL, DIMENSION(Mxloc) :: Lng
   INTEGER, DIMENSION(Mxloc) :: Lcid
   INTEGER, INTENT(INOUT) :: Sactiv
   INTEGER, INTENT(OUT) :: Unsave
   INTEGER, INTENT(OUT) :: Jstsav
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: blnk
   INTEGER, DIMENSION(7) :: clen
   INTEGER :: cnum, i, i0, i1, i20, i3, i4, i48, i8, id, iret, iwdm, len1, len2, len3, len4, &
         & lincnt, nclas, reinit, resp, retflg, sgrp, tlen, tmpbas, tmpwdm, wdmerr
   INTEGER, DIMENSION(3, 5) :: cval
   INTEGER, DIMENSION(1, 5) :: ival
   INTEGER, DIMENSION(1) :: ival1
   CHARACTER(78) :: stbuff
   CHARACTER(64), DIMENSION(5) :: tbasde, tbucip
   CHARACTER(8), DIMENSION(5) :: tbasna
   CHARACTER(1), DIMENSION(48, 5) :: tbuff
   CHARACTER(1), DIMENSION(268) :: tbuff1
   CHARACTER(4), DIMENSION(5, 4) :: tbwdid
   CHARACTER(64), DIMENSION(5, 4) :: tbwdmn
   CHARACTER(1), DIMENSION(4) :: wdid1
   INTEGER, EXTERNAL :: zlntxt
   EXTERNAL carvar, clcnt, clfdsn, cvarar, drscan, inwseg, pmxcnw, pmxtxi, prntxt, q1edit, q1init, &
         & q2edit, q2gtco, q2init, q2sctb, q2seti, q2stco, qgetct, qsetct, qupcas, wdiini, &
         & wdmset, zipc, zipi, zquiet, zstadd, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     scenario generator basin routine

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - screen cluster for message file
   !     MXBASN - maximum number of basins
   !     MXLINE - maximum data sets selected
   !     MXWDM  - maximum number of wdm files
   !     MXINTV - maximum number of data sets per wdm file
   !     MXLOC  - maximum number of map locations
   !     NANAL  - number of analysis sets
   !     ADSN   - array of selected data set numbers
   !     NLOC   - number of active locations
   !     LCID   - location ids
   !     LAT    - latitude of each location
   !     LNG    - longitude of each location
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
   !     WDMSFL - wdm file unit number
   !     SACTIV - scenario active flag
   !     UNSAVE - unsaved scenario flag
   !     JSTSAV - just saved this scenario flag

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i3 = 3
   i4 = 4
   i8 = 8
   i20 = 20
   i48 = 48
   reinit = 0
   blnk = " "

   !     make previous available
   i = 4
   CALL zstcma(i, i1)

   tmpbas = Bascur
   Loop_1_2: DO
      !       assume wont need to return to this screen
      retflg = 0
      !       clear screen buffer arrays
      CALL zipi(3 * Nbasin, i0, cval)
      CALL zipc(48 * Nbasin, blnk, tbuff)
      DO i = 1, Nbasin
         !         fill in screen for each basin
         cval(1, i) = 1
         cval(2, i) = 1
         IF (Bascur/=i) THEN
            !           not active, set to inactive
            cval(3, i) = 1
         ELSE
            !           active, set that way
            cval(3, i) = 2
         END IF
         ival(1, i) = Nbwdm(i)
         CALL cvarar(i8, Basnam(i), i8, tbuff(1, i))
         CALL cvarar(i20, Basdes(i), i20, tbuff(9, i))
         CALL cvarar(i20, Bucipa(i), i20, tbuff(29, i))
      END DO
      cnum = 1
      sgrp = 50
      CALL q2init(Messfl, Sclu, sgrp)
      CALL q2seti(i1, Nbasin, ival)
      CALL q2stco(i3, Nbasin, cval)
      clen(1) = 8
      clen(2) = 20
      clen(3) = 20
      CALL q2sctb(i3, clen, i48, i4, Nbasin, tbuff)
      CALL q2edit(Nbasin, iret)
      IF (iret == 1) THEN
         !         accept
         CALL q2gtco(i3, Nbasin, cval)
         i = 1
         Loop_2_1: DO
            !           check each line for action desired
            IF (cval(1, i) == 2) THEN
               !             activate this basin
               Bascur = i
               retflg = 1
               IF (tmpbas/=Bascur) THEN
                  !               we've changed active basins, will need to reinitialize
                  reinit = 1
                  !               update wdm file variables to include basin specific files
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
                  tmpbas = Bascur
               END IF
               i = i + 1
            ELSE IF (cval(1, i) == 3) THEN
               !             modify this basin line
               retflg = 1
               sgrp = 65
               CALL q1init(Messfl, Sclu, sgrp)
               !             set all text fields
               cnum = 7
               clen(1) = 8
               clen(2) = 60
               clen(3) = 4
               clen(4) = 64
               clen(5) = 4
               clen(6) = 64
               clen(7) = 64
               tlen = 268
               CALL zipc(tlen, blnk, tbuff1)
               CALL cvarar(clen(1), Basnam(i), clen(1), tbuff1(1))
               CALL cvarar(clen(2), Basdes(i), clen(2), tbuff1(9))
               IF (Nbwdm(i) > 0) THEN
                  !               at least one wdm file to fill in
                  CALL cvarar(clen(3), Bwdid(i, 1), clen(3), tbuff1(69))
                  CALL cvarar(clen(4), Bwdmnm(i, 1), clen(4), tbuff1(73))
                  IF (Nbwdm(i) > 1) THEN
                     !                 two wdm files to fill in
                     CALL cvarar(clen(5), Bwdid(i, 2), clen(5), tbuff1(137))
                     CALL cvarar(clen(6), Bwdmnm(i, 2), clen(6), tbuff1(141))
                  END IF
               END IF
               CALL cvarar(clen(7), Bucipa(i), clen(7), tbuff1(205))
               CALL qsetct(cnum, clen, tlen, tbuff1)
               !             edit values
               CALL q1edit(resp)
               IF (resp == 1) THEN
                  !               user wants to continue
                  CALL qgetct(cnum, clen, tlen, tbuff1)
                  !               save old values for comparison
                  tbasna(i) = Basnam(i)
                  tbasde(i) = Basdes(i)
                  tbwdid(i, 1) = Bwdid(i, 1)
                  tbwdmn(i, 1) = Bwdmnm(i, 1)
                  tbwdid(i, 2) = Bwdid(i, 2)
                  tbwdmn(i, 2) = Bwdmnm(i, 2)
                  tbucip(i) = Bucipa(i)
                  CALL carvar(clen(1), tbuff1(1), clen(1), Basnam(i))
                  CALL carvar(clen(2), tbuff1(9), clen(2), Basdes(i))
                  CALL carvar(clen(3), tbuff1(69), clen(3), Bwdid(i, 1))
                  CALL carvar(clen(4), tbuff1(73), clen(4), Bwdmnm(i, 1))
                  CALL carvar(clen(5), tbuff1(137), clen(5), Bwdid(i, 2))
                  CALL carvar(clen(6), tbuff1(141), clen(6), Bwdmnm(i, 2))
                  CALL carvar(clen(7), tbuff1(205), clen(7), Bucipa(i))
                  len1 = zlntxt(Bwdmnm(i, 1))
                  len2 = zlntxt(Bwdmnm(i, 2))
                  len3 = zlntxt(Bwdid(i, 1))
                  len4 = zlntxt(Bwdid(i, 2))
                  IF (len3 > 0) THEN
                     !                 make id all caps
                     CALL cvarar(i4, Bwdid(i, 1), i4, wdid1)
                     CALL qupcas(i4, wdid1)
                     CALL carvar(i4, wdid1, i4, Bwdid(i, 1))
                  END IF
                  IF (len4 > 0) THEN
                     !                 make id all caps
                     CALL cvarar(i4, Bwdid(i, 2), i4, wdid1)
                     CALL qupcas(i4, wdid1)
                     CALL carvar(i4, wdid1, i4, Bwdid(i, 2))
                  END IF
                  !                 id or file name not specified for number 1
                  IF (len1 <= 0 .OR. len3 <= 0) len1 = 0
                  !                 id or file name not specified for number 2
                  IF (len2 <= 0 .OR. len4 <= 0) len2 = 0
                  IF (len1 == 0 .AND. len2 == 0) THEN
                     !                 no wdm files specified
                     Nbwdm(i) = 0
                  ELSE IF (len1 > 0 .AND. len2 == 0) THEN
                     !                 one wdm file specified
                     Nbwdm(i) = 1
                  ELSE IF (len1 == 0 .AND. len2 > 0) THEN
                     !                 one wdm file specified
                     Nbwdm(i) = 1
                     Bwdmnm(i, 1) = Bwdmnm(i, 2)
                     Bwdid(i, 1) = Bwdid(i, 2)
                  ELSE IF (len1 > 0 .AND. len2 > 0) THEN
                     !                 two wdm files specified
                     Nbwdm(i) = 2
                  END IF
                  IF (Bascur == i) THEN
                     !                 the current active basin
                     IF (tbasna(i)/=Basnam(i) .OR. tbasde(i)/=Basdes(i) .OR. tbwdid(i, 1) &
                           & /=Bwdid(i, 1) .OR. tbwdmn(i, 1)/=Bwdmnm(i, 1) .OR. tbwdid(i, 2)/=Bwdid&
                           (i, 2) &
                           & .OR. tbwdmn(i, 2)/=Bwdmnm(i, 2) .OR. tbucip(i)/=Bucipa(i)) THEN
                        !                   we made some changes
                        reinit = 1
                        !                   update wdm file variables to include basin specific
                        ! files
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
                     END IF
                  END IF
               END IF
               i = i + 1
            ELSE IF (cval(1, i) == 4) THEN
               !             drop this line
               retflg = 1
               IF (Nbasin == 1) THEN
                  !               give cant drop message
                  sgrp = 62
                  CALL prntxt(Messfl, Sclu, sgrp)
                  i = i + 1
               ELSE
                  IF (i < Nbasin) THEN
                     !                 move later basins up
                     DO id = i, Nbasin - 1
                        Basnam(id) = Basnam(id + 1)
                        Basdes(id) = Basdes(id + 1)
                        Bucipa(id) = Bucipa(id + 1)
                        Nbwdm(id) = Nbwdm(id + 1)
                        DO iwdm = 1, Mxwdm
                           Bwdid(id, iwdm) = Bwdid(id + 1, iwdm)
                           Bwdmnm(id, iwdm) = Bwdmnm(id + 1, iwdm)
                        END DO
                        cval(1, id) = cval(1, id + 1)
                     END DO
                  END IF
                  !               update number of basins
                  Nbasin = Nbasin - 1
                  IF (Bascur == i) THEN
                     !                 we've just dropped the current active basin
                     Bascur = 1
                     tmpbas = -1
                  ELSE IF (Bascur > i) THEN
                     !                 decrement current basin number
                     Bascur = Bascur - 1
                  END IF
               END IF
            ELSE IF (cval(1, i) == 5) THEN
               !             want to copy this line
               retflg = 1
               Nbasin = Nbasin + 1
               IF (Nbasin <= Mxbasn) THEN
                  !               room for a new basin
                  Basnam(Nbasin) = Basnam(i)
                  Basdes(Nbasin) = Basdes(i)
                  Bucipa(Nbasin) = Bucipa(i)
                  Nbwdm(Nbasin) = Nbwdm(i)
                  DO iwdm = 1, Mxwdm
                     Bwdid(Nbasin, iwdm) = Bwdid(i, iwdm)
                     Bwdmnm(Nbasin, iwdm) = Bwdmnm(i, iwdm)
                  END DO
                  cval(1, Nbasin) = 1
               ELSE
                  !               no room
                  sgrp = 57
                  ival1(1) = Mxbasn
                  CALL pmxtxi(Messfl, Sclu, sgrp, i4, i1, i0, i1, ival1)
                  Nbasin = Mxbasn
               END IF
               i = i + 1
            ELSE
               !             look at the next line
               i = i + 1
            END IF
            IF (i > Nbasin) THEN
               IF (Bascur < 1) THEN
                  !           one and only one basin can be active
                  sgrp = 56
                  CALL prntxt(Messfl, Sclu, sgrp)
                  retflg = 1
               END IF
               EXIT Loop_2_1
            END IF
         END DO Loop_2_1
      END IF
      IF (iret/=1 .OR. retflg/=1) THEN

         !     make previous unavailable
         i = 4
         CALL zstcma(i, i0)

         IF (reinit == 1) THEN
            !       something changed, need to reinitialize system
            CALL zquiet
            sgrp = 52
            CALL pmxcnw(Messfl, Sclu, sgrp, i1, i1, i1, lincnt)
            !       initialize wdm file common block
            CALL wdiini
            !       set wdm files for scenario generator including global names
            sgrp = 54
            CALL wdmset(Messfl, Sclu, sgrp, Mxintv, Mxwdm, Lwdm, Lwdnam, Lwdid, tmpwdm, wdmerr)
            IF (wdmerr == 0) THEN
               !         pass wdm unit number to segment drawing routines
               Wdmsfl = tmpwdm
               CALL inwseg(Wdmsfl)
               !         scan time series directory
               CALL drscan(Wdmsfl, Mxloc, Mxline, Nanal, Adsn, Ucipth, i1, Nloc, Lat, Lng, Lcid)
               !         set class dataset information
               CALL clcnt(nclas)
               DO i = 1, nclas
                  CALL clfdsn(i)
               END DO
               IF (Sactiv > 0) THEN
                  !           clear out status window if old scenario is there
                  i = 2
                  stbuff = " "
                  CALL zstadd(i, stbuff)
                  CALL zquiet
               END IF
               !         reinitialize scenario simulation related flags
               Sactiv = 0
               Unsave = 0
               Jstsav = 0
            ELSE
               !         error opening wdm files, make user fix it
               resp = 1
            END IF
         END IF
         EXIT Loop_1_2
      END IF
   END DO Loop_1_2

END SUBROUTINE sbasin

!

SUBROUTINE prwmap(Messfl, Mxloc, Wdmsfl, Wdmpfl, Mxcov, Pthnam, Brsfg, Nsta, Staid, Lat, Lng, &
      & Locxfg, Mapcov)
   IMPLICIT NONE (TYPE, EXTERNAL)
   INCLUDE 'PMXWIN.INC'
   INCLUDE 'CMAPRM.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxloc
   INTEGER, INTENT(IN) :: Mxcov
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Wdmpfl
   CHARACTER(8), INTENT(IN), DIMENSION(1) :: Pthnam
   INTEGER, INTENT(IN) :: Brsfg
   INTEGER, INTENT(IN) :: Nsta
   INTEGER, INTENT(IN), DIMENSION(Mxloc) :: Staid
   REAL, INTENT(IN), DIMENSION(Mxloc) :: Lat
   REAL, INTENT(IN), DIMENSION(Mxloc) :: Lng
   INTEGER, INTENT(INOUT) :: Locxfg
   INTEGER, INTENT(IN), DIMENSION(Mxcov) :: Mapcov
   !
   ! Local variable declarations
   !
   INTEGER :: aclu, cmptyp, cnum, curmap, i, i0, i1, i2, i4, i8, icnt, inum, iret, iwait, lpth, &
         & mapdev, mapopt, mapwin, nwin, pltwin, resp, retcod, rnum, sbcolr, sclu, sfcolr, &
         & sgrp, ubcolr, ufcolr, zerofg
   INTEGER, DIMENSION(200) :: att1, att2, type
   INTEGER, DIMENSION(2) :: backcl
   INTEGER, DIMENSION(4) :: cval
   INTEGER, DIMENSION(7), SAVE :: drawn
   INTEGER, DIMENSION(8) :: itmp
   REAL :: lsize
   REAL, DIMENSION(500) :: mkdis, mkid, mkx, mky
   INTEGER, DIMENSION(6), SAVE :: modfid
   CHARACTER(8), DIMENSION(1) :: pikpth, winpth
   REAL, DIMENSION(3) :: rval
   REAL, DIMENSION(4, MXWIN) :: windim
   INTEGER, DIMENSION(MXWIN) :: wipeit, wtype
   CHARACTER(48) :: wndnam
   INTEGER, EXTERNAL :: zlntxt
   EXTERNAL animan, anprgt, gepmap, getwin, gpxloc, mapcur, mbkget, mbkput, mdvget, mdvput, &
         & mopget, mopput, mrkmod, pdnplt, prntxt, q1edit, q1init, qgetco, qgetr, qgtcob, qresp, &
         & qsetco, qsetr, qstcob, sgmaps, sspeci, wdllsu, wswloc, zstcma, zwnset, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     map location of stations in buffer

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     MXLOC  - maximum number of stations
   !     WDMSFL - unit number of file containing stations with attr to map,
   !              -1 in scenario generators
   !     WDMPFL - boundary file unit number
   !     MXCOV  - maximum number of available coverages
   !     BRSFG  - browse flag: 1-go to browse screen from map click
   !     NSTA   - number of stations found
   !     PTHNAM - character string of path of options selected to get here
   !     STAID  - data set numbers of stations selected in expert system,
   !              id's of all stations in scenerio generators
   !     LAT    - latitude of station in s.g., dummy in exp sys
   !     LNG    - longitude of station in s.g., dummy in exp sys
   !     LOCXFG - flag indicating that the locations specified have changed
   !              and thus the markers need to be redrawn
   !     MAPCOV - available coverages available
   !              1-state,2-county,3-hydro region,4-hydro acct unit,
   !              5-all hydrography,6-major hydrography,7-MLRA

   !     + + + SAVES + + +

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA drawn/0, 0, 0, 0, 0, 0, 0/
   DATA modfid/0, 0, 0, 0, 0, 0/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   i4 = 4
   i8 = 8

   !     get current map window specs
   CALL getwin(MXWIN, wipeit, mapwin, pltwin, wtype, nwin, windim)
   !     send current map window dimensions to graphics routines
   CALL gpxloc(windim(1, mapwin))

   sclu = 52
   !     set prefix to window names
   CALL zwnsop(i1, Pthnam(1))
   !     length of path name
   lpth = zlntxt(Pthnam(1))

   IF (Locxfg == 1) THEN
      !       location on/offs have changed since last time in, make sure
      !       markers are redrawn
      modfid(6) = 1
      drawn(mapwin) = 0
      Locxfg = 0
   END IF

   mapopt = 1
   !     get map device from common
   CALL mdvget(mapdev)
   Loop_1_3: DO

      !     map spec loop
      !       which map option?
      IF (lpth > 0) THEN
         !         path name available
         wndnam = "Map (" // Pthnam(1)(1:lpth) // "M)"
      ELSE
         !         no pathname
         wndnam = "Map (M)"
      END IF
      CALL zwnset(wndnam)
      sgrp = 20
      CALL qresp(Messfl, sclu, sgrp, mapopt)

      IF (mapopt == 1) THEN
         !         device
         !         make previous available
         i = 4
         CALL zstcma(i, i1)
         sgrp = 21
         IF (lpth > 0) THEN
            !           path name available
            wndnam = "DEvice (" // Pthnam(1)(1:lpth) // "MDe)"
         ELSE
            !           no pathname
            wndnam = "DEvice (MDe)"
         END IF
         CALL zwnset(wndnam)
         CALL qresp(Messfl, sclu, sgrp, mapdev)
         !           map is never already drawn if not to screen
         IF (mapdev > 1) drawn(mapwin) = 0
         !         put map device to common
         CALL mdvput(mapdev)
         !         turn off previous command
         CALL zstcma(i4, i0)
      ELSE IF (mapopt == 2) THEN
         !         coverages to include
         !         make previous available
         i = 4
         CALL zstcma(i, i1)
         sgrp = 41
         IF (lpth > 0) THEN
            !           path name available
            wndnam = "Coverage (" // Pthnam(1)(1:lpth) // "MC)"
         ELSE
            !           no pathname
            wndnam = "Coverage (MC)"
         END IF
         CALL zwnset(wndnam)
         CALL q1init(Messfl, sclu, sgrp)
         CALL qsetco(Mxcov, Mapcov)
         !         get background fill info from common
         CALL mbkget(backcl)
         backcl(1) = backcl(1) + 1
         backcl(2) = backcl(2) + 1
         CALL qstcob(i2, i8, backcl)
         CALL q1edit(iret)
         itmp(1) = Mapcov(1)
         itmp(2) = Mapcov(2)
         itmp(3) = Mapcov(3)
         itmp(4) = Mapcov(4)
         itmp(5) = Mapcov(5)
         itmp(6) = Mapcov(6)
         itmp(7) = backcl(1)
         itmp(8) = backcl(2)
         IF (iret/=2) THEN
            CALL qgetco(Mxcov, Mapcov)
            CALL qgtcob(i2, i8, backcl)
            !             changed background layer, redraw
            IF (backcl(1)/=itmp(7)) drawn(mapwin) = 0
            !             changed background color, redraw
            IF (backcl(2)/=itmp(8)) drawn(mapwin) = 0
            backcl(1) = backcl(1) - 1
            backcl(2) = backcl(2) - 1
            !           put background fill info to common
            CALL mbkput(backcl)
            !             state border color has been changed, redraw on map
            IF (Mapcov(1)/=itmp(1)) modfid(1) = 1
            !             county border color has been changed, redraw on map
            IF (Mapcov(2)/=itmp(2)) modfid(2) = 1
            !             region border color has been changed, redraw on map
            IF (Mapcov(3)/=itmp(3)) modfid(3) = 1
            !             accntg unit color has been changed, redraw on map
            IF (Mapcov(4)/=itmp(4)) modfid(4) = 1
            !             all hydrography color has been changed, redraw on map
            IF (Mapcov(5)/=itmp(5)) modfid(5) = 1
            !             maj hydrography color has been changed, redraw on map
            IF (Mapcov(6)/=itmp(6)) modfid(5) = 1
         END IF
         !         turn off previous command
         CALL zstcma(i4, i0)
      ELSE IF (mapopt == 3) THEN
         !         edit marker type, color
         !         make previous available
         i = 4
         CALL zstcma(i, i1)
         IF (lpth > 0) THEN
            !           path name available
            wndnam = "Marker (" // Pthnam(1)(1:lpth) // "MM)"
         ELSE
            !           no pathname
            wndnam = "Marker (MM)"
         END IF
         CALL zwnset(wndnam)
         CALL mrkmod(Messfl, sclu, iret)
         IF (iret/=2) THEN
            !           redraw markers
            drawn(mapwin) = 0
            modfid(6) = 1
         END IF
         !         turn off previous command
         CALL zstcma(i4, i0)
      ELSE IF (mapopt == 4) THEN
         !         do window screen
         !         what type computer
         CALL anprgt(i1, cmptyp)
         IF (lpth > 0) THEN
            !           path name available
            winpth(1) = Pthnam(1)(1:lpth) // "M"
         ELSE
            !           no pathname
            winpth(1) = "M       "
         END IF
         IF (cmptyp/=1) THEN
            !           not a pc, go ahead
            CALL wswloc(Messfl, winpth)
            !           get current map window specs
            CALL getwin(MXWIN, wipeit, mapwin, pltwin, wtype, nwin, windim)
            !           send window dimensions to graphics routines
            CALL gpxloc(windim(1, mapwin))
         ELSE
            !           pc, multiple windows not supported
            wndnam = "Windows (" // winpth(1)(1:lpth + 1) // "W)"
            CALL zwnset(wndnam)
            sgrp = 27
            CALL prntxt(Messfl, sclu, sgrp)
         END IF
      ELSE IF (mapopt == 5) THEN
         !         edit options appearance
         !         make previous command available
         CALL zstcma(i4, i1)
         IF (lpth > 0) THEN
            !           path name available
            wndnam = "Option (" // Pthnam(1)(1:lpth) // "MO)"
         ELSE
            !           no pathname
            wndnam = "Option (MO)"
         END IF
         CALL zwnset(wndnam)
         sgrp = 55
         CALL q1init(Messfl, sclu, sgrp)
         CALL mopget(lsize, sbcolr, ubcolr, sfcolr, ufcolr)
         cval(1) = sfcolr + 1
         cval(2) = ufcolr + 1
         cval(3) = sbcolr + 1
         cval(4) = ubcolr + 1
         !         clear character fields
         cnum = 4
         CALL qsetco(cnum, cval)
         !         set value of size
         rnum = 1
         rval(1) = lsize
         CALL qsetr(rnum, rval)
         CALL q1edit(resp)
         IF (resp == 1) THEN
            !           user wants to continue
            CALL qgetco(cnum, cval)
            sfcolr = cval(1) - 1
            ufcolr = cval(2) - 1
            sbcolr = cval(3) - 1
            ubcolr = cval(4) - 1
            CALL qgetr(rnum, rval)
            lsize = rval(1)
            !           put function specs back to common
            CALL mopput(lsize, sbcolr, ubcolr, sfcolr, ufcolr)
         END IF
         !         turn off previous command
         CALL zstcma(i4, i0)
      ELSE IF (mapopt == 6) THEN
         !         do pick screen
         IF (lpth > 0) THEN
            !           path name available
            pikpth(1) = Pthnam(1)(1:lpth) // "M"
         ELSE
            !           no pathname
            pikpth(1) = "M       "
         END IF
         CALL sspeci(Messfl, pikpth)
         !         dont know if active subsets changed, so we must redraw markers
         drawn(mapwin) = 0
         modfid(6) = 1
      ELSE IF (mapopt == 7) THEN
         !         specify which set of map specs to use
         CALL sgmaps(Messfl, sclu, Pthnam, drawn(mapwin))
      ELSE IF (mapopt == 8) THEN
         !         specify map animation details
         !         check to see if map segments exist in huc.wdm file
         i = 200
         !         need to call once to clear out previous use of this routine
         CALL wdllsu(Wdmpfl, i1, i, inum, type, att1, att2, retcod)
         CALL wdllsu(Wdmpfl, DSnmaj, i, inum, type, att1, att2, retcod)
         IF (retcod == 0 .AND. inum > 0) THEN
            !           this data set exists, but only do animation if non-zero atts
            icnt = 1
            zerofg = 1
            Loop_2_1: DO
               !             check att1 to see if zero value
               !               found a non-zero value
               IF (att1(icnt)/=0) zerofg = 0
               icnt = icnt + 1
               IF (icnt > inum) THEN
                  !             all zero values, no animation
                  IF (zerofg == 1) retcod = -1
                  EXIT Loop_2_1
               END IF
            END DO Loop_2_1
         END IF
         IF (retcod/=0) THEN
            !           no segments available, tell user
            IF (lpth > 0) THEN
               !             path name available
               wndnam = "Animate (" // Pthnam(1)(1:lpth) // "MA) Problem"
            ELSE
               !             no pathname
               wndnam = "Animate (MA) Problem"
            END IF
            CALL zwnset(wndnam)
            sgrp = 71
            CALL prntxt(Messfl, sclu, sgrp)
         ELSE
            !           do animation specs
            aclu = 64
            CALL animan(Messfl, Wdmpfl, aclu)
         END IF
      ELSE IF (mapopt == 9) THEN
         !         produce the map with no animation
         CALL mapcur(curmap)
         IF (curmap == 0) THEN
            !           no map is active, tell user
            sgrp = 25
            IF (lpth > 0) THEN
               !             path name available
               wndnam = "Draw (" // Pthnam(1)(1:lpth) // "MD) Problem"
            ELSE
               !             no pathname
               wndnam = "Draw (MD) Problem"
            END IF
            CALL zwnset(wndnam)
            CALL prntxt(Messfl, sclu, sgrp)
         ELSE
            !           we have an active map
            IF (wipeit(mapwin) == 1 .AND. mapdev == 1) THEN
               !             window size has been modified, window needs to disappear
               iwait = 0
               CALL pdnplt(mapwin, i1, iwait)
               wipeit(mapwin) = 0
               !             set map drawn flag to zero since map needs to be drawn
               drawn(mapwin) = 0
            END IF
            CALL gepmap(Messfl, sclu, Mxloc, Wdmsfl, Wdmpfl, Mxcov, Brsfg, Nsta, Lat, Lng, Mapcov,&
                  & mapwin, windim, Pthnam(1), i0, Staid, drawn(mapwin), modfid, mkid, mkx, &
                  & mky, mkdis)
         END IF
      ELSE IF (mapopt == 10) THEN
         !         produce the map with animation
         !         check to see if map segments exist in huc.wdm file
         i = 200
         !         need to call once to clear out previous use of this routine
         CALL wdllsu(Wdmpfl, i1, i, inum, type, att1, att2, retcod)
         CALL wdllsu(Wdmpfl, DSnmaj, i, inum, type, att1, att2, retcod)
         IF (retcod == 0 .AND. inum > 0) THEN
            !           this data set exists, but only do animation if non-zero atts
            icnt = 1
            zerofg = 1
            Loop_2_2: DO
               !             check att1 to see if zero value
               !               found a non-zero value
               IF (att1(icnt)/=0) zerofg = 0
               icnt = icnt + 1
               IF (icnt > inum) THEN
                  !             all zero values, no animation
                  IF (zerofg == 1) retcod = -1
                  EXIT Loop_2_2
               END IF
            END DO Loop_2_2
         END IF
         IF (retcod/=0) THEN
            !           no segments available, tell user
            IF (lpth > 0) THEN
               !             path name available
               wndnam = "Produce (" // Pthnam(1)(1:lpth) // "MP) Problem"
            ELSE
               !             no pathname
               wndnam = "Produce (MP) Problem"
            END IF
            CALL zwnset(wndnam)
            sgrp = 71
            CALL prntxt(Messfl, sclu, sgrp)
         ELSE
            !           we have map segments, go ahead
            CALL mapcur(curmap)
            IF (curmap == 0) THEN
               !             no map is active, tell user
               sgrp = 25
               IF (lpth > 0) THEN
                  !               path name available
                  wndnam = "Produce (" // Pthnam(1)(1:lpth) // "MP) Problem"
               ELSE
                  !               no pathname
                  wndnam = "Produce (MP) Problem"
               END IF
               CALL zwnset(wndnam)
               CALL prntxt(Messfl, sclu, sgrp)
            ELSE
               !             we have an active map
               IF (wipeit(mapwin) == 1 .AND. mapdev == 1) THEN
                  !               window size has been modified, window needs to disappear
                  iwait = 0
                  CALL pdnplt(mapwin, i1, iwait)
                  wipeit(mapwin) = 0
                  !               set map drawn flag to zero since map needs to be drawn
                  drawn(mapwin) = 0
               END IF
               modfid(5) = 1
               CALL gepmap(Messfl, sclu, Mxloc, Wdmsfl, Wdmpfl, Mxcov, Brsfg, Nsta, Lat, Lng, &
                     & Mapcov, mapwin, windim, Pthnam(1), i1, Staid, drawn(mapwin), modfid, &
                     & mkid, mkx, mky, mkdis)
            END IF
         END IF
      END IF
      IF (mapopt >= 11) EXIT Loop_1_3
   END DO Loop_1_3

END SUBROUTINE prwmap


SUBROUTINE sgmaps(Messfl, Sclu, Pthnam, Drawn)
   IMPLICIT NONE (TYPE, EXTERNAL)
   INCLUDE 'PMXMAP.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(8), DIMENSION(1) :: Pthnam
   INTEGER, INTENT(OUT) :: Drawn
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(2) :: backcl, clen, mnsel, opval
   REAL, DIMENSION(MXMAP) :: basex, basey, lgsize, mpnmsz
   CHARACTER(64), DIMENSION(MXMAP) :: basnam
   CHARACTER(1) :: blnk
   INTEGER :: cbas, cnum, curmap, i, i0, i1, i4, i6, i8, id, intact, iret, lpth, mapbrd, mapdev, &
         & mapid, nmaps, oplen, ops, retflg, sbcolr, sfcolr, sgrp, tlen, ubcolr, ufcolr
   CHARACTER(8), DIMENSION(MXMAP) :: cmsid
   CHARACTER(1), DIMENSION(56) :: ctxt
   INTEGER, DIMENSION(6, MXMAP) :: cval
   INTEGER, DIMENSION(4) :: cval1
   INTEGER, DIMENSION(1) :: ival1
   INTEGER, DIMENSION(MXMAP) :: legcol, legflg, mpnmcl, mpnmfg
   REAL :: lsize, r0
   REAL, DIMENSION(2, MXMAP) :: rlat, rlng
   REAL, DIMENSION(8) :: rtmp
   REAL, DIMENSION(4, MXMAP) :: rval
   CHARACTER(1), DIMENSION(8, MXMAP) :: tbuff
   CHARACTER(48) :: wndnam
   INTEGER, EXTERNAL :: zlntxt
   EXTERNAL carvar, curput, cvarar, mapadd, mapdel, mapget, mapput, pmxtxi, prntxt, q1edit, &
         & q1init, q2edit, q2gtco, q2init, q2sctf, q2setr, q2stco, qgetct, qgetop, qgetr, qgtcob,&
         & qsetct, qsetop, qsetr, qstcob, zipc, zipi, zipr, zstcma, zwnset, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     specify active map and set specifications

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - screen cluster
   !     PTHNAM - character string of path of options selected to get here
   !     DRAWN  - map drawn flag

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1
   i6 = 6
   i0 = 0
   i8 = 8
   i4 = 4
   r0 = 0.0
   blnk = " "

   !     make previous available
   i = 4
   CALL zstcma(i, i1)

   !     set prefix to window names
   CALL zwnsop(i1, Pthnam(1))
   !     length of path name
   lpth = zlntxt(Pthnam(1))
   Loop_1_2: DO

      !       assume wont need to return to this screen
      retflg = 0
      !       get details for individual maps
      CALL mapget(MXMAP, nmaps, mapdev, mapbrd, intact, mpnmfg, mpnmcl, sfcolr, ufcolr, sbcolr, &
            & ubcolr, backcl, mpnmsz, rlat, rlng, lsize, curmap, basnam, legflg, basey, basex,&
            & lgsize, legcol, cmsid)
      !       clear screen buffer arrays
      CALL zipi(6 * nmaps, i0, cval)
      CALL zipr(4 * nmaps, r0, rval)
      CALL zipc(8 * nmaps, blnk, tbuff)
      DO i = 1, nmaps
         !         fill in screen for each map set
         cval(1, i) = 1
         cval(2, i) = 1
         IF (curmap/=i) THEN
            !           not active, set to inactive
            cval(3, i) = 1
         ELSE
            !           active, set that way
            cval(3, i) = 2
         END IF
         cval(4, i) = 0
         cval(5, i) = legflg(i) + 1
         cval(6, i) = mpnmfg(i) + 1
         rval(1, i) = rlat(2, i)
         rval(2, i) = rlat(1, i)
         rval(3, i) = rlng(2, i)
         rval(4, i) = rlng(1, i)
         CALL cvarar(i8, cmsid(i), i8, tbuff(1, i))
      END DO
      cnum = 6
      IF (lpth > 0) THEN
         !         path name available
         wndnam = "Specify (" // Pthnam(1)(1:lpth) // "MS)"
      ELSE
         !         no pathname
         wndnam = "Specify (MS)"
      END IF
      CALL zwnset(wndnam)
      sgrp = 22
      CALL q2init(Messfl, Sclu, sgrp)
      CALL q2setr(i4, nmaps, rval)
      CALL q2stco(i6, nmaps, cval)
      CALL q2sctf(i4, i8, nmaps, tbuff)
      CALL q2edit(nmaps, iret)
      IF (iret == 1) THEN
         !         accept
         CALL q2gtco(i6, nmaps, cval)
         mapid = nmaps
         i = 1
         Loop_2_1: DO
            !           check each map set for action desired, active/inactive
            IF (cval(1, i) == 2) THEN
               !             this map set is active, set it that way
               curmap = i
               retflg = 1
               i = i + 1
            ELSE IF (cval(1, i) == 3) THEN
               !             modify this map set
               retflg = 1
               sgrp = 23
               IF (lpth > 0) THEN
                  !               path name available
                  wndnam = "Modify (" // Pthnam(1)(1:lpth) // "MSM)"
               ELSE
                  !               no pathname
                  wndnam = "Modify (MSM)"
               END IF
               CALL zwnset(wndnam)
               CALL q1init(Messfl, Sclu, sgrp)
               !             set real fields
               rtmp(1) = rlat(2, i)
               rtmp(2) = rlat(1, i)
               rtmp(3) = rlng(2, i)
               rtmp(4) = rlng(1, i)
               rtmp(5) = mpnmsz(i)
               rtmp(6) = lgsize(i)
               rtmp(7) = basex(i)
               rtmp(8) = basey(i)
               CALL qsetr(i8, rtmp)
               !             set option fields
               ops = 2
               oplen = 2
               mnsel(1) = 1
               mnsel(2) = 1
               !             set initial values on screen
               IF (mpnmfg(i) == 1) THEN
                  !               map title on
                  opval(1) = 1
               ELSE
                  !               map title off
                  opval(1) = 2
               END IF
               IF (legflg(i) == 1) THEN
                  !               legend on
                  opval(2) = 1
               ELSE
                  !               legend off
                  opval(2) = 2
               END IF
               !             set option fields
               CALL qsetop(ops, oplen, mnsel, mnsel, opval)
               !             clear character field for map id and title
               tlen = 48
               blnk = " "
               clen(1) = 8
               clen(2) = 40
               CALL zipc(tlen, blnk, ctxt)
               CALL cvarar(clen(1), cmsid(i), clen(1), ctxt(1))
               CALL cvarar(clen(2), basnam(i), clen(2), ctxt(9))
               cnum = 2
               CALL qsetct(cnum, clen, tlen, ctxt)
               !             set value of title color
               cnum = 4
               cval1(1) = 0
               cval1(2) = 0
               cval1(3) = mpnmcl(i) + 1
               cval1(4) = legcol(i) + 1
               cbas = 1
               CALL qstcob(cnum, cbas, cval1)
               CALL q1edit(iret)
               IF (iret/=2) THEN
                  !               user wants to continue
                  CALL qgetr(i8, rtmp)
                  IF ((abs(rtmp(1) - rlat(2, i)) > 0.01) .OR. (abs(rtmp(2) - rlat(1, i)) > 0.01) &
                        .OR. &
                        & (abs(rtmp(3) - rlng(2, i)) > 0.01) .OR. (abs(rtmp(4) - rlng(1, i)) > 0.01&
                        )) THEN
                     !                 at least one boundary has changed, need to redraw
                     rlat(2, i) = rtmp(1)
                     rlat(1, i) = rtmp(2)
                     rlng(2, i) = rtmp(3)
                     rlng(1, i) = rtmp(4)
                  END IF
                  mpnmsz(i) = rtmp(5)
                  lgsize(i) = rtmp(6)
                  basex(i) = rtmp(7)
                  basey(i) = rtmp(8)
                  !               read options selected
                  CALL qgetop(oplen, opval)
                  cnum = 2
                  CALL qgetct(cnum, clen, tlen, ctxt)
                  CALL carvar(clen(1), ctxt(1), clen(1), cmsid(i))
                  CALL carvar(clen(2), ctxt(9), clen(2), basnam(i))
                  cnum = 4
                  CALL qgtcob(cnum, cbas, cval1)
                  mpnmcl(i) = cval1(3) - 1
                  legcol(i) = cval1(4) - 1
                  IF (opval(1) == 1) THEN
                     !                 yes, user wants title
                     mpnmfg(i) = 1
                  ELSE IF (opval(1) == 2) THEN
                     !                 no, user doesnt want title
                     mpnmfg(i) = 0
                  END IF
                  IF (opval(2) == 1) THEN
                     !                 yes, user wants legend
                     legflg(i) = 1
                  ELSE IF (opval(2) == 2) THEN
                     !                 no, user doesnt want legend
                     legflg(i) = 0
                  END IF
                  !               put map specs back to common
                  CALL mapput(i, mpnmfg(i), mpnmcl(i), mpnmsz(i), rlat(1, i), rlat(2, i), rlng(1, i&
                        ),&
                        & rlng(2, i), basnam(i), legflg(i), basey(i), basex(i), lgsize(i), &
                        & legcol(i), cmsid(i))
               END IF
               i = i + 1
            ELSE IF (cval(1, i) == 4) THEN
               !             drop this map set
               retflg = 1
               IF (nmaps <= 1) THEN
                  !               can't drop if only one, tell user
                  sgrp = 24
                  IF (lpth > 0) THEN
                     !                 path name available
                     wndnam = "Drop (" // Pthnam(1)(1:lpth) // "MSD)"
                  ELSE
                     !                 no pathname
                     wndnam = "Drop (MSD)"
                  END IF
                  CALL zwnset(wndnam)
                  CALL prntxt(Messfl, Sclu, sgrp)
                  i = i + 1
               ELSE
                  CALL mapdel(i)
                  nmaps = nmaps - 1
                  mapid = mapid - 1
                  IF (nmaps >= i) THEN
                     !                 there are more lines to follow, move actions up
                     DO id = i, nmaps
                        cval(1, id) = cval(1, id + 1)
                     END DO
                  END IF
                  IF (curmap == i) THEN
                     !                 dropped active map, make first active
                     curmap = 1
                  ELSE IF (curmap > i) THEN
                     !                 need to decrement current active map
                     curmap = curmap - 1
                  END IF
               END IF
            ELSE IF (cval(1, i) == 5) THEN
               !             want to copy this map set
               retflg = 1
               CALL mapadd(i, i1, mapid)
               IF (mapid == 0) THEN
                  !               no room for a new map line, tell user
                  sgrp = 26
                  IF (lpth > 0) THEN
                     !                 path name available
                     wndnam = "Copy (" // Pthnam(1)(1:lpth) // "MSC) Problem"
                  ELSE
                     !                 no pathname
                     wndnam = "Copy (MSC) Problem"
                  END IF
                  CALL zwnset(wndnam)
                  ival1(1) = MXMAP
                  CALL pmxtxi(Messfl, Sclu, sgrp, i8, i1, i0, i1, ival1)
               END IF
               i = i + 1
            ELSE
               !             look at the next map set
               i = i + 1
            END IF
            IF (i > nmaps) THEN
               !         put current map to common
               CALL curput(curmap)
               EXIT Loop_2_1
            END IF
         END DO Loop_2_1
      END IF
      IF (iret/=1 .OR. retflg/=1) THEN

         !     make previous unavailable
         i = 4
         CALL zstcma(i, i0)
         !     may have changed something, force redraw
         Drawn = 0
         EXIT Loop_1_2
      END IF
   END DO Loop_1_2

END SUBROUTINE sgmaps


SUBROUTINE mrkmod(Messfl, Sclu, Iret)
   IMPLICIT NONE (TYPE, EXTERNAL)
   INCLUDE 'PMXCLS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Iret
   !
   ! Local variable declarations
   !
   INTEGER :: cnum, i, i1, i8, ilen, imrk, isel, itmp, iuns, j, nclas, sgrp
   INTEGER, DIMENSION(7, 3, MXCLAS) :: cval
   INTEGER, DIMENSION(MXCLAS) :: ival
   REAL, DIMENSION(MXCLAS) :: msizf
   REAL, DIMENSION(1, MXCLAS) :: rval
   CHARACTER(1), DIMENSION(8) :: strn1
   CHARACTER(8) :: strng
   CHARACTER(1), DIMENSION(80, MXCLAS) :: tbuff
   CHARACTER(80) :: tmpbuf
   EXTERNAL clcnt, clget, clgetg, clput, clputg, ggtglv, qrescx, zgtret
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     edit marker information

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - cluster containing screen info
   !     IRET   - return code from screen

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCE + + +
   EQUIVALENCE(strn1, strng)

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   sgrp = 51
   i1 = 1
   i8 = 8
   cnum = 7

   CALL clcnt(nclas)
   DO i = 1, nclas
      tmpbuf = " "
      CALL clget(i, tmpbuf(1:8), tmpbuf(9:16), tmpbuf(17:24), itmp)
      IF (tmpbuf(1:8) == "        ") tmpbuf(1:8) = "<all>   "
      IF (tmpbuf(9:16) == "        ") tmpbuf(9:16) = "<all>   "
      IF (tmpbuf(17:24) == "        ") tmpbuf(17:24) = "<all>   "
      IF (itmp == 1) THEN
         tmpbuf(25:28) = "YES "
      ELSE
         tmpbuf(25:28) = "NO  "
      END IF
      CALL clgetg(i, imrk, iuns, isel, msizf(i))
      strng = "?SYMBOL"
      CALL ggtglv(i8, imrk + 1, strn1, ilen)
      tmpbuf(29:36) = strng
      tmpbuf(37:42) = "      "
      strng = "?COLOR"
      CALL ggtglv(i8, isel + 1, strn1, ilen)
      tmpbuf(43:50) = strng
      strng = "?COLOR"
      CALL ggtglv(i8, iuns + 1, strn1, ilen)
      tmpbuf(51:58) = strng
      READ(tmpbuf, 99001)(tbuff(j, i), j = 1, 80)
      !       set marker size for this class
      rval(1, i) = msizf(i)
   END DO
   CALL qrescx(Messfl, Sclu, sgrp, i1, i1, cnum, nclas, i1, ival, rval, cval, tbuff)
   CALL zgtret(Iret)
   IF (Iret/=2) THEN
      DO i = 1, nclas
         IF (cval(4, 1, i) == 2) THEN
            !           active
            itmp = 1
         ELSE
            !           not active
            itmp = 0
         END IF
         WRITE(tmpbuf, 99001)(tbuff(j, i), j = 1, 80)
         IF (tmpbuf(1:8) == "<all>   ") tmpbuf(1:8) = "        "
         IF (tmpbuf(9:16) == "<all>   ") tmpbuf(9:16) = "        "
         IF (tmpbuf(17:24) == "<all>   ") tmpbuf(17:24) = "        "
         CALL clput(i, tmpbuf(1:8), tmpbuf(9:16), tmpbuf(17:24), itmp)
         !           marker size changed
         IF ((abs(rval(1, i) - msizf(i))) > 0.01) msizf(i) = rval(1, i)
         CALL clputg(i, cval(5, 1, i) - 1, cval(7, 1, i) - 1, cval(6, 1, i) - 1, msizf(i))
      END DO
   END IF

   !     + + + READ FORMATS + + +
   99001 FORMAT(80A1)

END SUBROUTINE mrkmod


SUBROUTINE gepmap(Messfl, Sclu, Mxsta, Wdmsfl, Wdmpfl, Mxcov, Brsfg, Nsta, Lat, Lng, Mapcov, &
      & Window, Windim, Pthnam, Doanim, Staid, Drawn, Modfid, Mkid, Mkx, Mky, Mkdis)
   USE, INTRINSIC :: iso_fortran_env, ONLY:&
         REAL64
   IMPLICIT NONE (TYPE, EXTERNAL)
   INCLUDE 'PMXCLS.INC'
   INCLUDE 'CMAPRM.INC'
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: POPCNT = 5, MXDSN = 500
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxsta
   INTEGER, INTENT(IN) :: Mxcov
   INTEGER :: Nsta
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Wdmsfl
   INTEGER :: Wdmpfl
   INTEGER :: Brsfg
   REAL, INTENT(IN), DIMENSION(Mxsta) :: Lat
   REAL, INTENT(IN), DIMENSION(Mxsta) :: Lng
   INTEGER, INTENT(IN), DIMENSION(Mxcov) :: Mapcov
   INTEGER :: Window
   REAL, DIMENSION(4, 7) :: Windim
   CHARACTER(8), DIMENSION(1) :: Pthnam
   INTEGER, INTENT(IN) :: Doanim
   INTEGER, DIMENSION(Nsta) :: Staid
   INTEGER, INTENT(INOUT) :: Drawn
   INTEGER, DIMENSION(6) :: Modfid
   REAL, INTENT(INOUT), DIMENSION(Mxsta) :: Mkid
   REAL, DIMENSION(Mxsta) :: Mkx
   REAL, DIMENSION(Mxsta) :: Mky
   REAL, DIMENSION(Mxsta) :: Mkdis
   !
   ! Local variable declarations
   !
   INTEGER :: actflg, albx, alby, at1, at2, clickd, cmptyp, devfil, dsn, fillit, hancnt, i, i0, &
         & i1, i2, i6, iact, ians, iclos, iclr, icol, ifil, imet, inpt, intact, iret, isty, &
         & iwait, j, jclr, k, l, ldevcd, legflg, lpth, mapbrd, mapdev, mapnum, mclr, mpnmcl, &
         & mpnmfg, mtyp, nclact, nclas, ncoli, ndsn, newmap, pltcnt, resp, sgrp, storfg, &
         & tmploc, winact, zoomed
   INTEGER, DIMENSION(MXDSN) :: adsn, mkstat
   INTEGER, DIMENSION(2) :: backcl
   REAL :: basex, basey, bmsize, lgsize, mpnmsz, msizf, rxdc, rydc, txmax, txmin, txpage, txphys, &
         & tymax, tymin, typage, typhys, xyout
   CHARACTER(64) :: basnam
   INTEGER, DIMENSION(MXCLAS) :: clact
   CHARACTER(8) :: con, loc, sen
   REAL(KIND=REAL64) :: dalbx, dalby, dlat, dlng, dxmax, dxmin, dymax, dymin
   INTEGER, DIMENSION(3) :: mapmrk
   REAL, DIMENSION(MXCLAS) :: msiz
   INTEGER, DIMENSION(POPCNT), SAVE :: optid
   CHARACTER(5), DIMENSION(POPCNT), SAVE :: optnam
   REAL, DIMENSION(1) :: px, py
   INTEGER, DIMENSION(MXDSN, MXCLAS) :: staloc
   REAL, DIMENSION(2) :: trlat, trlng
   CHARACTER(48) :: wndnam
   INTEGER, EXTERNAL :: zlntxt
   EXTERNAL calll1, clcnt, clfdsn, clgdsn, clget, clgetg, cllal1, dnpltw, gedopt, gelegd, gemadr, &
         & gemagt, getitl, gmark1, gpinit, gsetmp, gspmci, mapadd, mapcur, mapseg, mapspa, &
         & mbkget, mbrget, mdvget, minget, mlgget, mllget, mllput, mnmget, msetup, pdnplt, &
         & pltxxx, pmxcnw, prntxi, qresp, tsdsac, tsdsas, tsdslc, zipi, zquiet, zwnset, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     produce a map

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - cluster containing status messages
   !     MXSTA  - maximum number of stations
   !     BRSFG  - browse flag: 1-go to browse screen from map click
   !     WDMSFL - unit number of file containing stations with attr to map
   !     WDMPFL - boundary file unit number
   !     MXCOV  - maximum number of available coverages
   !     NSTA   - number of stations found
   !     LAT    - latitude of station in s.g., dummy in exp sys
   !     LNG    - longitude of station in s.g., dummy in exp sys
   !     MAPCOV - available coverages available
   !              1-state,2-county,3-hydro region,4-hydro acct unit,
   !              5-all hydrography,6-all hydrography,7-MLRA
   !     PTHNAM - character string of path of options selected to get here
   !     MKID   - marker id
   !     MKX    - marker X coordinate
   !     MKY    - marker Y coordinate
   !     MKDIS  - marker distance from current pick point
   !     STAID  - data set numbers of stations selected in expert system,
   !              id's of all stations in scenerio generators
   !     WINDOW - currently active map window
   !     WINDIM - array of window dimensions and locations
   !     DRAWN  - map drawn flag - 1-has been drawn here already,0-not drawn yet
   !     MODFID - flag indicating that one item of map has been modified
   !              (1)-state bndrys, (2)-county bndrys, (3)-region bndrys,
   !              (4)-accntg units, (5)-hydrography,   (6)-markers
   !     DOANIM - do animation flag

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSIC + + +

   !     + + + EXTERNALS + + +
   !     EXTERNAL    STALCA

   !     + + + DATA INITIALIZATIONS + + +
   DATA optnam/"Selct", "Draw", "Zoom", "Full", "Retrn"/
   DATA optid/ -1, -2, -3, -4, -5/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   i6 = 6

   !     set prefix to window names
   CALL zwnsop(i1, Pthnam(1))
   !     length of path name
   lpth = zlntxt(Pthnam(1))

   !     get current map number
   CALL mapcur(mapnum)

   !     initialize plot common
   CALL gpinit
   !     set device code, etc.
   CALL mdvget(mapdev)
   CALL pltxxx(mapdev, Window, Windim(1, Window), devfil, ldevcd, cmptyp, winact, pltcnt)

   bmsize = 1.0
   WRITE(99, *) "befor MSETUP"
   !     activate workstation
   CALL msetup(mapdev, ldevcd, winact, Windim, bmsize, iret, iwait, imet)
   WRITE(99, *) "after MSETUP:", iret, iwait, imet

   !     force use of user spec boundary
   ians = -4
   zoomed = 0
   Loop_1_1: DO
      !     map draw loop
      WRITE(99, *) "** MAP DRAW LOOP **", ians
      IF (zoomed/=1) THEN
         !         not just zoomed
         CALL mllget(mapnum, trlat, trlng)
         !         get map border from common
         CALL mbrget(mapbrd)
         !         figure out display space coordinates
         CALL mapspa(mapbrd, Nsta, Wdmsfl, Staid, trlat, trlng, txmin, txmax, tymin, tymax)
      END IF
      !       adapt boundary for gks routines
      txphys = txmin
      txpage = txmax - txmin
      typhys = tymin
      typage = tymax - tymin
      !       open workstation
      IF (mapdev > 1 .OR. cmptyp == 5) THEN
         !         status to hard copy device
         sgrp = 68
         IF (lpth > 0) THEN
            !           path name available
            wndnam = "Draw (" // Pthnam(1)(1:lpth) // "MD) Status"
         ELSE
            !           no pathname
            wndnam = "Draw (MD) Status"
         END IF
         CALL zwnset(wndnam)
         CALL pmxcnw(Messfl, Sclu, sgrp, 50, 1, 1, i)
      END IF
      WRITE(99, *) "befor GSETMP:", ldevcd
      WRITE(99, *) "             ", txphys, typhys, txpage, typage
      CALL gsetmp(txphys, typhys, txpage, typage, ldevcd, winact, Drawn, xyout, ncoli, rxdc, rydc,&
            & inpt)
      !       find out if map interaction is on
      CALL minget(intact)
      WRITE(99, *) "after GSETMP:", ncoli, inpt, intact
      WRITE(99, *) "             ", xyout, rxdc, rydc

      !       get background fill info from common
      CALL mbkget(backcl)
      fillit = backcl(1)

      DO j = 1, 2
         !         do 2 passes, first to do filled areas, then lines

         IF ((fillit == 2 .AND. j == 1) .OR. (j == 2)) THEN
            !           get here on first pass if want to fill or 2nd pass if no fill
            IF (Mapcov(2) > 1 .AND. (Modfid(2) == 1 .OR. Drawn == 0)) THEN
               !             draw counties
               WRITE(99, *) "about to draw counties", Mapcov(2)
               IF (mapdev > 1 .OR. cmptyp == 5) THEN
                  !               status to hard copy device
                  sgrp = 67
                  IF (lpth > 0) THEN
                     !                 path name available
                     wndnam = "Draw (" // Pthnam(1)(1:lpth) // "MD) Status"
                  ELSE
                     !                 no pathname
                     wndnam = "Draw (MD) Status"
                  END IF
                  CALL zwnset(wndnam)
                  CALL pmxcnw(Messfl, Sclu, sgrp, 50, 1, 1, i)
               END IF
               jclr = Mapcov(2) - 1
               at2 = 0
               at1 = 0
               IF (backcl(1) == 2 .AND. j == 1) THEN
                  !               want to shade in counties
                  iclr = backcl(2)
                  ifil = 1
                  isty = -2
               ELSE
                  iclr = 0
                  ifil = 0
                  isty = 0
               END IF
               CALL gemadr(Wdmpfl, DSncou, at1, at2, jclr, iclr, ifil, isty)
            END IF
         END IF

         IF ((fillit == 1 .AND. j == 1) .OR. (j == 2)) THEN
            IF (Mapcov(1) > 1 .AND. (Modfid(1) == 1 .OR. Drawn == 0)) THEN
               !             draw states
               WRITE(99, *) "about to draw states", Mapcov(1)
               IF (mapdev > 1 .OR. cmptyp == 5) THEN
                  !               status to hard copy device
                  sgrp = 63
                  IF (lpth > 0) THEN
                     !                 path name available
                     wndnam = "Draw (" // Pthnam(1)(1:lpth) // "MD) Status"
                  ELSE
                     !                 no pathname
                     wndnam = "Draw (MD) Status"
                  END IF
                  CALL zwnset(wndnam)
                  CALL pmxcnw(Messfl, Sclu, sgrp, 50, 1, 1, i)
               END IF
               jclr = Mapcov(1) - 1
               dsn = 100
               at2 = 0
               at1 = 0
               IF (backcl(1) == 1 .AND. j == 1) THEN
                  !               want to shade in states
                  iclr = backcl(2)
                  ifil = 1
                  isty = -2
               ELSE
                  iclr = 0
                  ifil = 0
                  isty = 0
               END IF
               CALL gemadr(Wdmpfl, dsn, at1, at2, jclr, iclr, ifil, isty)
            END IF
         END IF

         IF ((fillit == 4 .AND. j == 1) .OR. (j == 2)) THEN
            IF (Mapcov(4) > 1 .AND. (Modfid(4) == 1 .OR. Drawn == 0)) THEN
               !             draw accounting units
               WRITE(99, *) "about to draw acct units", Mapcov(4)
               IF (mapdev > 1 .OR. cmptyp == 5) THEN
                  !               status to hard copy device
                  sgrp = 61
                  IF (lpth > 0) THEN
                     !                 path name available
                     wndnam = "Draw (" // Pthnam(1)(1:lpth) // "MD) Status"
                  ELSE
                     !                 no pathname
                     wndnam = "Draw (MD) Status"
                  END IF
                  CALL zwnset(wndnam)
                  CALL pmxcnw(Messfl, Sclu, sgrp, 50, 1, 1, i)
               END IF
               jclr = Mapcov(4) - 1
               at1 = 0
               at2 = 0
               IF (backcl(1) == 4 .AND. j == 1) THEN
                  !               want to shade in accnting units
                  iclr = backcl(2)
                  ifil = 1
                  isty = -2
               ELSE
                  iclr = 0
                  ifil = 0
                  isty = 0
               END IF
               CALL gemadr(Wdmpfl, DSnacu, at1, at2, jclr, iclr, ifil, isty)
            END IF
         END IF

         IF ((fillit == 3 .AND. j == 1) .OR. (j == 2)) THEN
            IF (Mapcov(3) > 1 .AND. (Modfid(3) == 1 .OR. Drawn == 0)) THEN
               !             draw regions
               WRITE(99, *) "about to draw regions", Mapcov(3)
               IF (mapdev > 1 .OR. cmptyp == 5) THEN
                  !               status to hard copy device
                  sgrp = 62
                  IF (lpth > 0) THEN
                     !                 path name available
                     wndnam = "Draw (" // Pthnam(1)(1:lpth) // "MD) Status"
                  ELSE
                     !                 no pathname
                     wndnam = "Draw (MD) Status"
                  END IF
                  CALL zwnset(wndnam)
                  CALL pmxcnw(Messfl, Sclu, sgrp, 50, 1, 1, i)
               END IF
               jclr = Mapcov(3) - 1
               dsn = 300
               at1 = 0
               at2 = 0
               IF (backcl(1) == 3 .AND. j == 1) THEN
                  !               want to shade in hydro regions
                  iclr = backcl(2)
                  ifil = 1
                  isty = -2
               ELSE
                  iclr = 0
                  ifil = 0
                  isty = 0
               END IF
               CALL gemadr(Wdmpfl, dsn, at1, at2, jclr, iclr, ifil, isty)
            END IF
         END IF

         IF (Mapcov(5) > 1 .AND. (Modfid(5) == 1 .OR. Drawn == 0)) THEN
            !           draw all hydrography
            WRITE(99, *) "about to draw all hydrography", Mapcov(5)
            IF (mapdev > 1 .OR. cmptyp == 5) THEN
               !             status to hard copy device
               sgrp = 64
               IF (lpth > 0) THEN
                  !               path name available
                  wndnam = "Draw (" // Pthnam(1)(1:lpth) // "MD) Status"
               ELSE
                  !               no pathname
                  wndnam = "Draw (MD) Status"
               END IF
               CALL zwnset(wndnam)
               CALL pmxcnw(Messfl, Sclu, sgrp, 50, 1, 1, i)
            END IF
            jclr = Mapcov(5) - 1
            at1 = 0
            at2 = 0
            IF (j == 1) THEN
               !             try to shade in hydrography
               iclr = jclr
               ifil = 1
               isty = -2
            ELSE
               !             just draw lines
               iclr = 0
               ifil = 0
               isty = 0
            END IF
            CALL gemadr(Wdmpfl, DSnall, at1, at2, jclr, iclr, ifil, isty)
         END IF

         IF (Mapcov(6) > 1 .AND. (Modfid(5) == 1 .OR. Drawn == 0)) THEN
            !           draw major hydrography
            WRITE(99, *) "about to draw maj hydrography", Mapcov(6)
            IF (mapdev > 1 .OR. cmptyp == 5) THEN
               !             status to hard copy device
               sgrp = 64
               IF (lpth > 0) THEN
                  !               path name available
                  wndnam = "Draw (" // Pthnam(1)(1:lpth) // "MD) Status"
               ELSE
                  !               no pathname
                  wndnam = "Draw (MD) Status"
               END IF
               CALL zwnset(wndnam)
               CALL pmxcnw(Messfl, Sclu, sgrp, 50, 1, 1, i)
            END IF
            jclr = Mapcov(6) - 1
            at1 = 0
            at2 = 0
            IF (j == 1) THEN
               !             try to shade in hydrography
               iclr = jclr
               ifil = 1
               isty = -2
            ELSE
               !             just draw lines
               iclr = 0
               ifil = 0
               isty = 0
            END IF
            CALL gemadr(Wdmpfl, DSnmaj, at1, at2, jclr, iclr, ifil, isty)
            !             animation wanted
            IF (Doanim == 1 .AND. j == 2) CALL mapseg(Messfl, Sclu, Wdmpfl, DSnmaj)
         END IF

      END DO

      IF (Modfid(6) == 1 .OR. Drawn == 0) THEN
         hancnt = 0
         !         station markers
         WRITE(99, *) "before draw markers:", Nsta
         IF (intact > 0) THEN
            !           save space for option handles
            j = Mxsta - POPCNT
         ELSE
            !           no interaction with user, dont save space
            j = Mxsta
         END IF
         !         what classes are active?
         CALL clcnt(nclas)
         nclact = 0
         DO i = 1, nclas
            CALL clget(i, sen, loc, con, iact)
            IF (iact == 1) THEN
               !             this class is active
               nclact = nclact + 1
               clact(nclact) = i
            END IF
         END DO
         IF (nclact > 0) THEN
            !           some active classes to draw
            DO k = 1, nclact
               !             marker stuff
               CALL clgetg(clact(k), mapmrk(1), mapmrk(3), mapmrk(2), msizf)

               WRITE(99, *)
               WRITE(99, *) "map marker type, colors:", mapmrk

               !             get number of data sets in this class
               CALL clgdsn(clact(k), MXDSN, i0, ndsn, adsn)
               DO i = 1, ndsn
                  !               get location associated with each data set in class
                  CALL tsdslc(adsn(i), staloc(i, clact(k)))
                  !                IF (MKSTAT(I).LT.1) THEN
                  !                 in expert system, need to read lat/lng from .wdm file
                  !                  CALL STALCA (WDMSFL,STALOC(I),
                  !     M                         ALBX,ALBY)
                  !                ELSE IF (MKSTAT(I).GE.1) THEN
                  !                 in sen gen, already have lat/lng, need to get albers
                  dlat = Lat(staloc(i, clact(k)))
                  dlng = -Lng(staloc(i, clact(k)))
                  CALL cllal1(dlat, dlng, dalbx, dalby)
                  albx = dalbx
                  alby = dalby
                  !                END IF
                  !               look to see if this handle has been stored
                  storfg = 0
                  IF (hancnt > 0) THEN
                     DO l = 1, hancnt
                        !                     already stored, flag it
                        IF (int(Mkid(l)) == staloc(i, clact(k))) storfg = 1
                     END DO
                  END IF
                  px(1) = float(albx)
                  py(1) = float(alby)
                  IF (storfg == 0) THEN
                     !                 we need to store this handle
                     hancnt = hancnt + 1
                     Mkid(hancnt) = staloc(i, clact(k))
                     !                 WRITE (99,*) 'handle:',HANCNT,STALOC(I),ALBX,ALBY
                     !                 x position
                     Mkx(hancnt) = px(1)
                     !                 y position
                     Mky(hancnt) = py(1)
                  END IF
                  !               get correct status for this marker
                  mkstat(staloc(i, clact(k))) = 2
                  DO l = 1, ndsn
                     !                 check all data sets at this location to see if on
                     CALL tsdslc(adsn(l), tmploc)
                     IF (tmploc == staloc(i, clact(k))) THEN
                        !                   this location, see if selected
                        CALL tsdsac(adsn(l), actflg)
                        IF (actflg == 1) mkstat(staloc(i, clact(k))) = 1
                     END IF
                  END DO

                  !               get correct marker color
                  IF (mkstat(staloc(i, clact(k))) == 1) THEN
                     !                 marker should show up as selected
                     mclr = 2
                  ELSE IF (mkstat(staloc(i, clact(k))) == 2) THEN
                     !                 marker should show up as unselected
                     mclr = 3
                  END IF

                  !               marker size (world coords)
                  msiz(k) = (tymax - tymin) * bmsize * msizf / 50
                  mtyp = mapmrk(1)
                  !               set polymarker color in gks
                  CALL gspmci(mapmrk(mclr))
                  !               display marker
                  CALL gmark1(mtyp, msiz(k), px, py)
                  !               CALL GSMK (MTYP)
                  !               CALL GSMKSC (MSIZ(K))
                  !               CALL GPM(I1,PX,PY)
               END DO
            END DO
         ELSE
            WRITE(99, *) "no active classes to draw"
         END IF
      END IF

      !       get map name information
      CALL mnmget(mapnum, mpnmfg, basnam, mpnmcl, mpnmsz)
      !         user wants map to have title - basin name
      IF (mpnmfg == 1) CALL getitl(basnam, mpnmcl, mpnmsz, xyout, typhys, typage, txpage, txphys)
      !       get map legend information
      CALL mlgget(mapnum, legflg, basey, basex, lgsize, icol)
      !         user wants map to have legend
      IF (legflg == 1) CALL gelegd(xyout, tymin, tymax, txpage, txphys, bmsize, basey, basex, &
            & lgsize, icol)

      WRITE(99, *) "MAPDEV,INPT,HANCNT,INTACT,DOANIM", mapdev, inpt, hancnt, intact, Doanim
      IF (mapdev == 1 .AND. inpt > 0 .AND. intact > 0 .AND. Doanim == 0) THEN
         !         interact with user, set default
         ians = -intact
         !         display option identifiers
         CALL gedopt(i1, xyout, tymin, txmin, POPCNT, optid, optnam, ians, ldevcd, hancnt, Mkid, &
               & Mkx, Mky)
         !         identify stations
         !         WRITE(99,*) 'befor GEMAGT:',NSTA,HANCNT
         !         WRITE(99,*) 'select stat :',(MKSTAT(I),I=1,NSTA)
         IF (cmptyp == 5) THEN
            !           tell user what to do in aide window
            sgrp = 66
            IF (lpth > 0) THEN
               !             path name available
               wndnam = "Draw (" // Pthnam(1)(1:lpth) // "MD) Status"
            ELSE
               !             no pathname
               wndnam = "Draw (MD) Status"
            END IF
            CALL zwnset(wndnam)
            CALL pmxcnw(Messfl, Sclu, sgrp, 50, 1, 1, i)
            !           turn off middle window
            CALL zquiet
         END IF
         CALL gemagt(inpt, ldevcd, hancnt, Brsfg, rxdc, rydc, xyout, txphys, typhys, POPCNT, &
               & optid, optnam, Wdmsfl, Mkid, Mkx, Mky, winact, nclact, clact, msiz, Mkdis, &
               & mkstat, txmin, txmax, tymin, tymax, ians, zoomed, clickd)
         !           draw or zoom option has been selected, must allow redraw
         IF (ians == -2 .OR. zoomed == 1) Drawn = 0
         !         WRITE(99,*) 'select stat :',(MKSTAT(I),I=1,NSTA)
         !         no more waiting needed
         iwait = 0
         IF (clickd == 1) THEN
            !           user clicked on a point, may need to update data sets on
            IF (Brsfg == 0) THEN
               !             didnt browse, toggle all on/off
               DO l = 1, Nsta
                  !               check all locations
                  DO k = 1, nclact
                     !                 get number of data sets in this class
                     CALL clgdsn(clact(k), MXDSN, i0, ndsn, adsn)
                     DO i = 1, ndsn
                        !                   get location associated with each data set in class
                        CALL tsdslc(adsn(i), tmploc)
                        IF (tmploc == l) THEN
                           !                     this data set should be toggled on/off
                           IF (mkstat(l) == 2) THEN
                              !                       all dsns here need to be off
                              CALL tsdsas(adsn(i), i0)
                           ELSE IF (mkstat(l) == 1) THEN
                              !                       all dsns here need to be on
                              CALL tsdsas(adsn(i), i1)
                           END IF
                        END IF
                     END DO
                  END DO
               END DO
            END IF
            DO k = 1, nclact
               !             recalc specs for class
               CALL clfdsn(clact(k))
            END DO
         END IF
      ELSE
         !         force one pass
         ians = -5
      END IF
      IF (ians == -5) THEN

         IF (mapdev == 1 .AND. cmptyp == 5) THEN
            !       turn off option identifiers
            CALL gedopt(i1, xyout, tymin, txmin, POPCNT, optid, optnam, i0, ldevcd, hancnt, Mkid, &
                  & Mkx, Mky)
            !         zoom hasn't been used this time through, ok to set
            !         drawn flag to yes
            IF (zoomed == 0) Drawn = 1
         END IF

         !     all map modified flags can be set back to zero
         CALL zipi(i6, i0, Modfid)

         IF (mapdev > 1 .AND. cmptyp == 5) THEN
            !       close print file on aviion
            CLOSE(UNIT = devfil)
            !       close workstation
            iwait = 0
            CALL pdnplt(winact, i1, iwait)
            iwait = 0
            !       graph put on file 'gksplt.out//n'
            sgrp = 65
            IF (lpth > 0) THEN
               !         path name available
               wndnam = "Draw complete (" // Pthnam(1)(1:lpth) // "MD)"
            ELSE
               !         no pathname
               wndnam = "Draw complete (MD)"
            END IF
            CALL zwnset(wndnam)
            CALL prntxi(Messfl, Sclu, sgrp, pltcnt)
         ELSE
            !       deactivate workstation
            IF (cmptyp/=1) THEN
               !         dont close workstation
               iclos = 0
            ELSE
               !         close workstation on pc
               iclos = 1
            END IF
            CALL dnpltw(iwait, winact, iclos, cmptyp, imet)
         END IF
         IF (zoomed == 1) THEN
            !       zoom option has been used
            !       do you want to save zoomed specs?
            sgrp = 110
            IF (lpth > 0) THEN
               !         path name available
               wndnam = "Draw complete (" // Pthnam(1)(1:lpth) // "MD)"
            ELSE
               !         no pathname
               wndnam = "Draw complete (MD)"
            END IF
            CALL zwnset(wndnam)
            resp = 1
            CALL qresp(Messfl, Sclu, sgrp, resp)
            IF (resp == 1) THEN
               !         save specs
               CALL mapadd(mapnum, i2, newmap)
               dxmin = txmin
               dymin = tymin
               CALL calll1(dxmin, dymin, dlat, dlng)
               trlat(1) = dlat
               trlng(1) = -1.0 * dlng

               dxmax = txmax
               dymax = tymax
               CALL calll1(dxmax, dymax, dlat, dlng)
               trlat(2) = dlat
               trlng(2) = -1.0 * dlng

               !           go ahead and create new set of map specifications
               IF (newmap > 0) CALL mllput(newmap, trlat, trlng)
            ELSE
               !         allow map to be redrawn
               Drawn = 0
            END IF
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE gepmap


SUBROUTINE gemadr(Wdmpfl, Dsn, At1, At2, Jclr, Iclr, Ifil, Isty)
   IMPLICIT NONE (TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: TPTS = 19200, TPTS2 = TPTS * 2
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wdmpfl
   INTEGER :: Dsn
   INTEGER, INTENT(IN) :: At1
   INTEGER, INTENT(IN) :: At2
   INTEGER :: Jclr
   INTEGER :: Iclr
   INTEGER :: Ifil
   INTEGER :: Isty
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(250) :: at1tm, at2tm, attyp
   INTEGER :: atuse, cpts, dopoly, fe, i, id, ipos, itype, k, lpts, mxpts, npts, retcod, rpts, &
         & xpts
   REAL, DIMENSION(TPTS2) :: dlgbuf
   REAL, DIMENSION(TPTS) :: dlgx, dlgy
   EXTERNAL gfa, gpl, gsfaci, gsfai, gsfais, gsfasi, gsplci, wdlget, wdllsu
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     display the boundaries of an item

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMPFL - unit number of wdm boundary file (with dlgs)
   !     DSN    - dataset number to display
   !     AT1    - first attribute
   !     AT2    - second attribute
   !     JCLR   - line color code to use when making display
   !     ICLR   - fill color code to use when making display
   !     IFIL   - fill code to use (0-no fill)
   !     ISTY   - fill style index

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCE + + +
   EQUIVALENCE(dlgbuf, dlgx)

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     error unit number
   fe = 99
   !     WRITE(FE,*) 'in GEMADR:',WDMPFL,DSN,AT1,AT2,JCLR,ICLR,IFIL,ISTY

   IF (Ifil == 0) THEN
      !       no fill wanted, look for lines and polygons
      itype = 1
      mxpts = 300
   ELSE
      !       fill wanted, look for polygons only
      itype = 2
      mxpts = 4800
   END IF

   IF (At1 == 0 .AND. At2 == 0) THEN
      !       need to look at all attributes on dsn
      CALL wdllsu(Wdmpfl, Dsn, 250, atuse, attyp, at1tm, at2tm, retcod)
      !       WRITE(FE,*) 'after WDLLSU:',ATUSE
   ELSE
      atuse = 1
      attyp(1) = 0
      at1tm(1) = At1
      at2tm(1) = At2
   END IF
   Loop_1_3: DO

      !       return here to draw polygon outlines
      DO k = 1, atuse
         ipos = 1
         Loop_3_2: DO
            id = 2
            CALL wdlget(Wdmpfl, Dsn, itype, at1tm(k), at2tm(k), TPTS, id, npts, dlgbuf(ipos), &
                  & retcod)
            !           WRITE(99,*) 'WDLGET:',TPTS,NPTS,IPOS,RETCOD
            xpts = npts / 2
            DO i = ipos, ipos + xpts
               dlgy(i) = dlgbuf(i + xpts)
            END DO
            ipos = ipos + xpts
            !           WRITE(FE,*) 'draw:',WDMPFL,DSN,J,AT1TM(K),AT2TM(K),TPTS,
            !    1                          ID,NPTS,RETCOD
            IF (retcod < 0) THEN
               !             WRITE (FE,*) 'tried to draw:',DSN,AT1TM(K),AT2TM(K),RETCOD
               IF (retcod/=-50) THEN
                  WRITE(fe, *) "RETCOD,NPTS", retcod, npts
                  !                WRITE (FE,*) 'ID,J  :',ID,J
                  WRITE(fe, *) "DLGBUF:", (dlgbuf(i), i = 1, 5)
               END IF
            ELSE IF (retcod == 2 .OR. Ifil == 0) THEN
               !             points for line or area
               npts = ipos - 1
               rpts = npts
               cpts = 1
               Loop_4_1: DO
                  lpts = rpts
                  !                 plot a bit at a time
                  IF (lpts > mxpts) lpts = mxpts
                  !               plot the line
                  !               WRITE (FE,*) AT1,AT2,NPTS,LPTS,RPTS
                  !               WRITE (FE,*) DLGX(CPTS),DLGX(CPTS+LPTS-1),
                  !    1                       DLGY(CPTS),DLGY(CPTS+LPTS-1)
                  IF (Ifil == 0) THEN
                     !                 just do a line, first set color
                     CALL gsplci(Jclr)
                     IF (lpts > 0) CALL gpl(lpts, dlgx(cpts), dlgy(cpts))
                  ELSE
                     !                 set fill area index
                     i = Ifil
                     CALL gsfai(i)
                     !                 set fill area interior style
                     CALL gsfais(Ifil)
                     !                 set fill area style index
                     CALL gsfasi(Isty)
                     !                 set fill area color
                     CALL gsfaci(Iclr)
                     !                 WRITE(99,*) 'I,ICLR,IFIL,ISTY:',I,ICLR,IFIL,ISTY
                     !                 a filled polygon
                     CALL gfa(lpts, dlgx(cpts), dlgy(cpts))
                     !                 draw a line around polygon to show boundary
                     !                 set county boundary color
                     CALL gsplci(Jclr)
                     CALL gpl(lpts, dlgx(cpts), dlgy(cpts))
                  END IF
                  rpts = rpts - lpts + 1
                  cpts = cpts + lpts - 1
                  IF (rpts <= 1) THEN
                     !             clear out buffer
                     ipos = 1
                     EXIT Loop_4_1
                  END IF
               END DO Loop_4_1
            END IF
            IF (retcod/=0) EXIT Loop_3_2
         END DO Loop_3_2
      END DO

      dopoly = 0
      IF (itype == 1) THEN
         !         need to draw polygon outlines as well
         itype = 2
         mxpts = 4800
         dopoly = 1
      END IF
      IF (dopoly/=1) EXIT Loop_1_3
   END DO Loop_1_3

END SUBROUTINE gemadr


SUBROUTINE mapcom(Xlam0, Xdsnco, Xdsnac, Xdsnal, Xdsnma)
   IMPLICIT NONE (TYPE, EXTERNAL)
   INCLUDE 'CMAPRM.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Xlam0
   INTEGER, INTENT(IN) :: Xdsnco
   INTEGER, INTENT(IN) :: Xdsnac
   INTEGER, INTENT(IN) :: Xdsnal
   INTEGER, INTENT(IN) :: Xdsnma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set map info in map-library common block

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XLAM0  - base for albers coordinates
   !     XDSNCO - boundary data set number
   !     XDSNAC - boundary data set number
   !     XDSNAL - boundary data set number for all hydrology
   !     XDSNMA - boundary data set number for major hydrology

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   !     base for albers coords
   LAm0 = Xlam0
   !     boundary datasets
   DSncou = Xdsnco
   DSnacu = Xdsnac
   DSnall = Xdsnal
   DSnmaj = Xdsnma

END SUBROUTINE mapcom

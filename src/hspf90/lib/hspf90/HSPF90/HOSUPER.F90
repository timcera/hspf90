SUBROUTINE osuper(Files, Retcod)
   USE hspf_osup_state, ONLY: &
         osupm
   USE hspf_scratch_cmosv, ONLY: &
         maxosv, &
         osv
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This module is the operations supervisor.  it calls the various
   !     operating modules in the correct sequence and ensures that the
   !     various input and output time series are moved into and out of
   !     the inpad.  it also reads the osvs from disc and writes them
   !     back to disc when an operation terminates or is interrupted

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(15) :: Files
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FILES  - array of file unit numbers
   !     RETCOD - return code, 1 for user interrupt

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION OSV + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: i0, i1, i11, i2, i4, i5, i6, i8, i9

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: count, cumext, cumwid, delt, exkey, extfg, extwid, exupfg, fopkey, fstcal, gkey, &
         & grp, idebug, inkey, inspac, iopt, ivldon, ivls, iw, last, lopkey, lstcal, messu, &
         & msgfl, mupfg, ngrps, nopns, nxgrps, omcode, opkey, opn, optno, osupky, osvknd, &
         & osvkst, pkey, repeat, replst, runwid, statfg, stecnt, stfil, stivl, tsgknd, tsgkst, &
         & tspknd, tspkst, wid, widrem, width, wlast, xcount, xdelt, xgrp, xrepet, xwidth
   INTEGER, DIMENSION(6) :: curdat, nxtdat
   INTEGER, DIMENSION(4) :: exginf
   INTEGER, DIMENSION(9) :: inginf
   INTEGER, DIMENSION(8) :: opinf
   INTEGER, DIMENSION(11) :: runinf

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(runinf(1), nxgrps)

   EQUIVALENCE(exginf(1), xrepet), (exginf(2), xwidth), (exginf(3), xdelt), &
         & (exginf(4), ngrps)

   EQUIVALENCE(inginf(1), repeat), (inginf(2), replst), (inginf(3), wid), &
         & (inginf(4), wlast), (inginf(5), delt), (inginf(6), nopns), (inginf(7), runwid), &
         & (inginf(8), exupfg), (inginf(9), extwid)

   EQUIVALENCE(opinf(1), omcode), (opinf(2), optno), (opinf(3), tsgkst), (opinf(4), tsgknd) &
         & , (opinf(5), tspkst), (opinf(6), tspknd), (opinf(7), osvkst), (opinf(8), osvknd)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: ckuser

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0, i1, i2, i4, i5, i6, i8, i9, i11/0, 1, 2, 4, 5, 6, 8, 9, 11/
   99002 FORMAT(" OPINF ", 8I4)
   99003 FORMAT(1X, a, i5, 5I3)
   99004 FORMAT(1X, a, 8I6)

   !  + + + EXTERNALS + + +
   EXTERNAL bmprac, copy, copyi, duranl, exdate, ext_update, gener, getosv, gstvfl, hdispl, &
         & hspsta, implnd, mutsin, perlnd, pltgen, pstvfl, putosv, rchres, report, speclm, &
         & speclx, timadd, tsget, tsput

   !     + + + HISTORY + + +
   !     2002  THJ allowed external control and interaction for IHM
   !     12/20/2004 - jlk&pbd - added variable to keep track of current time
   !       for mfact special action, added code to change inspan width
   !       based on mfact special action
   !     2005  PBD enhanced external control capability to allow external width > width

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     initialize variables
   messu = Files(1)
   msgfl = Files(15)
   stfil = Files(9)
   fstcal = 1
   stecnt = 0

   !     first record
   osupky = 1

   WRITE(messu, 99001)

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(/, " COMMENCING EXECUTION")

   !     get information about this run
   CALL copyi(i11, OSupm(1, osupky), runinf)
   !     save starting date of run
   CALL copyi(i5, runinf(2), nxtdat)
   CALL exdate(nxtdat, curdat)
   curdat(6) = 0
   !     WRITE(MESSU,2020) "OSUPER:START:CURDAT:", CURDAT

   !     find the starting key for the first exgroup
   exkey = osupky + 1

   !     Exgroup loop
   xgrp = 0
   100 xgrp = xgrp + 1
   !       write(MESSU,*) 'xgrp,nxgrps',xgrp,nxgrps
   !       get information about this exgroup
   CALL copyi(i4, OSupm(1, exkey), exginf)

   !       exspan loop
   xcount = 0
   200 xcount = xcount + 1
   !         find key for first ingroup
   inkey = exkey + 1

   !         ingroup loop
   grp = 0
   300 grp = grp + 1
   CALL copyi(i9, OSupm(1, inkey), inginf)
   !           find the number of inspans in this exspan
   IF (xcount == xrepet) THEN
      last = replst
   ELSE
      last = repeat
   END IF
   !           WRITE(MESSU,2030) 'OSUPER:grp,runwid,last',
   !    1                             GRP,RUNWID,LAST

   IF (extwid > wid) THEN
      !             using external update functionality and
      !             external control width is greater than an inspan,
      !             be sure we have inspans ending at desired points.
      !             keep track of cumulative inspan width processed
      !             and cumulative external control width target
      cumwid = 0
      cumext = extwid
      widrem = 0
   ELSE
      !             don't worry about cumulative external control width
      cumext = -1
      widrem = 0
   END IF

   !           inspan loop
   count = 0
   ivldon = 0

   !             find the width of this inspan
   400 IF (count + 1 == last) THEN
      width = wlast
   ELSE
      width = wid
   END IF

   !             WRITE(MESSU,*) 'OSUPER: b4EXT UPDATE ',CUMEXT,CUMWID,WIDTH,WIDREM
   IF (cumext > 0) THEN
      !               using external update functionality and
      !               external control width is greater than an inspan

      !               for this example,

      !                   wid       wid       wid       wid    wlast
      !               |---------|---------|---------|---------|----|
      !               |------------|------------|------------|
      !                   extwid       extwid       extwid

      !               the widths need to correspond to the hashes below:

      !               |         |  |------|     |   |        ||    |
      !                             widrem
      !                     a     b    c     d    e      f   g  h

      IF (widrem > 0) THEN
         !                 get here after each extwid,
         !                 run what's left of the wid    (c,e,g)
         !                   usually the case but might not be at the end of a run
         IF (widrem < width) width = widrem
         widrem = 0
         !                 increment cumulative width computed
         cumwid = cumwid + width
         !                  WRITE(MESSU,*) 'OSUPER: EXT UPDATE WIDTH TYPE C ',CUMWID
         !                  WRITE(MESSU,*) 'OSUPER: EXT UPDATE ',CUMEXT,WIDTH,WIDREM
      ELSE IF (cumwid + width < cumext) THEN
         !                 regular case, there is room to run another width
         !                 increment cumulative width computed   (a,h)
         cumwid = cumwid + width
         !                  WRITE(MESSU,*) 'OSUPER: EXT UPDATE WIDTH TYPE A ',CUMWID
         !                  WRITE(MESSU,*) 'OSUPER: EXT UPDATE ',CUMEXT,WIDTH,WIDREM
      ELSE IF (cumwid + width > cumext) THEN
         !                 a whole additional width would be too much,
         !                 run only to next external control width  (b,d,f)
         !                 remember how much of the full width is remaining
         widrem = cumwid + width - cumext
         width = cumext - cumwid
         !                 increment cumulative variables
         cumwid = cumwid + width
         cumext = cumext + extwid
         !                  WRITE(MESSU,*) 'OSUPER: EXT UPDATE WIDTH TYPE B ',CUMWID
         !                  WRITE(MESSU,*) 'OSUPER: EXT UPDATE ',CUMEXT,WIDTH,WIDREM
      ELSE IF (cumwid + width == cumext) THEN
         !                 just the right amount of width, just increment
         cumwid = cumwid + width
         cumext = cumext + extwid
         !                  WRITE(MESSU,*) 'OSUPER: EXT UPDATE WIDTH TYPE X ',CUMWID
         !                  WRITE(MESSU,*) 'OSUPER: EXT UPDATE ',CUMEXT,WIDTH,WIDREM
      END IF
   END IF

   !               increment the count except when completing an external width
   IF (widrem == 0) count = count + 1

   !             get ready to perform the operations in this ingroup
   opkey = inkey + 1
   fopkey = opkey
   lopkey = opkey + nopns - 1

   IF (exupfg == 1) THEN
      !               using external update functionality
      IF (cumext <= 0) THEN
         !                 check for external control and interaction
         CALL ext_update(Files(11), fopkey, lopkey, OSupm)
         !                 external control width is greater than an inspan
      ELSE IF (cumwid - width == cumext - extwid) THEN
         !                   at the end of an external width,
         !                   check for external control and interaction
         CALL ext_update(Files(11), fopkey, lopkey, OSupm)
      END IF
   END IF

   !             set up runwid loop
   statfg = 0
   stivl = 1

   IF (runwid > 0) THEN
      !               get all external time series before running any
      !               WRITE(MESSU,2030)
      !    1            'OSUPER:runwid>0, getting all time series'
      extfg = 1
      DO gkey = fopkey, lopkey
         CALL copyi(i8, OSupm(1, gkey), opinf)
         IF (tsgkst > 0) CALL tsget(Files, tsgkst, tsgknd, delt, i1, width, fstcal, extfg, i0)
      END DO
   END IF

   ivls = width
   !             WRITE(MESSU,*)' set ivls',IVLS

   !             begin do-until loop for runwid

   500 opkey = fopkey

   IF (runwid > 0) THEN
      !                 only run runwid or remaining intervals
      iw = min(runwid, ivls)
   ELSE
      !                 run entire remaining width
      iw = ivls
      !                 IW= WIDTH
   END IF

   !               WRITE(MESSU,2030)
   !    1            'OSUPER:width,ivls,runwid,iw',
   !    1                    WIDTH,IVLS,RUNWID,IW

   !               how many time steps to next mfact special action?
   CALL speclx(curdat, delt, i0, inspac)

   IF (inspac == 0) THEN
      !                 special action update to mfactr
      CALL speclm(messu, curdat, fopkey, lopkey, OSupm, mupfg)
      !                 check again for next
      CALL speclx(curdat, delt, i1, inspac)
      !                 WRITE(MESSU,2030) 'OSUPER:MUPFG,INSPAC:',MUPFG,INSPAC
   END IF

   !                 adjust number of timesteps to be run to get
   !                 to next mfact special action
   IF (inspac > 0 .AND. inspac < iw) iw = inspac

   !                WRITE(MESSU,2030)
   !    1            'OSUPER:width,ivls,runwid,iw,inspac',
   !    1                    WIDTH,IVLS,RUNWID,IW,INSPAC

   !               determine whether or not this is the first or last
   !               time through operation loop
   fstcal = 0
   lstcal = 0
   !               WRITE(MESSU,*)'xcount,xrepet,count,last,stivl,width,iw',
   !    #                      XCOUNT,XREPET,COUNT,LAST,STIVL,WIDTH,IW
   !                 WRITE(MESSU,*)'fstcal'
   IF ((xcount == 1) .AND. (count == 1) .AND. (stivl == 1)) fstcal = 1

   !                 WRITE(MESSU,*)'lstcal'
   IF ((xcount == xrepet) .AND. (count == last) .AND. ((stivl + iw) > width)) lstcal = 1

   !               opn loop
   opn = 0
   600 opn = opn + 1

   !                 write (MESSU,*) '  opn,opkey:',OPN,OPKEY
   CALL copyi(i8, OSupm(1, opkey), opinf)

   !                 WRITE (MESSU,2010) OPINF

   statfg = statfg + 1
   IF (statfg <= nopns) THEN
      !                   show status for pc version
      iopt = 5
      CALL hspsta(iopt, nopns, last, count, opn, omcode, optno)
      !                   WRITE(MESSU,*) 'OSUPER,HSPSTA:',OPN,NOPNS,LAST,COUNT
   END IF

   IF (runwid == 0) THEN
      !                   need to get all time series for operation
      extfg = 0
   ELSE
      !                   external done, just get internal
      extfg = 2
   END IF

   !                 get time series data not already done
   IF (tsgkst > 0) THEN
      idebug = 0
      CALL tsget(Files, tsgkst, tsgknd, delt, stivl, iw, fstcal, extfg, idebug)
      IF (fstcal == 1) THEN
         !                     details first time thru
         !                     write(MESSU,2030)
         !    1                  'OSUPER:TSGET:omc,optno,kst,knd,stivl,iw',
         !    1                  OMCODE,OPTNO,TSGKST,TSGKND,STIVL,IW
      END IF
   END IF

   !                 read the osv from disc
   CALL getosv(osvkst, osvknd, MAXOSV, OSv)

   !                 call the appropriate operating module
   !                 casentry omcode
   !                  write(MESSU,*)'omcode,opn,nopns',omcode,opn,nopns
   SELECT CASE (omcode)
   CASE (1)
   CASE (2)

      !                   case 2
      CALL implnd(stivl, iw)
      GOTO 700
   CASE (3)

      !                   case 3
      CALL rchres(stivl, iw, fstcal)
      GOTO 700
   CASE (4)

      !                   case 4
      CALL copy(stivl, iw)
      GOTO 700
   CASE (5)

      !                   case 5
      CALL pltgen(stivl, iw, lstcal)
      GOTO 700
   CASE (6)

      !                   case 6
      CALL hdispl(stivl, iw, lstcal)
      GOTO 700
   CASE (7)

      !                   case 7
      CALL duranl(stivl, iw, fstcal, lstcal)
      GOTO 700
   CASE (8)

      !                   case 8
      CALL gener(stivl, iw)
      GOTO 700
   CASE (9)

      !                   case 9
      CALL mutsin(stivl, iw)
      GOTO 700
   CASE (10)

      !                   case 10
      CALL bmprac(stivl, iw)
      GOTO 700
   CASE (11)

      !                   case 11
      CALL report(stivl, iw, lstcal)
      GOTO 700
   END SELECT
   !                   case 1
   CALL perlnd(stivl, iw)
   !                 endcase

   !                 write the osv to disc
   700 CALL putosv(osvkst, osvknd, MAXOSV, OSv)

   IF (runwid == 0) THEN
      !                   put all time series
      extfg = 0
   ELSE
      !                   only put internal time series
      extfg = 2
   END IF

   !                   output time series from the inpad
   !                   WRITE(MESSU,2030) 'OSUPER:TSPUT:',TSPKST
   IF (tspkst > 0) CALL tsput(Files, tspkst, tspknd, delt, stivl, iw, fstcal, lstcal, extfg)

   !                 increment key for osupfl
   opkey = opkey + 1

   !                 check for external cancel command
   Retcod = ckuser()

   !               end of operation loop
   IF (Retcod == 0 .AND. opn < nopns) GOTO 600

   ivls = ivls - iw
   ivldon = ivldon + iw
   IF (runwid > 0) stivl = stivl + iw
   !               WRITE (MESSU,2030)'OSUPER:updated:ivls,stivl,iw',
   !    1                                         IVLS,STIVL,IW

   !               status file write
   !                 status file specified
   !                 WRITE(MESSU,*) 'HSPF:write status file'
   IF (stfil/=0) CALL pstvfl(stfil, ivldon, delt, nopns, lstcal, messu, msgfl, stecnt)

   !               update current time
   CALL timadd(curdat, i2, delt, iw, nxtdat)
   CALL copyi(i6, nxtdat, curdat)
   !               WRITE(MESSU,2020) "OSUPER:end interval loop:CURDAT:",
   !    1                                                   CURDAT

   !             end of interval loop
   IF (ivls > 0 .AND. Retcod == 0) GOTO 500

   IF (runwid > 0) THEN
      !               put all external time series
      !               WRITE(MESSU,2030) 'OSUPER:put external time series'
      extfg = 1
      DO pkey = fopkey, lopkey
         CALL copyi(i8, OSupm(1, pkey), opinf)
         IF (tspkst > 0) CALL tsput(Files, tspkst, tspknd, delt, i1, width, fstcal, lstcal, extfg)
      END DO
   END IF

   !             WRITE(MESSU,2030)
   !    1            'OSUPER:end inpsan loop:COUNT,LAST,RETCOD',
   !    1                                    COUNT,LAST,RETCOD

   !           end of inspan loop
   IF (count < last .AND. Retcod == 0) GOTO 400
   !           get key for start of next ingroup
   inkey = opkey

   !           WRITE(MESSU,2030) 'OSUPER:end ingroup loop:GRP,RETCOD',
   !    1                                              GRP,RETCOD
   !         end of ingroup loop
   IF (grp < ngrps .AND. Retcod == 0) GOTO 300

   !       end of exspan loop
   IF (xcount < xrepet .AND. Retcod == 0) GOTO 200
   !       get key for start of next exgroup
   exkey = opkey

   !     end of exgroup loop
   IF (xgrp < nxgrps .AND. Retcod == 0) GOTO 100

END SUBROUTINE osuper

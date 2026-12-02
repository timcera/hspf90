! SUBROUTINE wtdscu was moved from '../WDTMS2.F90'
SUBROUTINE wtdscu(Swdsfl, Sdsn, Twdsfl, Tdsn, Uptfl, Gsdat, Gedat, Nrval, Rval, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  copy from a data set to another any timeseries data between
   !  start and end dates

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Swdsfl
   INTEGER, INTENT(IN) :: Sdsn
   INTEGER, INTENT(IN) :: Twdsfl
   INTEGER, INTENT(IN) :: Tdsn
   INTEGER, INTENT(IN) :: Uptfl
   INTEGER, DIMENSION(6), INTENT(IN) :: Gsdat
   INTEGER, DIMENSION(6), INTENT(IN) :: Gedat
   INTEGER, INTENT(IN) :: Nrval
   REAL, DIMENSION(Nrval), INTENT(OUT) :: Rval
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  SWDSFL - source watershed data management file unit number
   !  SDSN   - source data-set number
   !  TWDSFL - target watershed data management file unit number
   !  TDSN   - target data-set number
   !  UPTFL  - update file unit number
   !  GSDAT  - copy start date array
   !  GEDAT  - copy end date array
   !  NRVAL  - intermediate storage buffer size (recommended size 1000)
   !  RVAL   - intermediate storage buffer
   !  RETCOD - return code
   !  0 - everything is O.K.
   !  -9 - data not present in current group
   !  -10 - no data in this group
   !  -11 - no non missing data, data has not started yet
   !  -14 - date specified not within valid range for data set
   !  -21 - date from WDM doesn't match expected date
   !  -81 - data set does not exist
   !  -82 - data set exists, but is wrong DSTYP
   !  -84 - data set number out of range
   !  -85 - trying to write to a read-only data set

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: addafg, alterd, badjfg, carflg, chk, compfg, cqua, ctst, ctun, donfg, gpflg, ltstep, &
         & ltunit, luptfl, oqua, otst, otun, rcnt, remtst, remtun, rind, sbks, scmp, sdsfrc, &
         & sgpind, sgpsen, sngrp, spos, squa, srec, stgrp, stspt, stst, stun, tbks, tcmp, &
         & tcode, tdsfrc, tgpind, tgpsen, timflg, tlstgp, tngrp, tpos, tqua, trec, tsform, &
         & tsptad, tsstep, ttgrp, ttspt, ttst, ttun, upflg, uqua, utst, utun, vbtime
   INTEGER, DIMENSION(6) :: cgpedt, csdat, curdat, scdat, sgpedt, sgpsdt, tcdat, tgpedt, tgpsdt, &
         & ucedat, ucsdat, xdat
   REAL :: cval, remval, stolr, stsfil, sval, tprval, ttolr, ttsfil, tval, uval, xval
   INTEGER(KIND=INT32) :: dpos, i4one, nval, scnt, snov, tcnt, tgcnt, tnov

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: timchk, wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL timadd, timdfx, timdif, tsbclr, wdatcp, wdmodt, wtdspx, wtegrp, wtfndg, wtgpck, &
         & wtgtnv, wtptvl, wtskvl

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   luptfl = Uptfl
   Retcod = 0
   alterd = 0
   badjfg = 0
   i4one = 1
   donfg = 0
   sngrp = 1
   tngrp = 1
   tlstgp = 0
   carflg = 0
   IF (luptfl == 0) THEN
      !     no update file
      upflg = 0
   ELSE
      upflg = 1
      !     be sure we are at start of update file
      REWIND luptfl
   END IF
   CALL wdatcp(Gsdat, csdat)

   !  get units and timestep for copy
   CALL timdfx(csdat, Gedat, nval, ltunit, ltstep)

   !  get info about source data set
   gpflg = 1
   CALL wtfndg(Swdsfl, Sdsn, gpflg, csdat, ltstep, ltunit, nval, sdsfrc, stsfil, stgrp, stolr, &
         & stspt, sgpind, sgpsen, sgpsdt, xdat, Retcod)

   !  get info about target data set
   gpflg = 2
   CALL wtfndg(Twdsfl, Tdsn, gpflg, csdat, ltstep, ltunit, nval, tdsfrc, ttsfil, ttgrp, ttolr, &
         & ttspt, tgpind, tgpsen, tgpsdt, xdat, Retcod)

   IF (Retcod == 0) THEN
      !     get other info about target dsn
      rind = wdrcgo(Twdsfl, tdsfrc)
      CALL wtdspx(WIbuff(1, rind), compfg, tsform, vbtime, tsstep, tcode)
      CALL wdatcp(csdat, curdat)

      !         adjust local time units to match requirments of target dataset
      IF (vbtime == 1) ltunit = tcode

      !     group loop
      50 IF (sngrp > 0) THEN
         IF (sngrp == 2) sgpind = sgpind + 1
         !        find out end of group
         CALL wtegrp(sgpsdt, stgrp, sgpedt)
         !             this is last group
         IF (sgpind == sgpsen) CALL wdatcp(Gedat, sgpedt)
         !        skip values in source dsn, dont need source VBTIME since
         addafg = 0
         CALL wtskvl(Swdsfl, sgpind, sgpsdt, csdat, sdsfrc, stsfil, stgrp, badjfg, addafg, addafg, &
               & srec, sbks, spos, snov, sval, xval, stst, stun, scmp, squa, scnt, scdat, &
               & Retcod)
         sngrp = 0
      END IF
      IF (tngrp/=0) THEN
         IF (tngrp == 2) tgpind = tgpind + 1
         !        find out end of group
         CALL wtegrp(tgpsdt, ttgrp, tgpedt)
         IF (tgpind == tgpsen) THEN
            !           this is last group
            tlstgp = 1
            !JK         6/94      dont go too far
            CALL wdatcp(Gedat, cgpedt)
         ELSE
            !           ck group at end on target group
            CALL wdatcp(tgpedt, cgpedt)
         END IF
         tngrp = 0
      END IF
      !     skip values in target dsn
      CALL wtgpck(Twdsfl, tgpind, tgpsdt, csdat, ltunit, tdsfrc, ttsfil, ttgrp, vbtime, trec, &
            & tbks, tpos, tnov, tval, tprval, ttst, ttun, tcmp, tqua, tcnt, tcdat, Retcod)

      rcnt = 0
      IF (carflg == 1) THEN
         !        fill in saved value
         rcnt = rcnt + 1
         Rval(rcnt) = cval
         CALL timadd(curdat, ctun, ctst, i4one, xdat)
         CALL wdatcp(xdat, curdat)
         carflg = 0
      END IF

      !     loop to fill buffer of similar values for put
      100 IF (Retcod == 0 .AND. upflg/=0) THEN
         DO
            !           get current update file info
            READ(luptfl, 99001, END=120) ucsdat, utst, utun, uval, uqua

            !           + + + INPUT FORMATS + + +
            99001 FORMAT(i6, 5I3, i6, i7, f11.0, i7)
            CALL timadd(ucsdat, utun, utst, i4one, ucedat)
            !           check to see if update ends after current date
            IF (timchk(ucedat, curdat)/=1) GOTO 140
         END DO
         !        end of update file, dont try to read more
         120 luptfl = 0
         140 upflg = 0
      END IF

      IF (rcnt > 0) THEN
         !        save old values
         otst = ctst
         otun = ctun
         oqua = cqua
      END IF

      !     now copy some data, which source
      IF (luptfl > 0) THEN
         !        try update file
         timflg = timchk(curdat, ucsdat)
      ELSE
         !        no update file, use source data set
         timflg = 1
      END IF
      !             part of update interval is current
      !             how much, what value, adjust UTUN,UTST,UVAL
      !             ************* NOT YET IMPLEMENTED ************
      IF (timflg < 0) Retcod = -5
      IF (timflg <= 0) THEN
         !        save current update value for target dsn
         cval = uval
         ctst = utst
         ctun = utun
         cqua = uqua
         !        read more data from update file
         upflg = 1
      ELSE
         timflg = timchk(curdat, scdat)
         IF (timflg == 0) THEN
            !           save current source value for target dsn
            cval = sval
            ctst = stst
            ctun = stun
            cqua = squa
         ELSE
            !           only part of source interval is needed
            !           how much, what value, adjust SVAL,STUN,STST
            !           *********** NOT YET IMPLEMENTED ***********
            Retcod = -4
         END IF
      END IF

      IF (rcnt == 0) THEN
         !        first time thru
         chk = 1
         otst = ctst
         otun = ctun
         oqua = cqua
      ELSE IF (otst == ctst .AND. otun == ctun .AND. oqua == cqua) THEN
         !        this value has same characteristics as last one
         chk = 1
      ELSE
         !        set flag to stop filling buffer
         chk = 0
      END IF

      IF (chk == 1) THEN
         rcnt = rcnt + 1
         Rval(rcnt) = cval
         CALL timadd(curdat, ctun, ctst, i4one, xdat)
         CALL wdatcp(xdat, curdat)
         !        check for end of buffer
         !               end of buffer
         IF (rcnt == Nrval) chk = -2
         !        check for end of group
         IF (timchk(curdat, cgpedt) <= 0) THEN
            chk = -1
            tngrp = 2
            !           set beginning of next group (is this needed?)
            CALL wdatcp(tgpedt, tgpsdt)
         END IF
         IF (tlstgp == 1) THEN
            !                 last group done, finished
            IF (timchk(curdat, Gedat) <= 0) donfg = 1
         END IF
      END IF
      Loop_1_1: DO

         !        get next values(S) from source dsn
         scnt = scnt + 1
         IF (scnt > snov) THEN
            !           check for group boundary
            CALL timadd(scdat, stun, stst, i4one, xdat)
            IF (timchk(xdat, sgpedt) == 0) THEN
               !              end of group
               sngrp = 2
               !              set start of new group
               CALL wdatcp(sgpedt, sgpsdt)
            END IF
         END IF
         IF (sngrp == 0) THEN
            CALL wtgtnv(Swdsfl, scnt, snov, scmp, srec, sbks, stst, stun, squa, spos, scdat, sval, &
                  & xdat)
            CALL wdatcp(xdat, scdat)
         END IF
         !        with an updated value, get whole span
         IF (upflg/=1 .OR. timchk(scdat, ucedat)/=1 .OR. sngrp/=0) THEN

            IF (chk == 1 .AND. sngrp == 0) GOTO 100

            IF (Retcod == 0) THEN
               !              fill in target dsn
               dpos = 1
               remtun = 0
               CALL timdif(csdat, tgpedt, otun, otst, tgcnt)
               tsptad = 0
               CALL wtptvl(Twdsfl, rcnt, otun, otst, tdsfrc, ttsfil, ttolr, oqua, Rval, tgcnt, &
                     & tsptad, tgpedt, compfg, trec, tbks, tpos, tnov, tval, tprval, ttst, &
                     & ttun, tcmp, tqua, tcdat, dpos, remtun, remtst, remval)
               IF (dpos < rcnt) WRITE(*, *) "BIG PROBLEM WITH COPY PUT"
               CALL wdatcp(curdat, csdat)
               IF (sngrp == 0 .AND. chk/=-2) carflg = 1
               !              clear modified data from time-series buffer
               CALL tsbclr(Twdsfl, Tdsn)
               alterd = 1
            END IF
            IF (donfg == 0 .AND. Retcod == 0) GOTO 50

            !         set dataset modification date attribute for target dataset
            IF (alterd == 1) CALL wdmodt(Twdsfl, Tdsn)
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   END IF

END SUBROUTINE wtdscu

! SUBROUTINE wtdate was moved from '../WDTMS2.F90'
SUBROUTINE wtdate(Wdmfl, Dsncnt, Dsn, Cmmxfg, Sdate, Edate, Errcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Find common or maximum period with data from a list of
   !  time-series data sets on a WDM file.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmfl
   INTEGER, INTENT(IN) :: Dsncnt
   INTEGER, DIMENSION(Dsncnt), INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Cmmxfg
   INTEGER, DIMENSION(6), INTENT(OUT) :: Sdate
   INTEGER, DIMENSION(6), INTENT(OUT) :: Edate
   INTEGER, INTENT(INOUT) :: Errcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMFL  - WDM file unit number
   !  DSNCNT - number of data sets
   !  DSN    - array of data-set numbers for timeseries
   !  CMMXFG - common(1) or maximum(2) period flag
   !  SDATE  - starting date (yr...sec)
   !  EDATE  - ending date (yr...sec)
   !  ERRCOD - error code 0 = ok, 2 = end before start, other - bad date
   !  return code

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: l0, l2, l3, l6

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: drec, flg, gpflg, ick, n, retcod
   INTEGER, DIMENSION(6, 2) :: ed, sd
   INTEGER, DIMENSION(6) :: temp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA l0, l2, l3, l6/0, 2, 3, 6/

   !  + + + EXTERNALS + + +
   EXTERNAL ckdate, copyi, dlimit, wtfndt, zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Errcod = 0
   gpflg = 0
   CALL zipi(l3, l0, sd(4, 1))
   CALL zipi(l3, l0, ed(4, 1))
   sd(1, 1) = 1000
   ed(1, 1) = 9999
   sd(2, 1) = 1
   sd(3, 1) = 1
   ed(2, 1) = 12
   ed(3, 1) = 31

   DO n = 1, Dsncnt
      !     determine start and end dates
      CALL wtfndt(Wdmfl, Dsn(n), gpflg, drec, sd(1, 2), ed(1, 2), retcod)
      IF (retcod == 0) THEN
         !        compare start dates
         IF (Cmmxfg == 1 .OR. n == 1) THEN
            !           common period or first time thru, later start date
            flg = 2
         ELSE
            !           max period, earlier start date
            flg = 1
         END IF
         CALL dlimit(sd, l2, flg, temp)
         CALL copyi(l6, temp, sd(1, 1))
         !        compare end dates
         IF (Cmmxfg == 1 .OR. n == 1) THEN
            !           common period or first time thru, earlier end date
            flg = 1
         ELSE
            !           max period, later start date
            flg = 2
         END IF
         CALL dlimit(ed, l2, flg, temp)
         CALL copyi(l6, temp, ed(1, 1))
      ELSE
         Errcod = retcod
      END IF
   END DO

   !  check final
   IF (Errcod == 0) THEN
      !     compare final start and end dates
      CALL ckdate(sd(1, 1), ed(1, 1), ick)
      !         end before start
      IF (ick == 1) Errcod = 2
   END IF

   CALL copyi(l6, sd, Sdate)
   CALL copyi(l6, ed, Edate)

END SUBROUTINE wtdate

! SUBROUTINE wdatim was moved from '../WDTMS2.F90'
SUBROUTINE wdatim(Wdmsfl, Dsn, Strt, Stop, Tstep, Tcode, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Gets the start and end dates of the data in a time series data set
   !  and the time step of the data.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, DIMENSION(6), INTENT(OUT) :: Strt
   INTEGER, DIMENSION(6), INTENT(OUT) :: Stop
   INTEGER, INTENT(OUT) :: Tstep
   INTEGER, INTENT(OUT) :: Tcode
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - data set number
   !  STRT   - start of record
   !  STOP   - end of record
   !  TSTEP  - time step of data, in TCODE units
   !  TCODE  - time units of data
   !  1 - second        4 - day
   !  2 - minute        5 - month
   !  3 - hour          6 - year
   !  RETCOD - return code
   !  0 - all information successfully retrieved
   !  -6 - no data in the data set
   !  -81 - data set does not exist
   !  -82 - data set is not a time-series data set
   !  -107 - one or more attributes not present in data set

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: gpflg, zero

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: drec, flag, indx, len, retc
   INTEGER, DIMENSION(1) :: ival

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA gpflg, zero/1, 0/

   !  + + + EXTERNALS + + +
   EXTERNAL wdbsgi, wtfndt, zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Retcod = 0
   !  get period of record
   CALL wtfndt(Wdmsfl, Dsn, gpflg, drec, Strt, Stop, retc)
   IF (retc == -81 .OR. retc == -82) THEN
      !     data set does not exist or is wrong type
      Retcod = retc
      len = 6
      CALL zipi(len, zero, Strt)
      CALL zipi(len, zero, Stop)
      Tstep = 0
      Tcode = 0
   ELSE
      !     data set does exist
      IF (retc == -6) THEN
         !        no data in data set
         Retcod = retc
         len = 6
         CALL zipi(len, zero, Strt)
         CALL zipi(len, zero, Stop)
      END IF
      flag = 0
      !     get time step
      len = 1
      indx = 33
      CALL wdbsgi(Wdmsfl, Dsn, indx, len, ival, retc)
      IF (retc == -107) THEN
         !        time step not present
         Tstep = 0
         flag = 1
      ELSE
         Tstep = ival(1)
      END IF
      !     get time units
      indx = 17
      CALL wdbsgi(Wdmsfl, Dsn, indx, len, ival, retc)
      IF (retc == -107) THEN
         !        time code not present
         Tcode = 0
         flag = 1
      ELSE
         Tcode = ival(1)
      END IF
      !         missing some attributes
      IF (flag == 1 .AND. Retcod/=-6) Retcod = -107
   END IF

END SUBROUTINE wdatim

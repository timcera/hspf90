!

SUBROUTINE wdtgtq(Wdmsfl, Dsn, Delt, Dates, Nval, Dtran, Qualfg, Tunits, Rval, Qval, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Gets timeseries information from the WDMSFL.  Returns the time-
   !  series data values and the associated array of quality codes.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Delt
   INTEGER, DIMENSION(6), INTENT(IN) :: Dates
   INTEGER, INTENT(IN) :: Nval
   INTEGER, INTENT(IN) :: Dtran
   INTEGER, INTENT(IN) :: Qualfg
   INTEGER, INTENT(IN) :: Tunits
   REAL, DIMENSION(Nval), INTENT(OUT) :: Rval
   INTEGER, DIMENSION(Nval), INTENT(OUT) :: Qval
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DSN    - data-set number
   !  DELT   - time step for get
   !  DATES  - starting date
   !  NVAL   - number of values
   !  DTRAN  - transformation code
   !  0 - ave,same
   !  1 - sum,div
   !  2 - max
   !  3 - min
   !  QUALFG - allowed quality code
   !  TUNITS - time units for get
   !  RVAL   - array to place retrieved values in
   !  QVAL   - array to place retrieved quality codes in
   !  RETCOD - return code
   !  0 - everything O.K.
   !  -8 - invalid date
   !  -14 - date specified not within valid range for data set
   !  -20 - problem with one or more of following:
   !  GPFLG, DXX, NVAL, QUALVL, LTSTEP, LTUNIT
   !  -21 - date from WDM doesn't match expected date
   !  -81 - data set does not exist
   !  -82 - data set exists, but is wrong DSTYP
   !  -84 - data set number out of range

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: compfg, getqk, gpflg, gpind, gposen, ltstep, ltunit, rind, tcode, tdsfrc, tgroup, &
         & tsform, tspsc1, tspsc2, tsptad, tsstep, vbtime
   REAL :: defval, getqra, rtmp, tolr, tsfill
   INTEGER(KIND=INT32) :: dvalq, i4nval
   INTEGER, DIMENSION(6) :: enddat, getdat, gpsdat

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdatcp, wtdspx, wtfndg, wtgtvq, wtpmck, wtscsc, zipi, zipr

   !  + + + HISTORY + + +
   !  Mike Horn, Oct 1993, Computing Centre for Water Research
   !  KMFlynn, 6-character names

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i4nval = Nval
   ltstep = Delt
   ltunit = Tunits
   gpflg = 1
   tsfill = 0.0
   dvalq = 31

   !  check the user supplied parameters
   CALL wtpmck(gpflg, Dtran, Dates, Nval, Qualfg, ltstep, ltunit, Retcod)
   !       check the data set and figure out which groups have been req.
   IF (Retcod == 0) CALL wtfndg(Wdmsfl, Dsn, gpflg, Dates, ltstep, ltunit, i4nval, tdsfrc, tsfill, &
         & tgroup, tolr, tsptad, gpind, gposen, gpsdat, enddat, Retcod)
   !  fill in RVAL with defaults
   defval = tsfill
   !  max
   IF (Dtran == 2) defval = -1.0E30
   !  min
   IF (Dtran == 3) defval = 1.0E30
   CALL zipr(Nval, defval, Rval)
   CALL zipi(Nval, dvalq, Qval)

   IF (Retcod == 0) THEN
      !     get additional parameters
      rind = wdrcgo(Wdmsfl, tdsfrc)
      CALL wtdspx(WIbuff(1, rind), compfg, tsform, vbtime, tsstep, tcode)
      getqk = 0
      !     can we do a quick get?
      IF (vbtime/=1) THEN
         !        do a general get
         getqk = 0
         !        yes, if time units and step ok
      ELSE IF (tcode <= 4 .AND. ltunit <= 4) THEN
         !        time units days or shorter, a quick get may work
         CALL wtscsc(ltunit, ltstep, tspsc1)
         CALL wtscsc(tcode, tsstep, tspsc2)
         getqra = 1.0E-8 + float(tspsc2) / float(tspsc1)
         rtmp = getqra
         !             wdm interval less than user interval
         IF (rtmp < 1.0) rtmp = 1.0 / getqra
         !             ok to do a quick get
         IF (mod(rtmp, 1.0) < 1.0E-6) getqk = 1
      ELSE IF (tcode == ltunit) THEN
         !        time units are the same, a quick get will work
         getqk = 1
         getqra = 1.0E-8 + float(tsstep) / float(ltstep)
      END IF
      !     make a working copy of the starting date
      CALL wdatcp(Dates, getdat)
      !     get the data
      CALL wtgtvq(Wdmsfl, Dsn, gposen, Nval, ltunit, ltstep, Dtran, Qualfg, enddat, tdsfrc, &
            & tsfill, tgroup, getqk, getqra, vbtime, Rval, Qval, getdat, gpsdat, gpind, &
            & Retcod)
   END IF

END SUBROUTINE wdtgtq


SUBROUTINE wtgtvq(Wdmsfl, Dsn, Gposen, Nval, Gttun, Gttst, Gttrn, Qualfg, Enddat, Tdsfrc, Tsfill, &
      & Tgroup, Getqk, Getqra, Vbtime, Rval, Qval, Getdat, Gpsdat, Gpind, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hspf_current_timeseries_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  fills in RVAL array with data values from WDMS DSN
   !  in parallel with QVAL which contains quality codes

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Gposen
   INTEGER, INTENT(IN) :: Nval
   INTEGER, INTENT(IN) :: Gttun
   INTEGER, INTENT(IN) :: Gttst
   INTEGER, INTENT(IN) :: Gttrn
   INTEGER, INTENT(IN) :: Qualfg
   INTEGER, DIMENSION(6), INTENT(IN) :: Enddat
   INTEGER, INTENT(IN) :: Tdsfrc
   REAL, INTENT(IN) :: Tsfill
   INTEGER, INTENT(IN) :: Tgroup
   INTEGER, INTENT(INOUT) :: Getqk
   REAL, INTENT(IN) :: Getqra
   INTEGER, INTENT(IN) :: Vbtime
   REAL, INTENT(INOUT), DIMENSION(Nval) :: Rval
   INTEGER, INTENT(OUT), DIMENSION(Nval) :: Qval
   INTEGER, DIMENSION(6), INTENT(INOUT) :: Getdat
   INTEGER, DIMENSION(6), INTENT(INOUT) :: Gpsdat
   INTEGER, INTENT(INOUT) :: Gpind
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DSN    - timeseries data set number
   !  GPOSEN - end data group pointer index
   !  NVAL   - number of values
   !  GTTUN  - get time units
   !  GTTST  - get time step
   !  GTTRN  - get transformation code
   !  QUALFG - get quality code
   !  ENDDAT - end of get date array
   !  TDSFRC - first record in data set
   !  TSFILL - missing data filler code
   !  TGROUP - data group pointer units
   !  GETQK  - do a quick get
   !  GETQRA - quick get time step ratio (user/dsn)
   !  VBTIME - variable timestep indicator
   !  RVAL   - array of values retrieved from WDMS file
   !  QVAL   - array of quality codes retrieved from WDMS file
   !  GETDAT - current get date array
   !  GPSDAT - start date of first group
   !  GPIND  - get group index number
   !  RETCOD - return code
   !  0 - everything O.K.
   !  -21 - date from WDM doesn't match expected date

   !  + + + COMMON BLOCKS + + +
   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: addafg, badjfg, chk, chks, egpos, gtadd, i, icnt, ione, newgrp, tmpos, tmptun, wdadd
   REAL :: cfrac, frac, rtmp
   INTEGER, DIMENSION(6) :: curnxt, getnxt, gpedat, tmpdat, tmpnxt
   INTEGER(KIND=INT32) :: curspn, dpos, getspn, i4nval, i4one, tmpspn

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: timchk

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL timadd, timdif, wdatcp, wtegrp, wtgtnv, wtskvl

   !  + + + HISTORY + + +
   !  Mike Horn, Oct 1993, Computing Centre for Water Research
   !  KMFlynn, 6-character names, replace tsfill with 0 for quality
   !  flag for missing data

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  always calculate ending intervals on first time through
   wdadd = 1
   gtadd = 1
   newgrp = 1
   ione = 1
   i4one = 1
   dpos = 1
   badjfg = 1
   addafg = 0
   i4nval = Nval
   frac = 0.0
   cfrac = 0.0
   egpos = 0
   CALL wdatcp(Getdat, tmpdat)
   Loop_1_2: DO

      IF (newgrp >= 1) THEN
         !        find out the end of the group
         CALL wtegrp(Gpsdat, Tgroup, gpedat)
         !           this is the last group, dont fill too far
         IF (Gpind == Gposen) CALL wdatcp(Enddat, gpedat)
         !        skip values in group as required
         CALL wtskvl(Wdmsfl, Gpind, Gpsdat, tmpdat, Tdsfrc, Tsfill, Tgroup, badjfg, addafg, &
               & Vbtime, CUrrec, CUrbks, CUrpos, CUrnov, CUrval, PReval, CUrtst, CUrtun, &
               & CUrcmp, CUrqua, CUrcnt, CUrdat, Retcod)
         !           data has not started yet, this is ok
         IF (Retcod == -11) Retcod = 0
         !        how many intervals in group
         CALL timdif(tmpdat, gpedat, Gttun, Gttst, tmpos)
         egpos = egpos + tmpos
         IF (Getqk/=0 .AND. egpos == tmpos) THEN
            !           first quick get, be sure to use correct boundary
            CALL timdif(CUrdat, Getdat, Gttun, Gttst, Getqk)
            Getqk = Getqk + 1
         END IF
         newgrp = 0
      END IF
      IF (Retcod == 0) THEN
         IF (wdadd == 1) THEN
            !           calculate new ending date on WDMS date
            !           get the next WDS value
            CALL wtgtnv(Wdmsfl, CUrcnt, CUrnov, CUrcmp, CUrrec, CUrbks, CUrtst, CUrtun, CUrqua, &
                  & CUrpos, CUrdat, CUrval, curnxt)
            tmptun = Gttun
            IF (CUrtun < tmptun) tmptun = CUrtun
         END IF
         IF (Getqk == 0) THEN
            !           not a quick get, do it all
            IF (gtadd == 1) THEN
               !              calculate new ending date for RVAL
               CALL timadd(Getdat, Gttun, Gttst, i4one, getnxt)
               !              how many short units in get and WDMS block
               CALL timdif(Getdat, getnxt, tmptun, ione, getspn)
               IF (Gttrn <= 1) THEN
                  !                 some sort of data available, so initialize to zero
                  Rval(dpos) = 0.0
                  Qval(dpos) = CUrqua
               END IF
            END IF

            !           figure out which interval should be incremented
            chk = timchk(getnxt, curnxt)
            IF (chk == 1) THEN
               !              add interval to get counter
               gtadd = 1
               wdadd = 0
            ELSE IF (chk == 0) THEN
               !              add intervals to both counters
               gtadd = 1
               wdadd = 1
            ELSE
               !              add interval to WDMS fill counter
               gtadd = 0
               wdadd = 1
            END IF

            IF (Qualfg >= CUrqua) THEN
               !              only process data of acceptable quality
               IF (Gttrn <= 1) THEN
                  !                 store end of this interval
                  IF (chk == 1) THEN
                     !                    interval ends due to get
                     CALL wdatcp(getnxt, tmpnxt)
                  ELSE
                     !                    interval ends due to wdm or both
                     CALL wdatcp(curnxt, tmpnxt)
                  END IF
                  !                 calc short units to end of interval
                  chks = timchk(Getdat, CUrdat)
                  IF (chks == 1) THEN
                     CALL timdif(CUrdat, tmpnxt, tmptun, ione, tmpspn)
                  ELSE
                     CALL timdif(Getdat, tmpnxt, tmptun, ione, tmpspn)
                  END IF

                  IF (Gttrn == 0) THEN
                     !                    transform is ave,same
                     frac = float(tmpspn) / float(getspn)
                     Rval(dpos) = Rval(dpos) + frac * CUrval
                     Qval(dpos) = CUrqua
                     cfrac = cfrac + frac

                  ELSE IF (Gttrn == 1) THEN
                     !                    transform is sum,div
                     !                    how many short units spanned in WDMS interval
                     CALL timdif(CUrdat, curnxt, tmptun, ione, curspn)
                     frac = float(tmpspn) / float(curspn)
                     Rval(dpos) = Rval(dpos) + frac * CUrval
                     Qval(dpos) = CUrqua
                     cfrac = cfrac + (float(tmpspn) / float(getspn))
                  END IF
                  IF (frac > 1.0) THEN
                     WRITE(*, *) "BAD FRAC,TMPSPN:", frac, tmpspn
                     WRITE(*, *) "  DSN,CTST,CTUN:", Dsn, CUrtst, CUrtun
                     WRITE(*, *) "  GETSPN,CURSPN:", getspn, curspn
                     WRITE(*, *) "  CURDAT:       ", CUrdat
                     WRITE(*, *) "  CURNXT:       ", curnxt
                     WRITE(*, *) "  GETDAT:       ", Getdat
                     WRITE(*, *) "  GETNXT:       ", getnxt
                     WRITE(*, *) "  TMPNXT:       ", tmpnxt
                  END IF
               ELSE IF (Gttrn == 2) THEN
                  !                 transform is max
                  IF (Rval(dpos) < CUrval) THEN
                     Rval(dpos) = CUrval
                     Qval(dpos) = CUrqua
                     cfrac = 1.0
                  END IF
               ELSE IF (Gttrn == 3) THEN
                  !                 transform is min
                  IF (Rval(dpos) > CUrval) THEN
                     Rval(dpos) = CUrval
                     Qval(dpos) = CUrqua
                     cfrac = 1.0
                  END IF
               END IF
            END IF

            IF (gtadd == 1) THEN
               !              get ready to increment get counter
               CALL wdatcp(getnxt, Getdat)
               !              adjust value if some data didnt meet quality
               IF (cfrac < 1.0 .AND. cfrac > 0.0) THEN
                  Rval(dpos) = Rval(dpos) / cfrac
                  Qval(dpos) = CUrqua
               ELSE IF (cfrac <= 0.0) THEN
                  Rval(dpos) = Tsfill
                  Qval(dpos) = 30
               END IF
               cfrac = 0.0
               dpos = dpos + 1
            END IF

            IF (wdadd == 1) THEN
               !              get ready to increment WDMS counter
               CALL wdatcp(curnxt, CUrdat)
               CUrcnt = CUrcnt + 1
               IF (timchk(CUrdat, gpedat) <= 0) THEN
                  !                 at the group boundary, update start of group date
                  CALL wdatcp(gpedat, Gpsdat)
                  CALL wdatcp(gpedat, tmpdat)
                  newgrp = 1
                  Gpind = Gpind + 1
               END IF
            END IF
         ELSE
            !           a quick get
            frac = frac + Getqra
            IF (abs(Getqra - 1.0) < 1.0E-5) THEN
               !              no transform required
               IF (Qualfg >= CUrqua) THEN
                  !                 only use data of acceptable quality
                  Rval(dpos) = CUrval
                  Qval(dpos) = CUrqua
               END IF
               dpos = dpos + 1
               frac = 0.0
            ELSE IF (Getqra < 1.0) THEN
               !              dsn interval less than user requested
               IF (Qualfg >= CUrqua) THEN
                  !                 only use data of acceptable quality
                  IF (Gttrn <= 1 .AND. cfrac < 1.0E-20) THEN
                     !                    data available & 1st time,   so initialize to zero
                     Rval(dpos) = 0.0
                     Qval(dpos) = CUrqua
                  END IF
                  cfrac = cfrac + Getqra
                  IF (Gttrn == 0) THEN
                     !                    transform is aver
                     Rval(dpos) = Rval(dpos) + Getqra * CUrval
                     Qval(dpos) = CUrqua
                  ELSE IF (Gttrn == 1) THEN
                     !                    transform is sum
                     Rval(dpos) = Rval(dpos) + CUrval
                     Qval(dpos) = CUrqua
                  ELSE IF (Gttrn == 2) THEN
                     !                    transform is max
                     IF (CUrval > Rval(dpos)) THEN
                        Rval(dpos) = CUrval
                        Qval(dpos) = CUrqua
                     END IF
                  ELSE IF (Gttrn == 3) THEN
                     !                    transform is min
                     IF (CUrval < Rval(dpos)) THEN
                        Rval(dpos) = CUrval
                        Qval(dpos) = CUrqua
                     END IF
                  END IF
               END IF
               IF (abs(frac - 1.0) < 1.0E-5) THEN
                  !                 completed this user interval
                  IF (abs(cfrac - 1.0) > 1.0E-5) THEN
                     !                    some missing data
                     IF (Gttrn <= 1 .AND. cfrac > 0.0) THEN
                        !                       adjust result
                        Rval(dpos) = Rval(dpos) / cfrac
                        Qval(dpos) = CUrqua
                     END IF
                  END IF
                  dpos = dpos + 1
                  frac = 0.0
                  cfrac = 0.0
               END IF
            ELSE
               !              dsn interval greater than user requested
               icnt = INT(Getqra, KIND=KIND(icnt))
               !              may not start of wdm data boundary
               i = Getqk
               rtmp = CUrval
               !               transform is sum/div
               IF (Gttrn == 1) rtmp = rtmp / Getqra
               Loop_2_1: DO
                  !                 only use data of acceptable quality
                  IF (Qualfg >= CUrqua) Rval(dpos) = rtmp
                  dpos = dpos + 1
                  i = i + 1
                  IF (i > icnt .OR. dpos > i4nval) THEN
                     !                    assume start on data boundary next time
                     Getqk = 1
                     EXIT Loop_2_1
                  END IF
               END DO Loop_2_1
            END IF
            !           always get the next dsn data value
            CALL wdatcp(curnxt, CUrdat)
            CUrcnt = CUrcnt + 1
         END IF
      ELSE IF (Retcod == -10) THEN
         !        missing entire group
         dpos = egpos + 1
         !        reset where we are in process of getting data
         CALL wdatcp(gpedat, Getdat)
         gtadd = 1
         Retcod = 0
      END IF

      IF (dpos > egpos .AND. newgrp == 0) THEN
         !        at the group boundary, update start of group date
         CALL wdatcp(gpedat, Gpsdat)
         CALL wdatcp(gpedat, tmpdat)
         newgrp = 1
         Gpind = Gpind + 1
      END IF

      IF (dpos > i4nval .OR. Retcod/=0) EXIT Loop_1_2
   END DO Loop_1_2

END SUBROUTINE wtgtvq


SUBROUTINE wdtgqr(Wdmsfl, Dsn, Delt, Dates, Nval, Dtran, Qualfl, Qualfh, Tunits, Rval, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Gets timeseries information from the WDMSFL.  Returns the time-
   !  series values for a range of quality codes.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Delt
   INTEGER, DIMENSION(6), INTENT(IN) :: Dates
   INTEGER, INTENT(IN) :: Nval
   INTEGER, INTENT(IN) :: Dtran
   INTEGER, INTENT(IN) :: Qualfl
   INTEGER, INTENT(IN) :: Qualfh
   INTEGER, INTENT(IN) :: Tunits
   REAL, DIMENSION(Nval), INTENT(OUT) :: Rval
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DSN    - data-set number
   !  DELT   - time step for get
   !  DATES  - starting date
   !  NVAL   - number of values
   !  DTRAN  - transformation code
   !  0 - ave,same
   !  1 - sum,div
   !  2 - max
   !  3 - min
   !  QUALFL - lower allowed quality code
   !  QUALFH - higher allowed quality code
   !  TUNITS - time units for get
   !  RVAL   - array to place retrieved values in
   !  RETCOD - return code
   !  0 - everything O.K.
   !  -8 - invalid date
   !  -14 - date specified not within valid range for data set
   !  -20 - problem with one or more of following:
   !  GPFLG, DXX, NVAL, QUALVL, LTSTEP, LTUNIT
   !  -21 - date from WDM doesn't match expected date
   !  -81 - data set does not exist
   !  -82 - data set exists, but is wrong DSTYP
   !  -84 - data set number out of range

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: compfg, getqk, gpflg, gpind, gposen, ltstep, ltunit, rind, tcode, tdsfrc, tgroup, &
         & tsform, tspsc1, tspsc2, tsptad, tsstep, vbtime
   REAL :: defval, getqra, rtmp, tolr, tsfill
   INTEGER, DIMENSION(6) :: enddat, getdat, gpsdat
   INTEGER(KIND=INT32) :: i4nval

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdatcp, wtdspx, wtfndg, wtgtqr, wtpmck, wtscsc, zipr

   !  + + + HISTORY + + +
   !  Mike Horn, Oct 1993, Computing Centre for Water Research
   !  KMFlynn, 6-character names

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i4nval = Nval
   ltstep = Delt
   ltunit = Tunits
   gpflg = 1
   tsfill = 0.0

   !  check the user supplied parameters
   CALL wtpmck(gpflg, Dtran, Dates, Nval, Qualfh, ltstep, ltunit, Retcod)
   !       check the data set and figure out which groups have been req.
   IF (Retcod == 0) CALL wtfndg(Wdmsfl, Dsn, gpflg, Dates, ltstep, ltunit, i4nval, tdsfrc, tsfill, &
         & tgroup, tolr, tsptad, gpind, gposen, gpsdat, enddat, Retcod)
   !  fill in RVAL with defaults
   defval = tsfill
   !  max
   IF (Dtran == 2) defval = -1.0E30
   !  min
   IF (Dtran == 3) defval = 1.0E30
   CALL zipr(Nval, defval, Rval)

   IF (Retcod == 0) THEN
      !     get additional parameters
      rind = wdrcgo(Wdmsfl, tdsfrc)
      CALL wtdspx(WIbuff(1, rind), compfg, tsform, vbtime, tsstep, tcode)
      getqk = 0
      !     can we do a quick get?
      IF (vbtime/=1) THEN
         !        do a general get
         getqk = 0
         !        yes, if time units and step ok
      ELSE IF (tcode <= 4 .AND. ltunit <= 4) THEN
         !        time units days or shorter, a quick get may work
         CALL wtscsc(ltunit, ltstep, tspsc1)
         CALL wtscsc(tcode, tsstep, tspsc2)
         getqra = 1.0E-8 + float(tspsc2) / float(tspsc1)
         rtmp = getqra
         !             wdm interval less than user interval
         IF (rtmp < 1.0) rtmp = 1.0 / getqra
         !             ok to do a quick get
         IF (mod(rtmp, 1.0) < 1.0E-6) getqk = 1
      ELSE IF (tcode == ltunit) THEN
         !        time units are the same, a quick get will work
         getqk = 1
         getqra = 1.0E-8 + float(tsstep) / float(ltstep)
      END IF
      !     make a working copy of the starting date
      CALL wdatcp(Dates, getdat)
      !     get the data
      CALL wtgtqr(Wdmsfl, Dsn, gposen, Nval, ltunit, ltstep, Dtran, Qualfl, Qualfh, enddat, &
            & tdsfrc, tsfill, tgroup, getqk, getqra, vbtime, Rval, getdat, gpsdat, gpind, &
            & Retcod)
   END IF

END SUBROUTINE wdtgqr


SUBROUTINE wtgtqr(Wdmsfl, Dsn, Gposen, Nval, Gttun, Gttst, Gttrn, Qualfl, Qualfh, Enddat, Tdsfrc, &
      & Tsfill, Tgroup, Getqk, Getqra, Vbtime, Rval, Getdat, Gpsdat, Gpind, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hspf_current_timeseries_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Fills in RVAL array with data values from WDMS DSN.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Gposen
   INTEGER, INTENT(IN) :: Nval
   INTEGER, INTENT(IN) :: Gttun
   INTEGER, INTENT(IN) :: Gttst
   INTEGER, INTENT(IN) :: Gttrn
   INTEGER, INTENT(IN) :: Qualfl
   INTEGER, INTENT(IN) :: Qualfh
   INTEGER, DIMENSION(6), INTENT(IN) :: Enddat
   INTEGER, INTENT(IN) :: Tdsfrc
   REAL, INTENT(IN) :: Tsfill
   INTEGER, INTENT(IN) :: Tgroup
   INTEGER, INTENT(INOUT) :: Getqk
   REAL, INTENT(IN) :: Getqra
   INTEGER, INTENT(IN) :: Vbtime
   REAL, INTENT(INOUT), DIMENSION(Nval) :: Rval
   INTEGER, DIMENSION(6), INTENT(INOUT) :: Getdat
   INTEGER, DIMENSION(6), INTENT(INOUT) :: Gpsdat
   INTEGER, INTENT(INOUT) :: Gpind
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DSN    - timeseries data set number
   !  GPOSEN - end data group pointer index
   !  NVAL   - number of values
   !  GTTUN  - get time units
   !  GTTST  - get time step
   !  GTTRN  - get transformation code
   !  QUALFL - get lower quality code
   !  QUALFH - get higher quality code
   !  ENDDAT - end of get date array
   !  TDSFRC - first record in data set
   !  TSFILL - missing data filler code
   !  TGROUP - data group pointer units
   !  GETQK  - do a quick get
   !  GETQRA - quick get time step ratio (user/dsn)
   !  VBTIME - variable timestep indicator
   !  RVAL   - array of values retrieved from WDMS file
   !  GETDAT - current get date array
   !  GPSDAT - start date of first group
   !  GPIND  - get group index number
   !  RETCOD - return code
   !  0 - everything O.K.
   !  -21 - date from WDM doesn't match expected date

   !  + + + COMMON BLOCKS + + +
   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: addafg, badjfg, chk, chks, egpos, gtadd, i, icnt, ione, newgrp, tmpos, tmptun, wdadd
   REAL :: cfrac, frac, rtmp
   INTEGER, DIMENSION(6) :: curnxt, getnxt, gpedat, tmpdat, tmpnxt
   INTEGER(KIND=INT32) :: curspn, dpos, getspn, i4nval, i4one, tmpspn

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: timchk

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL timadd, timdif, wdatcp, wtegrp, wtgtnv, wtskvl

   !  + + + HISTORY + + +
   !  Mike Horn, Oct 1993, Computing Centre for Water Research
   !  KMFlynn, 6-character names

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  always calculate ending intervals on first time through
   wdadd = 1
   gtadd = 1
   newgrp = 1
   ione = 1
   i4one = 1
   dpos = 1
   badjfg = 1
   addafg = 0
   i4nval = Nval
   frac = 0.0
   cfrac = 0.0
   egpos = 0
   CALL wdatcp(Getdat, tmpdat)
   Loop_1_2: DO

      IF (newgrp >= 1) THEN
         !        find out the end of the group
         CALL wtegrp(Gpsdat, Tgroup, gpedat)
         !           this is the last group, dont fill too far
         IF (Gpind == Gposen) CALL wdatcp(Enddat, gpedat)
         !        skip values in group as required
         CALL wtskvl(Wdmsfl, Gpind, Gpsdat, tmpdat, Tdsfrc, Tsfill, Tgroup, badjfg, addafg, &
               & Vbtime, CUrrec, CUrbks, CUrpos, CUrnov, CUrval, PReval, CUrtst, CUrtun, &
               & CUrcmp, CUrqua, CUrcnt, CUrdat, Retcod)
         !           data has not started yet, this is ok
         IF (Retcod == -11) Retcod = 0
         !        how many intervals in group
         CALL timdif(tmpdat, gpedat, Gttun, Gttst, tmpos)
         egpos = egpos + tmpos
         IF (Getqk/=0 .AND. egpos == tmpos) THEN
            !           first quick get, be sure to use correct boundary
            CALL timdif(CUrdat, Getdat, Gttun, Gttst, Getqk)
            Getqk = Getqk + 1
         END IF
         newgrp = 0
      END IF
      IF (Retcod == 0) THEN
         IF (wdadd == 1) THEN
            !           calculate new ending date on WDMS date
            !           get the next WDS value
            CALL wtgtnv(Wdmsfl, CUrcnt, CUrnov, CUrcmp, CUrrec, CUrbks, CUrtst, CUrtun, CUrqua, &
                  & CUrpos, CUrdat, CUrval, curnxt)
            tmptun = Gttun
            IF (CUrtun < tmptun) tmptun = CUrtun
         END IF
         IF (Getqk == 0) THEN
            !           not a quick get, do it all
            IF (gtadd == 1) THEN
               !              calculate new ending date for RVAL
               CALL timadd(Getdat, Gttun, Gttst, i4one, getnxt)
               !              how many short units in get and WDMS block
               CALL timdif(Getdat, getnxt, tmptun, ione, getspn)
               !               some sort of data available, so initialize to zero
               IF (Gttrn <= 1) Rval(dpos) = 0.0
            END IF

            !           figure out which interval should be incremented
            chk = timchk(getnxt, curnxt)
            IF (chk == 1) THEN
               !              add interval to get counter
               gtadd = 1
               wdadd = 0
            ELSE IF (chk == 0) THEN
               !              add intervals to both counters
               gtadd = 1
               wdadd = 1
            ELSE
               !              add interval to WDMS fill counter
               gtadd = 0
               wdadd = 1
            END IF

            IF (Qualfh >= CUrqua .AND. Qualfl <= CUrqua) THEN
               !              only process data of acceptable quality
               IF (Gttrn <= 1) THEN
                  !                 store end of this interval
                  IF (chk == 1) THEN
                     !                    interval ends due to get
                     CALL wdatcp(getnxt, tmpnxt)
                  ELSE
                     !                    interval ends due to wdm or both
                     CALL wdatcp(curnxt, tmpnxt)
                  END IF
                  !                 calc short units to end of interval
                  chks = timchk(Getdat, CUrdat)
                  IF (chks == 1) THEN
                     CALL timdif(CUrdat, tmpnxt, tmptun, ione, tmpspn)
                  ELSE
                     CALL timdif(Getdat, tmpnxt, tmptun, ione, tmpspn)
                  END IF

                  IF (Gttrn == 0) THEN
                     !                    transform is ave,same
                     frac = float(tmpspn) / float(getspn)
                     Rval(dpos) = Rval(dpos) + frac * CUrval
                     cfrac = cfrac + frac

                  ELSE IF (Gttrn == 1) THEN
                     !                    transform is sum,div
                     !                    how many short units spanned in WDMS interval
                     CALL timdif(CUrdat, curnxt, tmptun, ione, curspn)
                     frac = float(tmpspn) / float(curspn)
                     Rval(dpos) = Rval(dpos) + frac * CUrval
                     cfrac = cfrac + (float(tmpspn) / float(getspn))
                  END IF
                  IF (frac > 1.0) THEN
                     WRITE(*, *) "BAD FRAC,TMPSPN:", frac, tmpspn
                     WRITE(*, *) "  DSN,CTST,CTUN:", Dsn, CUrtst, CUrtun
                     WRITE(*, *) "  GETSPN,CURSPN:", getspn, curspn
                     WRITE(*, *) "  CURDAT:       ", CUrdat
                     WRITE(*, *) "  CURNXT:       ", curnxt
                     WRITE(*, *) "  GETDAT:       ", Getdat
                     WRITE(*, *) "  GETNXT:       ", getnxt
                     WRITE(*, *) "  TMPNXT:       ", tmpnxt
                  END IF
               ELSE IF (Gttrn == 2) THEN
                  !                 transform is max
                  IF (Rval(dpos) < CUrval) THEN
                     Rval(dpos) = CUrval
                     cfrac = 1.0
                  END IF
               ELSE IF (Gttrn == 3) THEN
                  !                 transform is min
                  IF (Rval(dpos) > CUrval) THEN
                     Rval(dpos) = CUrval
                     cfrac = 1.0
                  END IF
               END IF
            END IF

            IF (gtadd == 1) THEN
               !              get ready to increment get counter
               CALL wdatcp(getnxt, Getdat)
               !              adjust value if some data didnt meet quality
               IF (cfrac < 1.0 .AND. cfrac > 0.0) THEN
                  Rval(dpos) = Rval(dpos) / cfrac
               ELSE IF (cfrac <= 0.0) THEN
                  Rval(dpos) = Tsfill
               END IF
               cfrac = 0.0
               dpos = dpos + 1
            END IF

            IF (wdadd == 1) THEN
               !              get ready to increment WDMS counter
               CALL wdatcp(curnxt, CUrdat)
               CUrcnt = CUrcnt + 1
               IF (timchk(CUrdat, gpedat) <= 0) THEN
                  !                 at the group boundary, update start of group date
                  CALL wdatcp(gpedat, Gpsdat)
                  CALL wdatcp(gpedat, tmpdat)
                  newgrp = 1
                  Gpind = Gpind + 1
               END IF
            END IF
         ELSE
            !           a quick get
            frac = frac + Getqra
            IF (abs(Getqra - 1.0) < 1.0E-5) THEN
               !              no transform required
               !               only use data of acceptable quality
               IF (Qualfh >= CUrqua .AND. Qualfl <= CUrqua) Rval(dpos) = CUrval
               dpos = dpos + 1
               frac = 0.0
            ELSE IF (Getqra < 1.0) THEN
               !              dsn interval less than user requested
               IF (Qualfh >= CUrqua .AND. Qualfl <= CUrqua) THEN
                  !                 only use data of acceptable quality
                  !                 data available & 1st time,   so initialize to zero
                  IF (Gttrn <= 1 .AND. cfrac < 1.0E-20) Rval(dpos) = 0.0
                  cfrac = cfrac + Getqra
                  IF (Gttrn == 0) THEN
                     !                    transform is aver
                     Rval(dpos) = Rval(dpos) + Getqra * CUrval
                  ELSE IF (Gttrn == 1) THEN
                     !                    transform is sum
                     Rval(dpos) = Rval(dpos) + CUrval
                  ELSE IF (Gttrn == 2) THEN
                     !                    transform is max
                     IF (CUrval > Rval(dpos)) Rval(dpos) = CUrval
                  ELSE IF (Gttrn == 3) THEN
                     !                    transform is min
                     IF (CUrval < Rval(dpos)) Rval(dpos) = CUrval
                  END IF
               END IF
               IF (abs(frac - 1.0) < 1.0E-5) THEN
                  !                 completed this user interval
                  IF (abs(cfrac - 1.0) > 1.0E-5) THEN
                     !                    some missing data
                     !                   adjust result
                     IF (Gttrn <= 1 .AND. cfrac > 0.0) Rval(dpos) = Rval(dpos) / cfrac
                  END IF
                  dpos = dpos + 1
                  frac = 0.0
                  cfrac = 0.0
               END IF
            ELSE
               !              dsn interval greater than user requested
               icnt = INT(Getqra, KIND=KIND(icnt))
               !              may not start of wdm data boundary
               i = Getqk
               rtmp = CUrval
               !               transform is sum/div
               IF (Gttrn == 1) rtmp = rtmp / Getqra
               Loop_2_1: DO
                  !                 only use data of acceptable quality
                  IF (Qualfh >= CUrqua .AND. Qualfl <= CUrqua) Rval(dpos) = rtmp
                  dpos = dpos + 1
                  i = i + 1
                  IF (i > icnt .OR. dpos > i4nval) THEN
                     !                    assume start on data boundary next time
                     Getqk = 1
                     EXIT Loop_2_1
                  END IF
               END DO Loop_2_1
            END IF
            !           always get the next dsn data value
            CALL wdatcp(curnxt, CUrdat)
            CUrcnt = CUrcnt + 1
         END IF
      ELSE IF (Retcod == -10) THEN
         !        missing entire group
         dpos = egpos + 1
         !        reset where we are in process of getting data
         CALL wdatcp(gpedat, Getdat)
         gtadd = 1
         Retcod = 0
      END IF

      IF (dpos > egpos .AND. newgrp == 0) THEN
         !        at the group boundary, update start of group date
         CALL wdatcp(gpedat, Gpsdat)
         CALL wdatcp(gpedat, tmpdat)
         newgrp = 1
         Gpind = Gpind + 1
      END IF

      IF (dpos > i4nval .OR. Retcod/=0) EXIT Loop_1_2
   END DO Loop_1_2

END SUBROUTINE wtgtqr


SUBROUTINE wtgpsu(Wdmsfl, Ofl)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  summarize data pointer space and amount used for WDM datasets

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Ofl

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  OFL    - Fortran unit number of output report file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dsn, rndp, rtgrp, rtsbyr

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdckdt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wtgprv

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   dsn = 0
   Loop_1_1: DO
      !     loop by dsn
      dsn = dsn + 1
      !         a timeseries dataset
      IF (wdckdt(Wdmsfl, dsn) == 1) CALL wtgprv(Wdmsfl, dsn, Ofl, rtsbyr, rtgrp, rndp)
      IF (dsn >= 32000) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE wtgpsu


SUBROUTINE wtgprv(Wdmsfl, Dsn, Ofl, Rtsbyr, Rtgrp, Rndp)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  recommend rev to TSBYR, TGROUP and NDP

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Ofl
   INTEGER, INTENT(OUT) :: Rtsbyr
   INTEGER, INTENT(INOUT) :: Rtgrp
   INTEGER, INTENT(INOUT) :: Rndp

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  DSN    - Dataset number
   !  OFL    - Fortran unit number of output report file
   !  RTSBYR - Recommended TSBYR
   !  RTGRP  - Recommended TGRP
   !  RNDP   - Recommended NDP

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(6) :: bdat, edat, ldat, rbdat, rldat, sdat
   INTEGER :: dind, dstype, flag, grpcnt, grpptr, i1, j, k, ndp, retc, rrec, tcode, vbtime
   INTEGER, DIMENSION(1) :: itmp
   INTEGER, DIMENSION(5) :: tmp

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL ckdate, copyi, timadd, timdif, wdbsgi, wdschk, wtfndt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   dstype = 1
   CALL wdschk(Wdmsfl, Dsn, dstype, rrec, grpcnt, retc)
   IF (retc == 0) THEN
      dind = wdrcgo(Wdmsfl, rrec)
      ndp = WIbuff(12, dind) - WIbuff(11, dind) - 2
      CALL wtfndt(Wdmsfl, Dsn, i1, rrec, sdat, edat, retc)
      DO j = 27, 30
         !        base date attributes
         k = j - 26
         CALL wdbsgi(Wdmsfl, Dsn, j, i1, bdat(k), retc)
         IF (retc/=0) THEN
            !           not found, use defaults
            IF (j == 27) THEN
               !              year
               bdat(k) = 1900
            ELSE IF (j == 30) THEN
               !              day
               bdat(k) = 0
            ELSE
               !              month or day
               bdat(k) = 1
            END IF
         END IF
      END DO
      bdat(5) = 0
      bdat(6) = 0
      j = 34
      CALL wdbsgi(Wdmsfl, Dsn, j, i1, itmp, retc)
      grpptr = itmp(1)
      CALL timadd(bdat, grpptr, i1, ndp, ldat)

      IF (Ofl > 0) THEN
         !        write out summary
         WRITE(Ofl, 99001) Dsn, grpptr, ndp, bdat, ldat, grpcnt, sdat, edat

         !        + + + OUTPUT FORMATS + + +
         99001 FORMAT(3I5, 5X, 2(i5, 5I3), /, i15, 5X, 2(i5, 5I3))
      END IF

      !     calc recommendations

      !     number of data pointers to max possible
      dind = wdrcgo(Wdmsfl, rrec)
      Rndp = 512 - WIbuff(11, dind) - 3
      IF (Ofl > 0 .AND. (Rndp <= 10 .OR. Rndp > 400)) THEN
         j = 5
         CALL copyi(j, WIbuff(8, dind), tmp)
         WRITE(Ofl, 99004) Dsn, tmp
         99004 FORMAT(i5, " ****", 5I5)
      END IF

      !     assume no change to base date
      Rtsbyr = bdat(1)
      !     assume no change to group pointers
      Rtgrp = grpptr
      !     if next value shows up on ouput, no change possible
      tcode = -1
      !     default rev base date to current base date
      j = 6
      CALL copyi(j, bdat, rbdat)
      !     calc new end of data
      CALL timadd(rbdat, grpptr, i1, Rndp, rldat)
      IF (sdat(1) > 0) THEN
         !        data present, change may be possilbe
         !        base date forward if possible
         CALL timdif(bdat, sdat, grpptr, i1, j)
         IF (j > 6) THEN
            !           move base date up
            k = j - 6
            CALL timadd(bdat, grpptr, i1, k, rbdat)
            IF (rbdat(1) > bdat(1)) Rtsbyr = rbdat(1)
         END IF

         IF (grpptr >= 6) THEN
            !           month if possible for hourly or less data
            j = 85
            CALL wdbsgi(Wdmsfl, Dsn, j, i1, itmp, retc)
            vbtime = itmp(1)
            IF (vbtime == 1) THEN
               !              const interval, what is it?
               j = 17
               CALL wdbsgi(Wdmsfl, Dsn, j, i1, itmp, retc)
               tcode = itmp(1)
               IF (tcode <= 3) THEN
                  !                 hourly or less, worth a switch if possible
                  j = 5
                  CALL timadd(rbdat, j, i1, Rndp, rldat)
                  CALL ckdate(edat, rldat, flag)
                  IF (flag == -1) THEN
                     !                    new end date follows end of data, be sure some space
                     CALL timdif(edat, rldat, j, i1, k)
                     IF (k > 12) THEN
                        !                       rev group pointers
                        Rtgrp = 5
                        CALL timadd(rbdat, Rtgrp, i1, Rndp, rldat)
                     END IF
                  END IF
               END IF
            ELSE IF (Ofl > 0) THEN
               WRITE(Ofl, 99002)
               99002 FORMAT("   VBTIME is variable for this DSN,", &
                     " change to const if possible")
            END IF
         END IF
      END IF
      IF (Ofl > 0) THEN
         WRITE(Ofl, 99003) Rtgrp, tcode, Rndp, rbdat, rldat
         99003 FORMAT(i10, 2I5, 2(i5, 5I3))
      END IF
   END IF

END SUBROUTINE wtgprv

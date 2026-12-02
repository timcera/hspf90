! SUBROUTINE wdtgtq was moved from '../WDTMS3.F90'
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

! SUBROUTINE wdtgqr was moved from '../WDTMS3.F90'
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

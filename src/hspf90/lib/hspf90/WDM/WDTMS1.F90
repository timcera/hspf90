!

SUBROUTINE wdtget(Wdmsfl, Dsn, Delt, Dates, Nval, Dtran, Qualfg, Tunits, Rval, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  gets timeseries information from the WDMSFL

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
   INTEGER :: compfg, getqk, gpflg, gpind, gposen, ldsn, ltstep, ltunit, lwdmfl, rind, tcode, &
         tdsfrc, tgroup, tsform, tspsc1, tspsc2, tsptad, tsstep, vbtime
   REAL :: defval, getqra, rtmp, tolr, tsfill
   INTEGER, DIMENSION(6) :: enddat, getdat, gpsdat
   INTEGER(KIND=INT32) :: i4nval

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdatcp, wid2ud, wtdspx, wtfndg, wtgtvl, wtpmck, wtscsc, zipr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i4nval = Nval
   ltstep = Delt
   ltunit = Tunits
   gpflg = 1
   tsfill = 0.0
   CALL wid2ud(Wdmsfl, Dsn, lwdmfl, ldsn)

   !  check the user supplied parameters
   CALL wtpmck(gpflg, Dtran, Dates, Nval, Qualfg, ltstep, ltunit, Retcod)
   !       check the data set and figure out which groups have been req.
   IF (Retcod == 0) CALL wtfndg(lwdmfl, ldsn, gpflg, Dates, ltstep, ltunit, i4nval, tdsfrc, &
         tsfill, tgroup, tolr, tsptad, gpind, gposen, gpsdat, enddat, &
         Retcod)
   !  fill in RVAL with defaults
   defval = tsfill
   !  max
   IF (Dtran == 2) defval = -1.0E30
   !  min
   IF (Dtran == 3) defval = 1.0E30
   CALL zipr(Nval, defval, Rval)

   IF (Retcod == 0) THEN
      !     get additional parameters
      rind = wdrcgo(lwdmfl, tdsfrc)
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
      CALL wtgtvl(lwdmfl, ldsn, gposen, Nval, ltunit, ltstep, Dtran, Qualfg, enddat, tdsfrc, &
            tsfill, tgroup, getqk, getqra, vbtime, Rval, getdat, gpsdat, gpind, Retcod)
   END IF

END SUBROUTINE wdtget


SUBROUTINE wtscsc(Tunits, Tsstep, Tspsec)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  converts the given time units and time step to seconds

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Tunits
   INTEGER, INTENT(IN) :: Tsstep
   INTEGER, INTENT(INOUT) :: Tspsec

   !  + + + ARGUMENT DEFINITIONS + + +
   !  TUNITS - time units
   !  TSSTEP - time step
   !  TSPSEC - time in seconds

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Tspsec = Tsstep
   SELECT CASE (Tunits)
   CASE (1)
      RETURN
   CASE (2)
      GOTO 200
   CASE (3)
      GOTO 100
   CASE (4)
   END SELECT
   !  day units to hours
   Tspsec = Tspsec * 24
   !  hours to minutes
   100 Tspsec = Tspsec * 60
   !  minutes to seconds
   200 Tspsec = Tspsec * 60

END SUBROUTINE wtscsc


SUBROUTINE wtpmck(Gpflg, Dxx, Dates, Nval, Qualvl, Ltstep, Ltunit, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  checks the parameters supplied to either WDTPUT or WDTGET

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Gpflg
   INTEGER, INTENT(IN) :: Dxx
   INTEGER, INTENT(IN), DIMENSION(6) :: Dates
   INTEGER, INTENT(IN) :: Nval
   INTEGER, INTENT(IN) :: Qualvl
   INTEGER, INTENT(INOUT) :: Ltstep
   INTEGER, INTENT(INOUT) :: Ltunit
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  GPFLG  - get/put flag
   !  1 - get
   !  2 - put
   !  DXX    - transform or overwrite flag
   !  DATES  - starting date
   !  NVAL   - number of values
   !  QUALVL - quality of data code
   !  LTSTEP - time step
   !  LTUNIT - time units
   !  RETCOD - return code
   !  0 - everything is O.K.
   !  -8 - invalid date
   !  -20 - problem with one or more of following:
   !  GPFLG, DXX, NVAL, QUALVL, LTSTEP, LTUNIT

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, DIMENSION(7), SAVE :: conv

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: donfg, i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA conv/60, 60, 24, 999, 12, 100, 999/

   !  + + + EXTERNALS + + +
   EXTERNAL tsbini

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Retcod = 0

   !  may need to initialize time-series buffer stuff
   CALL tsbini

   !  check dates
   IF (Dates(1) < 1 .OR. Dates(1) > 32000 .OR. Dates(2) < 1 .OR. Dates(2) > 12 .OR. Dates(3) < 1 &
         .OR. &
         Dates(3) > 31 .OR. Dates(4) < 0 .OR. Dates(4) > 24 .OR. Dates(5) < 0 .OR. Dates(5) > 59 &
         .OR. &
         Dates(6) < 0 .OR. Dates(6) > 59) Retcod = -8
   !  check DXX (DTRAN for get, DTOVWR for put)
   !       bad parameter
   IF (Dxx < 0 .OR. (Gpflg == 1 .AND. Dxx > 3) .OR. (Gpflg == 2 .AND. Dxx > 0)) Retcod = -20
   !  check other parameters
   !       bad parameter
   IF (Nval < 1 .OR. Ltunit < 1 .OR. Ltunit > 7 .OR. Qualvl < 0 .OR. Qualvl > 31) Retcod = -20
   IF (Retcod == 0) THEN
      !     check LTSTEP with regard to specified LTUNIT
      i = Ltunit
      donfg = 0
      Loop_1_1: DO
         IF (mod(Ltstep, conv(i)) == 0) THEN
            Ltstep = Ltstep / conv(i)
            i = i + 1
            Ltunit = i
         ELSE
            donfg = 1
         END IF
         IF (donfg/=0) THEN
            !         bad parameter
            IF (Ltstep < 1 .OR. Ltstep > 63) Retcod = -20
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   END IF

END SUBROUTINE wtpmck


SUBROUTINE wtfndg(Wdmsfl, Dsn, Gpflg, Dates, Ltstep, Ltunit, I4nval, Tdsfrc, Tsfill, Tgroup, Tolr, &
      Tsptad, Gposst, Gposen, Gpsdat, Enddat, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hspf_shared_buffer_state, ONLY: &
         wibuff, &
         wrbuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  check the data set,
   !  computes ending date, start and end group pointers and
   !  number of values to skip in first group

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Gpflg
   INTEGER, DIMENSION(6), INTENT(IN) :: Dates
   INTEGER, INTENT(IN) :: Ltstep
   INTEGER, INTENT(IN) :: Ltunit
   INTEGER(KIND=INT32), INTENT(IN) :: I4nval
   INTEGER, INTENT(OUT) :: Tdsfrc
   REAL, INTENT(OUT) :: Tsfill
   INTEGER, INTENT(OUT) :: Tgroup
   REAL, INTENT(OUT) :: Tolr
   INTEGER, INTENT(OUT) :: Tsptad
   INTEGER, INTENT(OUT) :: Gposst
   INTEGER, INTENT(OUT) :: Gposen
   INTEGER, DIMENSION(6), INTENT(OUT) :: Gpsdat
   INTEGER, DIMENSION(6), INTENT(OUT) :: Enddat
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DSN    - timeseries data-set number
   !  GPFLG  - get/put flag
   !  1 - get
   !  2 - put
   !  DATES  - starting date
   !  LTSTEP - time step
   !  LTUNIT - time units
   !  I4NVAL - number of values
   !  TDSFRC - first record in data set
   !  TSFILL - missing data filler code
   !  TGROUP - data group pointer units
   !  TOLR   - compression tolerance
   !  TSPTAD - put data transform code
   !  GPOSST - start data group pointer index
   !  GPOSEN - end data group pointer index
   !  GPSDAT - start date of first group
   !  ENDDAT - end date for get or put
   !  RETCOD - return code
   !  0 - everything O.K.
   !  -14 - date specified not within valid range for data set
   !  -81 - data set does not exist
   !  -82 - data set exists, but is wrong DSTYP
   !  -84 - data set number out of range
   !  -85 - trying to write to a read-only data set

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dstyp, grcnt, i, pdat, pdatv, rind, tgrpst
   INTEGER(KIND=INT32) :: grpoff, tgrnum
   INTEGER, DIMENSION(6) :: tbsdat

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: timchk, wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL timadd, timcnv, timdif, wdscha, wtdspm, wtsgrp

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  check basics about data set
   dstyp = 1
   CALL wdscha(Wdmsfl, Dsn, dstyp, Gpflg, Tdsfrc, grcnt, Retcod)

   IF (Retcod == 0) THEN
      !     get data-set parameters
      rind = wdrcgo(Wdmsfl, Tdsfrc)
      CALL wtdspm(Wdmsfl, WIbuff(1, rind), WRbuff(1, rind), Tsfill, Tgroup, Tolr, tbsdat, Tsptad)

      !     calculate pointer to first group pointer
      pdat = WIbuff(11, rind)
      tgrpst = pdat + 2

      !     calculate max number of group pointers
      pdatv = WIbuff(12, rind)
      tgrnum = pdatv - pdat - 2

      !     calculate ending date
      CALL timadd(Dates, Ltunit, Ltstep, I4nval, Enddat)

      !     convert end date to old date format
      CALL timcnv(Enddat)

      !     determine beginning of first group
      CALL wtsgrp(Dates, Tgroup, Gpsdat)

      IF (timchk(tbsdat, Gpsdat) == -1) THEN
         !        base year after start of data to add
         grpoff = -1
      ELSE
         !        determine starting pointer index
         i = 1
         CALL timdif(tbsdat, Gpsdat, Tgroup, i, grpoff)
      END IF
      !         date specified not within valid range for data set
      IF (grpoff < 0 .OR. grpoff >= tgrnum) Retcod = -14
      Gposst = tgrpst + grpoff

      !     determine ending pointer index
      i = 1
      CALL timdif(tbsdat, Enddat, Tgroup, i, grpoff)
      IF (grpoff < 0 .OR. grpoff >= tgrnum) THEN
         !        date specified not within valid range for data set
         Retcod = -14
      ELSE
         !        do we end exactly on boundary
         CALL wtsgrp(Enddat, Tgroup, tbsdat)
         !           yes, we do
         IF (timchk(Enddat, tbsdat) == 0) grpoff = grpoff - 1
         Gposen = tgrpst + grpoff
      END IF
   END IF

END SUBROUTINE wtfndg


SUBROUTINE wtdspm(Wdmsfl, Tibuff, Trbuff, Tsfill, Tgroup, Tolr, Tbsdat, Tsptad)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  obtains values for a variety of TIMSER parms from labels
   !  or defaults

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER(KIND=INT32), DIMENSION(512), INTENT(IN) :: Tibuff
   REAL, INTENT(IN), DIMENSION(512) :: Trbuff
   REAL, INTENT(OUT) :: Tsfill
   INTEGER, INTENT(OUT) :: Tgroup
   REAL, INTENT(OUT) :: Tolr
   INTEGER, INTENT(INOUT), DIMENSION(6) :: Tbsdat
   INTEGER, INTENT(OUT) :: Tsptad

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  TIBUFF - data-set label - integer version
   !  TRBUFF - data-set label - decimal version
   !  TSFILL - missing data filler code
   !  TGROUP - data group pointer units
   !  TOLR   - compression tolerance
   !  TBSDAT - beginning date of data
   !  TSPTAD - put data transform code

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, pos, saind

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdsasv

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wtbyfx

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  set default dates
   Tbsdat(1) = -999
   Tbsdat(2) = 1
   Tbsdat(3) = 1
   Tbsdat(4) = 0
   Tbsdat(5) = 0
   Tbsdat(6) = 0

   !  get beginning date pointers
   DO i = 1, 4
      saind = i + 26
      pos = wdsasv(saind, Tibuff)
      !         from label
      IF (pos > 0) Tbsdat(i) = Tibuff(pos)
   END DO

   !  get missing data filler code
   saind = 32
   pos = wdsasv(saind, Tibuff)
   IF (pos > 0) THEN
      !     from label
      Tsfill = Trbuff(pos)
   ELSE
      !     default
      Tsfill = 0.0
   END IF

   !  get units for data group pointer
   saind = 34
   pos = wdsasv(saind, Tibuff)
   IF (pos > 0) THEN
      !     from label
      Tgroup = Tibuff(pos)
   ELSE
      !     default
      Tgroup = 6
   END IF

   !  get compression tolerance
   saind = 36
   pos = wdsasv(saind, Tibuff)
   IF (pos > 0) THEN
      !     from label
      Tolr = Trbuff(pos)
   ELSE
      !     default
      Tolr = 1.0E-8
   END IF

   !  get put transform code
   saind = 60
   pos = wdsasv(saind, Tibuff)
   IF (pos > 0) THEN
      !     from label
      Tsptad = Tibuff(pos)
   ELSE
      !     default
      Tsptad = 0
   END IF

   !       missing base year attribute, add it
   IF (Tbsdat(1) == -999) CALL wtbyfx(Wdmsfl, Tibuff(5), Tgroup, Tbsdat(1))

END SUBROUTINE wtdspm


SUBROUTINE wtbyfx(Wdmsfl, Dsn, Tgroup, Tbsyr)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  add base year attribute to a timeseries data set

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Tgroup
   INTEGER, INTENT(INOUT) :: Tbsyr

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DSN    - timeseries data-set number
   !  TGROUP - data group pointer units
   !  TBSYR  - base year

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(6) :: basdat, gpdat
   INTEGER :: dpcnt, gind, goff, gpind, gpptr, grec, gval, i, pdat, psaval, retcod, rind, saind, &
         salen, satyp, tdsfrc

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL timdif, wdatsp, wddsck, wdptsp, wdrcup, wdsasp

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  determine where data set starts
   CALL wddsck(Wdmsfl, Dsn, tdsfrc, retcod)
   !  bring label into memory
   rind = wdrcgo(Wdmsfl, tdsfrc)
   !  where does data start
   pdat = WIbuff(11, rind)
   !  how many data groups are present
   dpcnt = WIbuff(pdat, rind)
   IF (dpcnt > 0) THEN
      !     data is present, find out what base year was assumed to be
      gpptr = 0
      gpind = pdat + 1
      Loop_1_1: DO
         !        loop to look for data
         gpind = gpind + 1
         IF (WIbuff(gpind, rind) > 0) THEN
            !           data exist in this group
            gpptr = WIbuff(gpind, rind)
            !           find where group starts
            CALL wdptsp(gpptr, grec, goff)
            gind = wdrcgo(Wdmsfl, grec)
            !           find group where data begins
            CALL wdatsp(WIbuff(goff, gind), gpdat)
            !           set other dates
            gpdat(5) = 0
            gpdat(6) = 0
            basdat(1) = 1899
            basdat(2) = 1
            basdat(3) = 1
            basdat(4) = 0
            basdat(5) = 0
            basdat(6) = 0
            i = 1
            CALL timdif(basdat, gpdat, Tgroup, i, gval)
            !           convert units to groups
            gpind = gpind - pdat - 2
            IF (gpind == gval) THEN
               !              old case
               Tbsyr = 1899
            ELSE
               !              new case
               Tbsyr = 1900
            END IF
         END IF
         IF (gpptr/=0) EXIT Loop_1_1
      END DO Loop_1_1
   ELSE
      !     no data, default base year
      Tbsyr = 1900
   END IF
   !  write base year attribute on label to avoid this next time
   saind = 27
   salen = 1
   satyp = 1
   !  be sure label in memory
   rind = wdrcgo(Wdmsfl, tdsfrc)
   !  where do we put it?
   CALL wdsasp(saind, salen, satyp, WIbuff(1, rind), psaval, retcod)
   IF (retcod == 0) THEN
      !     added attribute space successfully, fill in value
      WIbuff(psaval, rind) = Tbsyr
      CALL wdrcup(Wdmsfl, rind)
   END IF

END SUBROUTINE wtbyfx


SUBROUTINE wtdspx(Tibuff, Compfg, Tsform, Vbtime, Tsstep, Tcode)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  obtains values for a variety of timeseries parms from labels
   !  or defaults

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER(KIND=INT32), DIMENSION(512), INTENT(IN) :: Tibuff
   INTEGER, INTENT(OUT) :: Compfg
   INTEGER, INTENT(OUT) :: Tsform
   INTEGER, INTENT(OUT) :: Vbtime
   INTEGER, INTENT(OUT) :: Tsstep
   INTEGER, INTENT(OUT) :: Tcode

   !  + + + ARGUMENT DEFINITIONS + + +
   !  TIBUFF - data-set label - integer version
   !  COMPFG - compression flag
   !  TSFORM - form of data
   !  VBTIME - variable time step option
   !  TSSTEP - timeseries timestep
   !  TCODE  - timeseries time code

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: pos, saind

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdsasv

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  get compression flag
   saind = 83
   pos = wdsasv(saind, Tibuff)
   IF (pos > 0) THEN
      !     available from label
      Compfg = Tibuff(pos)
      !     write(99,*) 'compfg from label:',COMPFG
   ELSE
      !     default to compressed
      Compfg = 1
   END IF

   !  form of data
   saind = 84
   pos = wdsasv(saind, Tibuff)
   IF (pos > 0) THEN
      !     available from label
      Tsform = Tibuff(pos)
   ELSE
      !     default to mean
      Tsform = 1
   END IF

   !  variable time step option
   saind = 85
   pos = wdsasv(saind, Tibuff)
   IF (pos > 0) THEN
      !     available from label
      Vbtime = Tibuff(pos)
   ELSE
      !     default to time step may vary
      Vbtime = 2
   END IF

   !  time step
   saind = 33
   pos = wdsasv(saind, Tibuff)
   IF (pos > 0) THEN
      !     available from label
      Tsstep = Tibuff(pos)
   ELSE
      !     no default
      Tsstep = -999
   END IF

   !  time units
   saind = 17
   pos = wdsasv(saind, Tibuff)
   IF (pos > 0) THEN
      !     available from label
      Tcode = Tibuff(pos)
   ELSE
      !     no default
      Tcode = -999
   END IF

END SUBROUTINE wtdspx


SUBROUTINE wtskvl(Wdmsfl, Gpind, Gpsdat, Stdat, Tdsfrc, Tsfill, Tgroup, Badjfg, Addafg, Vbtime, &
      Currec, Curbks, Curpos, Curnov, Curval, Preval, Curtst, Curtun, Curcmp, Curqua, &
      Curcnt, Curdat, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  skips values within a WDMSFL timeseries group, also
   !  outputs current block information in common CWTSDS, also
   !  end of group date

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Gpind
   INTEGER, DIMENSION(6), INTENT(IN) :: Gpsdat
   INTEGER, DIMENSION(6), INTENT(IN) :: Stdat
   INTEGER, INTENT(IN) :: Tdsfrc
   REAL, INTENT(IN) :: Tsfill
   INTEGER, INTENT(IN) :: Tgroup
   INTEGER, INTENT(IN) :: Badjfg
   INTEGER, INTENT(IN) :: Addafg
   INTEGER, INTENT(IN) :: Vbtime
   INTEGER, INTENT(OUT) :: Currec
   INTEGER, INTENT(INOUT) :: Curbks
   INTEGER, INTENT(INOUT) :: Curpos
   INTEGER(KIND=INT32), INTENT(OUT) :: Curnov
   REAL, INTENT(OUT) :: Curval
   REAL, INTENT(OUT) :: Preval
   INTEGER, INTENT(OUT) :: Curtst
   INTEGER, INTENT(OUT) :: Curtun
   INTEGER, INTENT(INOUT) :: Curcmp
   INTEGER, INTENT(INOUT) :: Curqua
   INTEGER(KIND=INT32), INTENT(INOUT) :: Curcnt
   INTEGER, DIMENSION(6), INTENT(OUT) :: Curdat
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  GPIND  - group index number
   !  GPSDAT - starting date of group
   !  STDAT  - date to skip to
   !  TDSFRC - first record in data set
   !  TSFILL - missing data filler code
   !  TGROUP - data group pointer units
   !  BADJFG - block adjustment for efficiency flag
   !  0 - no
   !  1 - yes
   !  ADDAFG - data present flag
   !  VBTIME - variable timestep indicator
   !  CURREC - current record number
   !  CURBKS - starting position of current block within current record
   !  CURPOS - current position in current block
   !  CURNOV - current number of values in current block
   !  CURVAL - current value
   !  PREVAL - previous value
   !  CURTST - current time step
   !  CURTUN - current time units
   !  CURCMP - current compression code
   !  CURQUA - current quality code
   !  CURCNT - current position within block
   !  CURDAT - current date of start of current value
   !  RETCOD - return code
   !  0 - everything O.K.
   !  -10 - no data in this group
   !  -11 - no non missing data, data has not started yet
   !  -21 - date from WDM doesn't match expected date

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(6) :: bledat, blsdat

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wtskvx

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL wtskvx(Wdmsfl, Gpind, Gpsdat, Stdat, Tdsfrc, Tsfill, Tgroup, Badjfg, Addafg, Vbtime, &
         Currec, Curbks, Curpos, Curnov, Curval, Preval, Curtst, Curtun, Curcmp, Curqua, &
         Curcnt, Curdat, Retcod, blsdat, bledat)

END SUBROUTINE wtskvl


SUBROUTINE wtskvx(Wdmsfl, Gpind, Gpsdat, Stdat, Tdsfrc, Tsfill, Tgroup, Badjfg, Addafg, Vbtime, &
      Currec, Curbks, Curpos, Curnov, Curval, Preval, Curtst, Curtun, Curcmp, Curqua, &
      Curcnt, Curdat, Retcod, Blsdat, Bledat)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hspf_shared_buffer_state, ONLY: &
         recno, &
         wibuff, &
         wrbuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  skips values within a WDMSFL TIMESERIES group, also
   !  returns current block information and end of group date
   !  can fill an empty group with dummy data if ADDAFG=1

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Gpind
   INTEGER, DIMENSION(6), INTENT(IN) :: Gpsdat
   INTEGER, DIMENSION(6), INTENT(IN) :: Stdat
   INTEGER, INTENT(IN) :: Tdsfrc
   REAL, INTENT(IN) :: Tsfill
   INTEGER, INTENT(IN) :: Tgroup
   INTEGER, INTENT(IN) :: Badjfg
   INTEGER, INTENT(IN) :: Addafg
   INTEGER, INTENT(IN) :: Vbtime
   INTEGER, INTENT(OUT) :: Currec
   INTEGER, INTENT(INOUT) :: Curbks
   INTEGER, INTENT(INOUT) :: Curpos
   INTEGER(KIND=INT32), INTENT(OUT) :: Curnov
   REAL, INTENT(OUT) :: Curval
   REAL, INTENT(OUT) :: Preval
   INTEGER, INTENT(OUT) :: Curtst
   INTEGER, INTENT(OUT) :: Curtun
   INTEGER, INTENT(INOUT) :: Curcmp
   INTEGER, INTENT(INOUT) :: Curqua
   INTEGER(KIND=INT32), INTENT(INOUT) :: Curcnt
   INTEGER, DIMENSION(6), INTENT(OUT) :: Curdat
   INTEGER, INTENT(INOUT) :: Retcod
   INTEGER, DIMENSION(6), INTENT(OUT) :: Blsdat
   INTEGER, DIMENSION(6), INTENT(OUT) :: Bledat

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  GPIND  - group index number
   !  GPSDAT - starting date of group
   !  STDAT  - data to skip to
   !  TDSFRC - first record in data set
   !  TSFILL - missing data filler code
   !  TGROUP - data group pointer units
   !  BADJFG - block adjustment for efficiency flag
   !  0 - no
   !  1 - yes
   !  ADDAFG - data present flag
   !  VBTIME - variable timestep indicator
   !  CURREC - current record number
   !  CURBKS - starting position of current block within current record
   !  CURPOS - current position in current block
   !  CURNOV - current number of values in current block
   !  CURVAL - current value
   !  PREVAL - previous value
   !  CURTST - current time step
   !  CURTUN - current time units
   !  CURCMP - current compression code
   !  CURQUA - current quality code
   !  CURCNT - current position within block
   !  CURDAT - current date of start of current value
   !  RETCOD - return code
   !  0 - everything O.K.
   !  -10 - no data in this group
   !  -11 - no non missing data, data has not started yet
   !  -21 - date from WDM doesn't match expected date
   !  BLSDAT - block start date array
   !  BLEDAT - block end date

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER(KIND=INT32) :: bcw, gpptr, gval, i4one, i4tmp, i4zro, lval, numskp, sval, tdfree
   INTEGER :: chk, dind, egpflg, gtstep, gtunit, i, minqua, pdat, pos, rind, saind, tsprec
   INTEGER, DIMENSION(6) :: gpedat, tdat, tstdat

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: timchk, wdrcgo, wdrcgx, wdsasv
   INTEGER(KIND=INT32), EXTERNAL :: wbcwcl, wdatcl, wdptcl

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL timadd, timdif, wbcwsp, wbcwsq, wdatcp, wdatsp, wdptsp, wdrcup, wdskbk, wtegrp, wtnwbk

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Retcod = 0
   i4zro = 0
   i4one = 1
   dind = wdrcgo(Wdmsfl, Tdsfrc)
   gpptr = WIbuff(Gpind, dind)
   IF (gpptr == i4zro) THEN
      IF (Addafg == 0) THEN
         !        no data in this group
         Retcod = -10
      ELSE
         !        this group doesnt exist yet, create it with dummy data
         !        time step
         saind = 33
         pos = wdsasv(saind, WIbuff(1, dind))
         IF (pos > 0) THEN
            !           from label
            gtstep = WIbuff(pos, dind)
         ELSE
            !           default
            gtstep = 1
         END IF
         !        figure out where free space starts
         pdat = WIbuff(11, dind)
         tdfree = WIbuff(pdat + 1, dind)
         !        get pointer record flag from label if available
         saind = 31
         i = wdsasv(saind, WIbuff(1, dind))
         IF (i > 0) THEN
            !           from label
            tsprec = WIbuff(i, dind)
         ELSE
            !           default pointer new record flag to no
            tsprec = 0
         END IF
         CALL wdptsp(tdfree, Currec, Curpos)
         IF (tsprec == 1 .OR. Curpos > 510 .OR. Curpos == 0) THEN
            !           the new group will start on a new record, it follows current
            i = 0
            rind = wdrcgx(Wdmsfl, i, Currec)
            Curpos = 5
            Currec = REcno(rind)
         END IF
         !        calc the group pointer to go into the directory later
         gpptr = wdptcl(Currec, Curpos)
         !        fill in date field and undefined values in the new group
         rind = wdrcgo(Wdmsfl, Currec)
         WIbuff(Curpos, rind) = wdatcl(Gpsdat)
         Curbks = Curpos + 1
         Curpos = Curbks + 1
         Curcmp = 1
         Curqua = 31
         IF (Vbtime/=2) THEN
            !           need constant interval data
            gtunit = Addafg
         ELSE
            !           use most efficient units
            gtunit = Tgroup
            gtstep = 1
         END IF
         !        find end of group
         CALL wtegrp(Gpsdat, Tgroup, gpedat)
         Loop_1_1: DO
            !           find number of intervals in group
            CALL timdif(Gpsdat, gpedat, gtunit, gtstep, gval)
            !           be sure we end on a group boundary
            CALL timadd(Gpsdat, gtunit, gtstep, gval, tdat)
            !           check boundary of starting date
            CALL timdif(Gpsdat, Stdat, gtunit, gtstep, sval)
            CALL timadd(Gpsdat, gtunit, gtstep, sval, tstdat)
            egpflg = 0
            IF (timchk(tdat, gpedat)/=0 .OR. timchk(tstdat, Stdat)/=0) THEN
               !              oops, did not end on a group boundary
               !              or data start not on boundary
               egpflg = 1
               gtunit = gtunit - 1
            END IF
            IF (egpflg/=1) THEN
               DO
                  !                 fill new group with dummy values
                  lval = gval
                  i4tmp = 32767
                  IF (lval > i4tmp) lval = i4tmp
                  WIbuff(Curbks, rind) = wbcwcl(lval, gtstep, gtunit, Curcmp, Curqua)
                  WRbuff(Curpos, rind) = Tsfill
                  Curpos = Curpos + 1
                  CALL wtnwbk(Wdmsfl, Currec, Curpos, Curbks)
                  rind = wdrcgo(Wdmsfl, Currec)
                  gval = gval - lval
                  IF (gval <= i4zro) THEN
                     CALL wdrcup(Wdmsfl, rind)
                     !                    update the directory
                     dind = wdrcgo(Wdmsfl, Tdsfrc)
                     pdat = WIbuff(11, dind)
                     !                    update active group counter
                     WIbuff(pdat, dind) = WIbuff(pdat, dind) + 1
                     !                    update the data-set free space pointer
                     tdfree = wdptcl(Currec, Curbks)
                     WIbuff(pdat + 1, dind) = tdfree
                     !                    pointer to this groups data
                     WIbuff(Gpind, dind) = gpptr
                     !                    write out the revised directory
                     CALL wdrcup(Wdmsfl, dind)
                     EXIT Loop_1_1
                  END IF
               END DO
            END IF
         END DO Loop_1_1
      END IF
   END IF

   IF (Retcod == 0) THEN
      !     split up the pointer into record and offset
      CALL wdptsp(gpptr, Currec, Curpos)
      !     get the starting record of the group
      dind = wdrcgo(Wdmsfl, Currec)
      !     check date from WDMS with expected date
      CALL wdatsp(WIbuff(Curpos, dind), Blsdat)
      Blsdat(5) = 0
      Blsdat(6) = 0
      !         date from WDM doesn't match expected date
      IF (timchk(Blsdat, Gpsdat)/=0) Retcod = -21
   END IF
   IF (Retcod == 0) THEN
      !     increment the offset to position of first BCW
      Curbks = Curpos
      numskp = 1
      minqua = 31
      Loop_1_2: DO
         !        skip to next BCW
         CALL wdskbk(Wdmsfl, numskp, Currec, Curbks)
         !        be sure record is in buffer
         dind = wdrcgo(Wdmsfl, Currec)
         !        get the BCW
         bcw = WIbuff(Curbks, dind)
         !        split up the BCW
         IF (Badjfg == 0) THEN
            CALL wbcwsp(bcw, Curnov, Curtst, Curtun, Curcmp, Curqua)
         ELSE
            CALL wbcwsq(bcw, Curnov, Curtst, Curtun, Curcmp, Curqua)
         END IF
         IF (Curqua < minqua) minqua = Curqua
         !        find the end of this block
         CALL timadd(Blsdat, Curtun, Curtst, Curnov, Bledat)
         !        are we before of after the start we are after
         chk = timchk(Bledat, Stdat)
         IF (chk >= 0) THEN
            !           more values to skip, prepare to skip to next block
            numskp = 2
            !             uncompressed, skip number of values + bcw
            IF (Curcmp == 0) numskp = Curnov + 1
            CALL wdatcp(Bledat, Blsdat)
         ELSE
            !           we are in the block we want
            !           recalc BCW without adjustment JLK 3/18/87
            CALL wbcwsp(bcw, Curnov, Curtst, Curtun, Curcmp, Curqua)
            !           set NUMSKP to stop skipping
            numskp = 0
            !           figure out where in block
            CALL timdif(Blsdat, Stdat, Curtun, Curtst, Curcnt)
            !             reset boundary case
            IF (Curcnt < 0) Curcnt = 0
            !           figure out which date we are on
            CALL timadd(Blsdat, Curtun, Curtst, Curcnt, Curdat)
            !           update the current position if on boundary
            chk = timchk(Curdat, Stdat)
            !             reset boundary case
            IF (chk >= 0) Curcnt = Curcnt + 1
            IF (Curcnt > Curnov) THEN
               !              we are at the beginning of next block, skip to it
               numskp = 2
               !               uncompressed, skip number of values + bcw
               IF (Curcmp == 0) numskp = Curnov + 1
               CALL wdatcp(Bledat, Blsdat)
            END IF
         END IF
         IF (numskp == i4zro) THEN
            !           calculate the current value
            Curpos = Curbks + 1
            !         where is the current value
            IF (Curcmp == 0) Curpos = Curbks + Curcnt
            Curval = WRbuff(Curpos, dind)
            !           calculate the previous value
            IF (Curcnt > i4one) THEN
               !              skip ahead
               numskp = Curbks + 1
               !           where is the previous value
               IF (Curcmp == 0) numskp = Curbks + Curcnt - 1
               Preval = WRbuff(numskp, dind)
            ELSE
               !              don't know where previous value is
               Preval = Tsfill
            END IF
            !         no non missing data, data has not started yet
            IF (Addafg == 0 .AND. minqua == 31) Retcod = -11
            EXIT Loop_1_2
         END IF
      END DO Loop_1_2
   END IF

END SUBROUTINE wtskvx


SUBROUTINE wdskbk(Wdmsfl, Numskp, Currec, Curpos)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  skips to next WDMSFL block

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER(KIND=INT32), INTENT(IN) :: Numskp
   INTEGER, INTENT(INOUT) :: Currec
   INTEGER, INTENT(INOUT) :: Curpos

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  NUMSKP - number of elements to skip
   !  CURREC - current record number
   !  CURPOS - current position within record

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: rind

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Curpos = Curpos + Numskp
   !       force new record
   IF (Curpos == 512) Curpos = 513
   IF (Curpos > 512) THEN
      Loop_1_1: DO
         !        new record needed
         rind = wdrcgo(Wdmsfl, Currec)
         !        get the pointer to next record
         Currec = WIbuff(4, rind)
         Curpos = Curpos - 508
         IF (Curpos <= 512) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

END SUBROUTINE wdskbk


SUBROUTINE wtgtvl(Wdmsfl, Dsn, Gposen, Nval, Gttun, Gttst, Gttrn, Qualfg, Enddat, Tdsfrc, Tsfill, &
      Tgroup, Getqk, Getqra, Vbtime, Rval, Getdat, Gpsdat, Gpind, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hspf_current_timeseries_state, ONLY: &
         currec, &
         curbks, &
         curpos, &
         curtst, &
         curtun, &
         curcmp, &
         curqua, &
         curdat, &
         curnov, &
         curcnt, &
         curval, &
         preval
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  fills in RVAL array with data values from WDMS DSN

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
               Vbtime, CUrrec, CUrbks, CUrpos, CUrnov, CUrval, PReval, CUrtst, CUrtun, &
               CUrcmp, CUrqua, CUrcnt, CUrdat, Retcod)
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
                  CUrpos, CUrdat, CUrval, curnxt)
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
               IF (Qualfg >= CUrqua) Rval(dpos) = CUrval
               dpos = dpos + 1
               frac = 0.0
            ELSE IF (Getqra < 1.0) THEN
               !              dsn interval less than user requested
               IF (Qualfg >= CUrqua) THEN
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

END SUBROUTINE wtgtvl


SUBROUTINE wtgtnv(Wdmsfl, Curcnt, Curnov, Curcmp, Currec, Curbks, Curtst, Curtun, Curqua, Curpos, &
      Curdat, Curval, Curnxt)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hspf_shared_buffer_state, ONLY: &
         wibuff, &
         wrbuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  routine to get the next value from a WDS timeseries DSN

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER(KIND=INT32), INTENT(INOUT) :: Curcnt
   INTEGER(KIND=INT32), INTENT(INOUT) :: Curnov
   INTEGER, INTENT(INOUT) :: Curcmp
   INTEGER, INTENT(INOUT) :: Currec
   INTEGER, INTENT(INOUT) :: Curbks
   INTEGER, INTENT(INOUT) :: Curtst
   INTEGER, INTENT(INOUT) :: Curtun
   INTEGER, INTENT(INOUT) :: Curqua
   INTEGER, INTENT(INOUT) :: Curpos
   INTEGER, DIMENSION(6), INTENT(IN) :: Curdat
   REAL, INTENT(INOUT) :: Curval
   INTEGER, DIMENSION(6), INTENT(OUT) :: Curnxt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  CURCNT - current position within block
   !  CURNOV - current number of values in current block
   !  CURCMP - current compression code
   !  CURREC - current record number
   !  CURBKS - starting position of current block within current record
   !  CURTST - current time step
   !  CURTUN - current time units
   !  CURQUA - current quality code
   !  CURPOS - current position in current block
   !  CURDAT - current date of start of current value
   !  CURVAL - current value
   !  CURNXT - internal end date array

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER(KIND=INT32) :: bcw, i4one, numskp
   INTEGER :: rind

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL timadd, wbcwsp, wdskbk

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i4one = 1

   IF (Curcnt > Curnov) THEN
      !     time for a new block
      numskp = 2
      IF (Curcmp == 0) numskp = Curnov + 1
      !     skip to next BCW
      CALL wdskbk(Wdmsfl, numskp, Currec, Curbks)
      !     be sure record is in buffer
      rind = wdrcgo(Wdmsfl, Currec)
      !     get the BCW
      bcw = WIbuff(Curbks, rind)
      Curval = WRbuff(Curbks + 1, rind)
      !     split the BCW
      IF (abs(Curval) > 1.0E-3) THEN
         !        zero maybe compressed (JLK 3/12/86 NOT ALL CASES,TEMP OLD WAY)
         CALL wbcwsp(bcw, Curnov, Curtst, Curtun, Curcmp, Curqua)
      ELSE
         !        non zero, dont adjust CURTST and CURNOV
         CALL wbcwsp(bcw, Curnov, Curtst, Curtun, Curcmp, Curqua)
      END IF

      Curcnt = 1
   ELSE
      !     be sure record is in buffer
      rind = wdrcgo(Wdmsfl, Currec)
   END IF
   !  get the current value
   Curpos = Curbks + 1
   IF (Curcmp == 0 .AND. Curcnt > 0) Curpos = Curbks + Curcnt
   Curval = WRbuff(Curpos, rind)
   !  calculate new ending date on WDMS interval
   CALL timadd(Curdat, Curtun, Curtst, i4one, Curnxt)
END SUBROUTINE wtgtnv


SUBROUTINE wdtpfx(Wdmsfl, Dsn, Delt, Dates, Nval, Dtovwr, Qualfg, Tunits, Rval, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hspf_current_timeseries_state, ONLY: &
         currec, &
         curbks, &
         curpos, &
         curtst, &
         curtun, &
         curcmp, &
         curqua, &
         curdat, &
         curnov, &
         curcnt, &
         curval, &
         preval
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  puts timeseries information into the WDMSFL.  This routine
   !  was originally called WDTPUT.  There is a known problem with the
   !  DTOVWR = 1 option.  The new WDTPUT traps that condition and has
   !  a work-around for it.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Delt
   INTEGER, DIMENSION(6), INTENT(IN) :: Dates
   INTEGER, INTENT(IN) :: Nval
   INTEGER, INTENT(IN) :: Dtovwr
   INTEGER, INTENT(IN) :: Qualfg
   INTEGER, INTENT(IN) :: Tunits
   REAL, DIMENSION(Nval), INTENT(IN) :: Rval
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DSN    - data-set number
   !  DELT   - time step for put
   !  DATES  - starting date
   !  NVAL   - number of values
   !  DTOVWR - data overwrite flag,
   !  0 - dont overwrite
   !  1 - overwrite O.K.
   !  QUALFG - allowed quality code
   !  TUNITS - time units for put
   !  RVAL   - array for writing out values
   !  RETCOD - return code
   !  0 - everything is O.K.
   !  -8 - invalid date
   !  -9 - data not present in current group
   !  -10 - no data in this group
   !  -11 - no non missing data, data has not started yet
   !  -14 - date specified not within valid range for data set
   !  -15 - VBTIME=1 and DELT,TUNITS do not agree
   !  with the data set
   !  -20 - problem with one or more of following:
   !  DTOVWR, NVAL, QUALFG, TUNITS, DELT
   !  -21 - date from WDM doesn't match expected date
   !  -81 - data set does not exist
   !  -82 - data set exists, but is wrong DSTYP
   !  -84 - data set number out of range
   !  -85 - trying to write to a read-only data set

   !  + + + COMMON BLOCKS + + +
   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: alterd, compfg, gpflg, gpind, gposen, ltstep, ltunit, remtst, remtun, rind, tcdcmp, &
         tcode, tdsfrc, tgroup, tsform, tsptad, tsstep, tstepf, vbtime
   INTEGER, DIMENSION(6) :: datnow, enddat, gpedat, gpsdat, tdat
   INTEGER(KIND=INT32) :: dpos, i4nval, i4one, tval
   REAL :: remval, tolr, tsfill

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL cmptim, timadd, timdif, wdatcp, wdmodt, wtdspx, wtegrp, wtfndg, wtgpck, wtpmck, wtptvl

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i4nval = Nval
   i4one = 1
   ltstep = Delt
   ltunit = Tunits
   gpflg = 2
   remtun = 0
   alterd = 0

   !  check the user supplied parameters
   CALL wtpmck(gpflg, Dtovwr, Dates, Nval, Qualfg, ltstep, ltunit, Retcod)
   !       check the data set and figure out which groups have been req.
   IF (Retcod == 0) CALL wtfndg(Wdmsfl, Dsn, gpflg, Dates, ltstep, ltunit, i4nval, tdsfrc, tsfill, &
         tgroup, tolr, tsptad, gpind, gposen, gpsdat, enddat, Retcod)
   IF (Retcod == 0) THEN
      !     get additional parameters
      rind = wdrcgo(Wdmsfl, tdsfrc)
      CALL wtdspx(WIbuff(1, rind), compfg, tsform, vbtime, tsstep, tcode)
      IF (vbtime == 1) THEN
         !        the time units and step must be exactly right
         CALL cmptim(ltunit, ltstep, tcode, tsstep, tstepf, tcdcmp)
         !           not a match, quick get wont work
         IF (tcdcmp/=0) Retcod = -15
      END IF
   END IF
   IF (Retcod == 0) THEN
      CALL wdatcp(Dates, datnow)
      dpos = 1
      Loop_1_1: DO
         !        find end of group
         CALL wtegrp(gpsdat, tgroup, gpedat)

         !        skip values in this group as required
         CALL wtgpck(Wdmsfl, gpind, gpsdat, datnow, ltunit, tdsfrc, tsfill, tgroup, vbtime, &
               CUrrec, CUrbks, CUrpos, CUrnov, CUrval, PReval, CUrtst, CUrtun, CUrcmp, &
               CUrqua, CUrcnt, CUrdat, Retcod)
         IF (Retcod == 0) THEN
            !           update current date if part value starts this group
            IF (remtun > 0) THEN
               CALL timadd(datnow, remtun, remtst, i4one, tdat)
               !              WRITE (*,*) 'WDTPUT:     DATNW1:',DATNOW
               !              WRITE (*,*) '            DATNW2:',TDAT
               !              WRITE (*,*) '       RTUN,RTST,1:',REMTUN,REMTST,I4ONE
               CALL wdatcp(tdat, datnow)
            END IF
            !           find how many values we need to write
            CALL timdif(datnow, gpedat, ltunit, ltstep, tval)
            !           put the data for this group
            CALL wtptvl(Wdmsfl, Nval, ltunit, ltstep, tdsfrc, tsfill, tolr, Qualfg, Rval, tval, &
                  tsptad, gpedat, compfg, CUrrec, CUrbks, CUrpos, CUrnov, CUrval, PReval, &
                  CUrtst, CUrtun, CUrcmp, CUrqua, CUrdat, dpos, remtun, remtst, remval)
            gpind = gpind + 1
            alterd = 1

            !           update the current date
            CALL wdatcp(gpedat, datnow)
            !           update date to start group
            CALL wdatcp(datnow, gpsdat)
         END IF
         IF (Retcod/=0 .OR. gpind > gposen .OR. dpos > i4nval) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

   !       set dataset modification date attribute
   IF (alterd == 1) CALL wdmodt(Wdmsfl, Dsn)

END SUBROUTINE wdtpfx


SUBROUTINE wtgpck(Wdmsfl, Gpind, Gpsdat, Datnow, Ltunit, Tdsfrc, Tsfill, Tgroup, Vbtime, Currec, &
      Curbks, Curpos, Curnov, Curval, Preval, Curtst, Curtun, Curcmp, Curqua, Curcnt, &
      Curdat, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  checks information related to a group, skip to starting
   !  value, fill in current information

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Gpind
   INTEGER, DIMENSION(6), INTENT(IN) :: Gpsdat
   INTEGER, DIMENSION(6), INTENT(IN) :: Datnow
   INTEGER, INTENT(IN) :: Ltunit
   INTEGER, INTENT(IN) :: Tdsfrc
   REAL, INTENT(IN) :: Tsfill
   INTEGER, INTENT(IN) :: Tgroup
   INTEGER, INTENT(IN) :: Vbtime
   INTEGER, INTENT(OUT) :: Currec
   INTEGER, INTENT(INOUT) :: Curbks
   INTEGER, INTENT(INOUT) :: Curpos
   INTEGER(KIND=INT32), INTENT(OUT) :: Curnov
   REAL, INTENT(OUT) :: Curval
   REAL, INTENT(OUT) :: Preval
   INTEGER, INTENT(OUT) :: Curtst
   INTEGER, INTENT(OUT) :: Curtun
   INTEGER, INTENT(INOUT) :: Curcmp
   INTEGER, INTENT(INOUT) :: Curqua
   INTEGER(KIND=INT32), INTENT(INOUT) :: Curcnt
   INTEGER, DIMENSION(6), INTENT(OUT) :: Curdat
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  GPIND  - group index number
   !  GPSDAT - starting date of group
   !  DATNOW - current date
   !  LTUNIT - time units
   !  TDSFRC - first record in data set
   !  TSFILL - missing data filler code
   !  TGROUP - data group pointer units
   !  VBTIME - variable timestep flag
   !  CURREC - current record number
   !  CURBKS - starting position of current block within current record
   !  CURPOS - current position in current block
   !  CURNOV - current number of values in current block
   !  CURVAL - current value
   !  PREVAL - previous value
   !  CURTST - current time step
   !  CURTUN - current time units
   !  CURCMP - current compression code
   !  CURQUA - current quality code
   !  CURCNT - current position within block
   !  CURDAT - current date of start of current value
   !  RETCOD - return code
   !  0 - everything O.K.
   !  -9 - data not present in current group
   !  -10 - no data in this group
   !  -11 - no non missing data, data has not started yet
   !  -21 - date from WDM doesn't match expected date

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: addafg, badjfg, dind, drec, i, jx, jy, jz, orec, pdat, sind, spos, squa, srec, tpos, &
         trec
   INTEGER(KIND=INT32) :: i4tmp, snov, tdfree

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcdl, wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wbcwsp, wdptsp, wdskbk, wtskvl

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Retcod = 0
   drec = 0
   badjfg = 0
   addafg = Ltunit

   !  skip to place to start write
   CALL wtskvl(Wdmsfl, Gpind, Gpsdat, Datnow, Tdsfrc, Tsfill, Tgroup, badjfg, addafg, Vbtime, &
         Currec, Curbks, Curpos, Curnov, Curval, Preval, Curtst, Curtun, Curcmp, Curqua, &
         Curcnt, Curdat, Retcod)

   IF (Retcod == 0) THEN
      !     update CURNOV for overwriting
      Curnov = Curcnt - 1

      !     check for defined values in rest of group and record
      !     because overwriting not allowed
      IF (Curqua/=31) THEN
         !        data present in current group
         Retcod = -9
      ELSE
         !        may be additional groups on this record unless free
         !        skip other undef values if available
         srec = Currec
         spos = Curbks
         Loop_1_1: DO
            orec = srec
            i4tmp = 2
            CALL wdskbk(Wdmsfl, i4tmp, srec, spos)
            !             we have moved on to a new rec which only contains fillers
            IF (orec/=srec) drec = srec
            IF (srec > 0) THEN
               sind = wdrcgo(Wdmsfl, srec)
               i4tmp = WIbuff(spos, sind)
               IF (i4tmp > 0) THEN
                  CALL wbcwsp(i4tmp, snov, jx, jy, jz, squa)
               ELSE
                  squa = 0
               END IF
            ELSE
               !              we are at the end of the record chain for this DSN
               squa = -1
            END IF
            IF (squa/=31) THEN

               IF (squa >= 0) THEN
                  !                 check to see if free space points to where we skipped to
                  dind = wdrcgo(Wdmsfl, Tdsfrc)
                  pdat = WIbuff(11, dind)
                  tdfree = WIbuff(pdat + 1, dind)
                  CALL wdptsp(tdfree, trec, tpos)
                  !             data not present in current group
                  IF (trec/=srec .OR. tpos/=spos) Retcod = -9
               END IF
               EXIT Loop_1_1
            END IF
         END DO Loop_1_1
      END IF

      !         delete the record containing only fillers
      IF (Retcod == 0 .AND. drec/=0) i = wdrcdl(Wdmsfl, drec)
   END IF

END SUBROUTINE wtgpck


SUBROUTINE wtptvl(Wdmsfl, Nval, Ltunit, Ltstep, Tdsfrc, Tsfill, Tolr, Qualfg, Rval, Tval, Tsptad, &
      Gpedat, Compfg, Currec, Curbks, Curpos, Curnov, Curval, Preval, Curtst, Curtun, &
      Curcmp, Curqua, Curdat, Dpos, Remtun, Remtst, Remval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hspf_shared_buffer_state, ONLY: &
         wibuff, &
         wrbuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  writes all or part of a WDMS group into a WDMS timeseries data set

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Nval
   INTEGER, INTENT(IN) :: Ltunit
   INTEGER, INTENT(IN) :: Ltstep
   INTEGER, INTENT(IN) :: Tdsfrc
   REAL, INTENT(IN) :: Tsfill
   REAL, INTENT(IN) :: Tolr
   INTEGER, INTENT(IN) :: Qualfg
   REAL, INTENT(IN), DIMENSION(Nval) :: Rval
   INTEGER(KIND=INT32), INTENT(IN) :: Tval
   INTEGER, INTENT(IN) :: Tsptad
   INTEGER, DIMENSION(6), INTENT(IN) :: Gpedat
   INTEGER, INTENT(IN) :: Compfg
   INTEGER, INTENT(INOUT) :: Currec
   INTEGER, INTENT(INOUT) :: Curbks
   INTEGER, INTENT(INOUT) :: Curpos
   INTEGER(KIND=INT32), INTENT(INOUT) :: Curnov
   REAL, INTENT(INOUT) :: Curval
   REAL, INTENT(INOUT) :: Preval
   INTEGER, INTENT(INOUT) :: Curtst
   INTEGER, INTENT(INOUT) :: Curtun
   INTEGER, INTENT(INOUT) :: Curcmp
   INTEGER, INTENT(INOUT) :: Curqua
   INTEGER, DIMENSION(6), INTENT(INOUT) :: Curdat
   INTEGER(KIND=INT32), INTENT(INOUT) :: Dpos
   INTEGER, INTENT(INOUT) :: Remtun
   INTEGER, INTENT(INOUT) :: Remtst
   REAL, INTENT(INOUT) :: Remval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  NVAL   - number of values
   !  LTUNIT - time units
   !  LTSTEP - time step
   !  TDSFRC - first record in data set
   !  TSFILL - missing data filler code
   !  TOLR   - compression tolerance
   !  QUALFG - get quality code
   !  RVAL   - array of data values to put on WDMS file
   !  TVAL   - number of values to write in this group
   !  TSPTAD - disaggregation code
   !  0 - same
   !  1 - div
   !  GPEDAT - group ending date
   !  COMPFG - compression flag
   !  1 - alow compression
   !  2 - no compression
   !  CURREC - current record number
   !  CURBKS - starting position of current block within current record
   !  CURPOS - current position in current block
   !  CURNOV - current number of values in current block
   !  CURVAL - current value
   !  PREVAL - previous value
   !  CURTST - current time step
   !  CURTUN - current time units
   !  CURCMP - current compression code
   !  CURQUA - current quality code
   !  CURDAT - current date of start of current value
   !  DPOS   - current position within RVAL
   !  REMTUN - remaining time unit across group border
   !  REMTST - remaining time step across group border
   !  REMVAL - remaining data value across group border

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER(KIND=INT32) :: bcw, cval, fval, i4nval, i4one, i4zro, tdfree, xval
   INTEGER :: chk, dind, egpflg, i, lcmpfg, pdat, rind
   INTEGER, DIMENSION(6) :: tdat

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: timchk, wdrcgo
   INTEGER(KIND=INT32), EXTERNAL :: wbcwcl, wdptcl

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL timadd, timdif, wdatcp, wdrcup, wtnwbk

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i4zro = 0
   i4one = 1
   i4nval = Nval
   cval = 0
   IF (Qualfg < 31) THEN
      lcmpfg = Compfg
   ELSE
      !     always allow compression of missing data
      lcmpfg = 1
   END IF

   rind = wdrcgo(Wdmsfl, Currec)

   !  WRITE (*,*) 'WTPTVL:     GPEDAT:',GPEDAT
   !  WRITE (*,*) '            CURDAT:',CURDAT
   !  WRITE (*,*) '              TVAL:',TVAL
   IF (Remtun > 0) THEN
      !     WRITE (*,*) 'STRT:REMTUN,REMTST:',REMTUN,REMTST
      !     the current value is partly in the last group
      Curval = Remval
      Curtst = Remtst
      Curtun = Remtun
      Remtun = 0
      bcw = wbcwcl(i4one, Curtst, Curtun, i4zro, Qualfg)
      WIbuff(Curbks, rind) = bcw
      WRbuff(Curpos, rind) = Curval
      Curpos = Curpos + 1
      CALL wtnwbk(Wdmsfl, Currec, Curpos, Curbks)
      rind = wdrcgo(Wdmsfl, Currec)

      CALL timadd(Curdat, Curtun, Curtst, i4one, tdat)
      CALL wdatcp(tdat, Curdat)
      !     update pointer to current value
      Dpos = Dpos + 1
   END IF

   Curval = Rval(Dpos)
   !  figure out if we can continue the last block
   IF (Ltstep/=Curtst .OR. Ltunit/=Curtun .OR. Qualfg/=Curqua) THEN
      !     we cant continue
      chk = 0
   ELSE
      !     ok to continue
      chk = 1
   END IF

   !  write (99,*) 'write:  ',CURDAT(1),CURDAT(2),CURDAT(3),CURCMP
   !  write (99,*) '        ',CHK,CURNOV,LCMPFG,COMPFG
   !  write (99,*) '        ',CURVAL,PREVAL,TOLR
   IF (Tval > 0) THEN
      Loop_1_1: DO
         cval = cval + 1

         IF (abs(Curval - Preval) > Tolr .OR. chk/=1 .OR. Curnov >= 32000 .OR. lcmpfg/=1) THEN
            !           we want to be uncompressed
            IF (chk/=1 .OR. Curcmp == 1) THEN
               IF (Curnov > i4zro) THEN
                  !                 finish the old block
                  bcw = wbcwcl(Curnov, Curtst, Curtun, Curcmp, Curqua)
                  WIbuff(Curbks, rind) = bcw
                  IF (Curcmp == 1 .OR. chk == 0) Curpos = Curpos + 1
                  CALL wtnwbk(Wdmsfl, Currec, Curpos, Curbks)
                  rind = wdrcgo(Wdmsfl, Currec)
                  !                 write (99,*) 'now unc:',TVAL,CURREC,CURPOS,CURNOV,CURQUA
                  Curnov = 0
               END IF
               IF (chk == 0) THEN
                  Curqua = Qualfg
                  Curtun = Ltunit
                  Curtst = Ltstep
               ELSE IF (chk == -1) THEN
                  Curqua = 31
               END IF
            END IF
            Curcmp = 0
            WRbuff(Curpos, rind) = Curval
            Curpos = Curpos + 1
            Curnov = Curnov + 1
            IF (Curpos > 512 .AND. cval < Tval) THEN
               !              out of space in this record, finish block
               bcw = wbcwcl(Curnov, Curtst, Curtun, Curcmp, Curqua)
               WIbuff(Curbks, rind) = bcw
               CALL wtnwbk(Wdmsfl, Currec, Curpos, Curbks)
               rind = wdrcgo(Wdmsfl, Currec)
               !              write (99,*) 'end rec:',TVAL,CURREC,CURPOS,CURNOV,CURQUA
               Curnov = 0
            END IF
            !           we want to be compressed
         ELSE IF (Curcmp == 1) THEN
            !           we already are
            Curnov = Curnov + 1
         ELSE
            !           currently uncompressed, finish old block
            !           delete last value from old block
            Curnov = Curnov - 1
            Curpos = Curpos - 1
            IF (Curnov > i4zro) THEN
               bcw = wbcwcl(Curnov, Curtst, Curtun, Curcmp, Curqua)
               WIbuff(Curbks, rind) = bcw
               CALL wtnwbk(Wdmsfl, Currec, Curpos, Curbks)
               rind = wdrcgo(Wdmsfl, Currec)
               !              write (99,*) 'now cmp:',TVAL,CURREC,CURPOS,CURNOV,CURQUA
            END IF
            WRbuff(Curpos, rind) = Preval
            Curnov = 2
            Curcmp = 1
         END IF
         chk = 1
         !        dont allow compression across record boundary
         IF (Curnov == i4zro) THEN
            !           jlk 11/89, insure quality code on trailing data
            chk = 0
            Curqua = Qualfg
         END IF

         !           update value to compare next value for compressed values
         IF (Curcmp == 0) Preval = Curval
         Dpos = Dpos + 1
         IF (Dpos <= i4nval) THEN
            Curval = Rval(Dpos)
         ELSE
            Curval = Tsfill
            IF (Curqua/=31) THEN
               !              allow compression of trailing values
               lcmpfg = 1
               chk = -1
            END IF
         END IF

         IF (cval >= Tval) THEN

            !           finish the last block
            bcw = wbcwcl(Curnov, Curtst, Curtun, Curcmp, Curqua)
            WIbuff(Curbks, rind) = bcw
            !           write (99,*) 'lst blk:',TVAL,CURREC,CURPOS,CURNOV,CURQUA
            !           update the current position
            IF (Curcmp == 1) Curpos = Curpos + 1
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1

   END IF

   !  calculate the current date
   CALL timadd(Curdat, Ltunit, Ltstep, Tval, tdat)
   CALL wdatcp(tdat, Curdat)
   !  are we at the end of the group?
   IF (timchk(Curdat, Gpedat)/=0) THEN
      !     no, better fill in, how much?
      Curtun = Ltunit
      Curtst = 1
      Loop_1_2: DO
         CALL timdif(Curdat, Gpedat, Curtun, Curtst, fval)
         CALL timadd(Curdat, Curtun, Curtst, fval, tdat)
         !        WRITE (*,*) 'EGRP:       CURDAT:',CURDAT
         egpflg = 0
         IF (timchk(tdat, Gpedat)/=0) THEN
            !           still not at even end of group
            Curtun = Curtun - 1
            IF (Curtun <= 0) STOP "BIG PROBLEM, END OF GROUP CURTUN=0"
            egpflg = 1
         END IF
         IF (egpflg/=1) THEN

            IF (fval > 1) THEN
               Curtst = fval
               IF (Curtst > 63) WRITE(*, *) "BIG PROBLEM FILLING UP GROUP,STEP:", Curtst
            END IF
            !           figure out how much goes into next group
            CALL timadd(Curdat, Ltunit, Ltstep, i4one, tdat)
            i = 1
            CALL timdif(Gpedat, tdat, Curtun, i, xval)
            Remtst = xval
            IF (Remtst > 63) WRITE(*, *) "BIG PROBLEM STARTING GROUP,STEP:", Remtst
            Remtun = Curtun

            Curnov = 1
            Curcmp = 0

            !           figure out what the fill value and quality is
            IF (Dpos > i4nval) THEN
               Curval = Tsfill
               Remval = Tsfill
               Curqua = 31
            ELSE IF (Tsptad == 0) THEN
               !              disagg code is same
               Curval = Rval(Dpos)
               Remval = Curval
            ELSE
               !              disagg code is div
               CALL timadd(Curdat, Ltunit, Ltstep, i4one, tdat)
               CALL timdif(Curdat, tdat, Curtun, Curtst, cval)
               Curval = (Rval(Dpos) * fval) / cval
               Remval = Rval(Dpos) - Curval
            END IF

            !           get the next block
            CALL wtnwbk(Wdmsfl, Currec, Curpos, Curbks)
            rind = wdrcgo(Wdmsfl, Currec)

            bcw = wbcwcl(Curnov, Curtst, Curtun, Curcmp, Curqua)
            WIbuff(Curbks, rind) = bcw
            WRbuff(Curpos, rind) = Curval
            Curpos = Curpos + 1
            EXIT Loop_1_2
         END IF
      END DO Loop_1_2
   END IF

   !  update the current record
   CALL wdrcup(Wdmsfl, rind)
   !  update the data-set free space pointer
   IF (Curpos > 511) Curpos = 511
   tdfree = wdptcl(Currec, Curpos)
   dind = wdrcgo(Wdmsfl, Tdsfrc)
   pdat = WIbuff(11, dind)
   WIbuff(pdat + 1, dind) = tdfree
   CALL wdrcup(Wdmsfl, dind)

END SUBROUTINE wtptvl


SUBROUTINE wtnwbk(Wdmsfl, Currec, Curpos, Curbks)
   USE hspf_shared_buffer_state, ONLY: &
         recno
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  starts a new WDMS timeseries block, on a new record if req.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(INOUT) :: Currec
   INTEGER, INTENT(INOUT) :: Curpos
   INTEGER, INTENT(OUT) :: Curbks

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  CURREC - current record number
   !  CURPOS - current position in current block
   !  CURBKS - starting position of current block within current record

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cind, i

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo, wdrcgx

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdrcup

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Curpos > 511) THEN
      !     update the old record
      cind = wdrcgo(Wdmsfl, Currec)
      CALL wdrcup(Wdmsfl, cind)
      !     new block nust start on new record
      i = 0
      !     write(1,*) 'WTNWBK,782: wdmsfl,i,currec=',wdmsfl,i,currec
      cind = wdrcgx(Wdmsfl, i, Currec)
      Currec = REcno(cind)
      Curpos = 5
   END IF

   Curbks = Curpos
   Curpos = Curpos + 1

END SUBROUTINE wtnwbk


SUBROUTINE wdtput(Wdmsfl, Dsn, Delt, Dates, Nval, Dtovwr, Qualfg, Tunits, Rval, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Puts time series data into a WDM file.  This routine traps the
   !  problem with overwritting existing data.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Delt
   INTEGER, DIMENSION(6), INTENT(IN) :: Dates
   INTEGER, INTENT(IN) :: Nval
   INTEGER, INTENT(IN) :: Dtovwr
   INTEGER, INTENT(IN) :: Qualfg
   INTEGER, INTENT(IN) :: Tunits
   REAL, DIMENSION(Nval), INTENT(IN) :: Rval
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DSN    - data-set number
   !  DELT   - time step for put
   !  DATES  - starting date
   !  NVAL   - number of values
   !  DTOVWR - data overwrite flag,
   !  0 - dont overwrite
   !  1 - overwrite O.K.
   !  QUALFG - allowed quality code
   !  TUNITS - time units for put
   !  RVAL   - array for writing out values
   !  RETCOD - return code
   !  0 - everything is O.K.
   !  -8 - invalid date
   !  -9 - data not present in current group
   !  -10 - no data in this group
   !  -11 - no non missing data, data has not started yet
   !  -14 - date specified not within valid range for data set
   !  -15 - VBTIME=1 and DELT,TUNITS do not agree
   !  with the data set
   !  -20 - problem with one or more of following:
   !  DTOVWR, NVAL, QUALFG, TUNITS, DELT
   !  -21 - date from WDM doesn't match expected date
   !  -81 - data set does not exist
   !  -82 - data set exists, but is wrong DSTYP
   !  -84 - data set number out of range
   !  -85 - trying to write to a read-only data set

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: allflg, dxx

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ldsn, lwdmfl

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA allflg, dxx/0, 0/

   !  + + + EXTERNALS + + +
   EXTERNAL tsbclr, wdtpfx, wid2ud, wtddel

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL wid2ud(Wdmsfl, Dsn, lwdmfl, ldsn)
   !  try to put time series data into WDM file
   CALL wdtpfx(lwdmfl, ldsn, Delt, Dates, Nval, dxx, Qualfg, Tunits, Rval, Retcod)
   IF (Retcod == -9 .AND. Dtovwr == 1) THEN
      !     data existed, delete it
      CALL wtddel(lwdmfl, ldsn, Dates, allflg, Retcod)
      !         data successfully deleted, add data
      IF (Retcod == 0) CALL wdtpfx(lwdmfl, ldsn, Delt, Dates, Nval, dxx, Qualfg, Tunits, Rval, &
            Retcod)
   END IF
   !  clear modified data from time-series buffer
   CALL tsbclr(lwdmfl, ldsn)

END SUBROUTINE wdtput

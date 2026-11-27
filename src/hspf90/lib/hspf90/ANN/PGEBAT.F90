!

SUBROUTINE gnmexe(Wdmsfl, Dsn, Opt, Nin, Tstep, Tunit, Strt, Stpp, Tblsiz, C1, C2, K1, Errflg, &
      & Sum, Kount)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PGNSIZ.INC'

   !  + + + PURPOSE + + +
   !     Perform the specified math compuations in Timeseries Generate.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN), DIMENSION(3) :: Dsn
   INTEGER, INTENT(IN) :: Opt
   INTEGER, INTENT(IN) :: Nin
   INTEGER, INTENT(IN) :: Tstep
   INTEGER, INTENT(IN) :: Tunit
   INTEGER, INTENT(IN), DIMENSION(6) :: Strt
   INTEGER, INTENT(IN), DIMENSION(6) :: Stpp
   INTEGER, INTENT(IN) :: Tblsiz
   REAL, INTENT(IN), DIMENSION(Tblsiz) :: C1
   REAL, INTENT(IN), DIMENSION(Tblsiz) :: C2
   INTEGER, INTENT(IN) :: K1
   INTEGER, INTENT(OUT) :: Errflg
   REAL, INTENT(OUT) :: Sum
   INTEGER, INTENT(OUT) :: Kount

   !  + + + ARGUMENT DEFINITIONS + + +
   !     WDMSFL - Fortran unit number of WDM file
   !     DSN    - data-set numbers
   !              (1) - output data set
   !              (2) - input data set, T1
   !              (3) - optional second input data set, T2
   !     OPT    - algebra option
   !               1 - DONE    2 - +C      3 - *C
   !               4 - ADD     5 - SUB     6 - MULT
   !               7 - DIV     8 - MEAN    9 - WGHT
   !              10 - **C    11 - C**    12 - POW
   !              13 - LGE    14 - LG10   15 - LGE
   !              16 - ABS    17 - Z-     18 - Z+
   !              19 - MIN    20 - MAX    21 - SUM
   !              22 - SIGF   23 - LINE   24 - TABLE
   !     NIN    - count of input data sets
   !     TSTEP  - time step of the data sets
   !     TUNIT  - time units of the data sets
   !     STRT   - requested start date and time
   !     STPP   - requested stop date and time
   !     TBLSIZ - array size of real coefficients
   !     C1     - real coefficient, required for
   !              OPT = 2, 3, 9, 11, 17, 18 and 23,
   !              optional for OPT = 10
   !     C2     - real coefficient, required for
   !              OPT = 17, 18, and 23
   !     K1     - integer coefficient, required for
   !              OPT = 21, optional for OPT = 10
   !     ERRFLG - error flag to return
   !     KOUNT  - count of math errors
   !     SUM    - sum of values from algebra

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL, ALLOCATABLE, DIMENSION(:) :: bufin1, bufin2, bufout
   INTEGER, DIMENSION(6) :: date, datet
   INTEGER :: dtovwr, dtran, grp, i, i1, i6, n, nget, ngot, nval, qfgi, qfgo, retcod, saind, salen

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL algebr, copyi, timadd, timdif, tsbget, tsbtim, tsbwds, wdbsgi, wdtput, wtegrp

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ALLOCATE(bufin1(NSIZ), bufin2(NSIZ), bufout(NSIZ))

   i1 = 1
   i6 = 6
   qfgi = 31
   qfgo = 0
   dtran = 0
   dtovwr = 0

   !     get minimum group
   grp = 6
   DO i = 1, 3
      IF (Dsn(i) > 0) THEN
         salen = 1
         saind = 34
         CALL wdbsgi(Wdmsfl, Dsn(i), saind, salen, n, retcod)
         IF (retcod/=0) n = 6
         IF (n < grp) grp = n
      END IF
   END DO
   CALL timdif(Strt, Stpp, Tunit, Tstep, nval)
   CALL copyi(i6, Strt, date)

   ngot = 0
   nget = nval
   IF (nget > NSIZ) nget = NSIZ
   !     check for group boundary
   CALL wtegrp(Strt, grp, datet)
   CALL timdif(Strt, datet, Tunit, Tstep, n)
   IF (n <= nget) nget = n
   Sum = 0.0
   Kount = 0
   Errflg = 0
   Loop_1_1: DO

      !       get first input time series
      CALL tsbwds(Wdmsfl, Dsn(2))
      CALL tsbtim(Tunit, Tstep, dtran, qfgi)
      CALL tsbget(date, nget, bufin1, retcod)
      !         error in retrieval of time series
      IF (retcod/=0) Errflg = retcod
      IF (Nin == 2 .AND. Errflg == 0) THEN
         !         get second input time series
         CALL tsbwds(Wdmsfl, Dsn(3))
         CALL tsbget(date, nget, bufin2, retcod)
         !           error in retrieval of time series
         IF (retcod/=0) Errflg = retcod
      END IF

      IF (Errflg == 0) THEN
         !         compute the new time series
         CALL algebr(i1, Opt, nget, Tblsiz, C1, C2, K1, bufin1, bufin2, Sum, Kount, bufout)

         !         dump output buffer
         CALL wdtput(Wdmsfl, Dsn(1), Tstep, date, nget, dtovwr, qfgo, Tunit, bufout, retcod)
         IF (retcod/=0) THEN
            !           error in put operation
            Errflg = retcod
         ELSE
            !           update dates and counters for any further retrievals
            ngot = ngot + nget
            IF (ngot < nval) THEN
               !             increment start date
               CALL timadd(date, Tunit, Tstep, nget, datet)
               CALL copyi(i6, datet, date)
               IF (ngot + nget > nval) nget = nval - ngot
               !             check for group boundary
               CALL wtegrp(date, grp, datet)
               CALL timdif(date, datet, Tunit, Tstep, n)
               IF (n <= nget) nget = n
            END IF
         END IF
      END IF
      IF (ngot >= nval .OR. Errflg/=0) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE gnmexe


SUBROUTINE gnttrn(Messfl, Wdmsfl, Dsn, Naoro, Dates, Dtran, Tstep, Tunit, Crtflg, Cmpflg, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PGNSIZ.INC'

   !  + + + PURPOSE + + +
   !     Transform a time series.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(INOUT), DIMENSION(2) :: Dsn
   INTEGER, INTENT(IN) :: Naoro
   INTEGER, INTENT(INOUT), DIMENSION(6, 3) :: Dates
   INTEGER, INTENT(IN) :: Dtran
   INTEGER, INTENT(IN) :: Tstep
   INTEGER, INTENT(IN) :: Tunit
   INTEGER, INTENT(OUT) :: Crtflg
   INTEGER, INTENT(OUT) :: Cmpflg
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file with attributes
   !     WDMSFL - Fortran unit number for WDM file
   !     DSN    - data set numbers for the time series
   !              (1) - input time-series data-set number
   !              (2) - output time-series data-set number
   !     NAORO  - output data set status flag
   !              1 - new data set
   !              2 - existing data set, append data
   !              3 - existing data set, overwrite data
   !     DATES  - dates for transformation, defaults to input dsn dates
   !              (_,1) start date for time series to be transformed
   !              (_,2) end date for time series to be transformed
   !              (_,3) start date for transformed time series
   !     DTRAN  - type of transformation
   !              0 - rate (average or same)
   !              1 - total (sum or divide)
   !              2 - maximum
   !              3 - minimum
   !     TSTEP  - time step of transformed time series
   !     TUNIT  - time units of transformed time series
   !     CRTFLG - return flag for data set create status
   !     CMPFLG - return flag for completion status
   !     RETCOD - return code for error messages

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL, ALLOCATABLE, DIMENSION(:) :: buff
   INTEGER, DIMENSION(6) :: date, daten, datet
   INTEGER :: dsn1, dsn2, dtovwr, grp, grpi, grpo, i, i1, i6, ilen, ind, n, nget, ngot, nval, &
         & qfgi, qfgo, retc, wdmfl1, wdmfl2
   INTEGER, DIMENSION(1) :: saval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL copyi, timadd, timdif, tsbget, tsbtim, tsbwds, wdbsai, wdbsgi, wddscl, wdtput, wid2ud, &
         & wtegrp

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ALLOCATE(buff(NSIZ))

   i1 = 1
   i6 = 6
   qfgi = 31
   qfgo = 0
   Retcod = 0
   Cmpflg = 1
   Crtflg = 0

   IF (Naoro == 1) THEN
      !       output data set is new, copy original's attributes to it
      i = 0
      !        CALL WID2UD (I,DSN(1),
      !     O               WDMFL1,DSN1)
      wdmfl1 = Wdmsfl
      dsn1 = Dsn(1)
      !        CALL WID2UD (I,DSN(2),
      !     O               WDMFL2,DSN2)
      wdmfl2 = Wdmsfl
      dsn2 = Dsn(2)
      CALL wddscl(wdmfl1, dsn1, wdmfl2, dsn2, i, Retcod)
      IF (Retcod == 0) THEN
         !         label copied, update time units
         ind = 17
         ilen = 1
         saval(1) = Tunit
         CALL wdbsai(Wdmsfl, Dsn(2), Messfl, ind, ilen, saval, Retcod)
         IF (Retcod == 0) THEN
            !           time units updated, update time step
            ind = 33
            saval(1) = Tstep
            CALL wdbsai(Wdmsfl, Dsn(2), Messfl, ind, ilen, saval, Retcod)
         END IF
      END IF
      IF (Retcod == 0) THEN
         !         label copied and updated successfully
         Crtflg = 1
      ELSE
         !         some problem in label copy and update
         Crtflg = 2
      END IF
   END IF
   IF (Retcod == 0) THEN
      !       get the data group size for the input and output data sets
      ilen = 1
      ind = 34
      CALL wdbsgi(Wdmsfl, Dsn(1), ind, ilen, grpi, retc)
      IF (retc/=0) grpi = 6
      CALL wdbsgi(Wdmsfl, Dsn(2), ind, ilen, grpo, retc)
      IF (retc/=0) grpo = 6
      IF (grpo <= Tunit) THEN
         !         problem with TGROUP for output data set
         IF (Naoro == 1) THEN
            !           this is a new data set, fix it
            grpo = Tunit + 1
            ind = 34
            ilen = 1
            saval(1) = grpo
            CALL wdbsai(Wdmsfl, Dsn(2), Messfl, ind, ilen, saval, Retcod)
         ELSE
            !           can't fix problem in existing data set
            Crtflg = 3
            Retcod = -1
         END IF
      END IF
   END IF
   IF (Retcod == 0) THEN
      !       determine the minimum group size to use
      grp = 6
      IF (grpi < grp) grp = grpi
      IF (grpo < grp) grp = grpo
      !       determine total number of values to transform
      !       write (*,*) dates,tunit,tstep
      CALL timdif(Dates(1, 1), Dates(1, 2), Tunit, Tstep, nval)
      CALL copyi(i6, Dates(1, 1), date)
      !       make copy of starting date for transformed data
      CALL copyi(i6, Dates(1, 3), daten)
      ngot = 0
      !       write (*,*) '1 nget',NVAL
      nget = nval
      IF (nget > NSIZ) nget = NSIZ
      !       write (*,*) '2 nget',NSIZ
      !       check for group boundary
      CALL wtegrp(Dates(1, 1), grp, datet)
      CALL timdif(Dates(1, 1), datet, Tunit, Tstep, n)
      IF (n < nget) nget = n
      !       write (*,*) '3 nget',N
      IF (Naoro <= 2) THEN
         !         either new data set of appending data to end of data set
         dtovwr = 0
      ELSE
         !         overwrite any existing data
         dtovwr = 1
      END IF
      Loop_1_1: DO
         !         read from input dataset
         CALL tsbwds(Wdmsfl, Dsn(1))
         CALL tsbtim(Tunit, Tstep, Dtran, qfgi)
         !         write (*,*) 'tsbget,date,nget,nsiz',date,nget,nsiz
         CALL tsbget(date, nget, buff, Retcod)
         !         write (*,*) 'return from tsbget'
         IF (Retcod/=0) THEN
            !           error in retrieval operation
            Cmpflg = 2
         ELSE
            !           write to output dataset
            CALL wdtput(Wdmsfl, Dsn(2), Tstep, daten, nget, dtovwr, qfgo, Tunit, buff, Retcod)
            IF (Retcod/=0) Cmpflg = 2
         END IF
         IF (Cmpflg/=2) THEN
            !           update counters
            ngot = ngot + nget
            IF (ngot < nval) THEN
               !             increment dates
               CALL timadd(date, Tunit, Tstep, nget, datet)
               CALL copyi(i6, datet, date)
               CALL timadd(daten, Tunit, Tstep, nget, datet)
               CALL copyi(i6, datet, daten)
               IF (ngot + nget > nval) nget = nval - ngot
               !             check for group boundary
               CALL wtegrp(Dates(1, 1), grp, datet)
               CALL timdif(Dates(1, 1), datet, Tunit, Tstep, n)
               IF (n < nget) nget = n
            END IF
         END IF
         IF (ngot >= nval .OR. Cmpflg == 2) EXIT Loop_1_1
      END DO Loop_1_1
   ELSE
      !       none of the data was transformed
      Cmpflg = 3
   END IF

END SUBROUTINE gnttrn


SUBROUTINE gmanex(Messfl, Wdmsfl, Dsn, Tstep, Tunit, Strt, Stpp, Interp, C1, Errcod, Crecod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PGNSIZ.INC'

   !  + + + PURPOSE + + +
   !     Perform the specified manual manipulations in Generate.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Tstep
   INTEGER, INTENT(IN) :: Tunit
   INTEGER, INTENT(IN), DIMENSION(6) :: Strt
   INTEGER, INTENT(IN), DIMENSION(6) :: Stpp
   INTEGER, INTENT(IN) :: Interp
   REAL, INTENT(IN) :: C1
   INTEGER, INTENT(OUT) :: Errcod
   INTEGER, INTENT(OUT) :: Crecod

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - unit number of message file with attributes
   !     WDMSFL - Fortran unit number of WDM file
   !     DSN    - data-set number of data set to manipulate
   !     TSTEP  - time step of the data set
   !     TUNIT  - time units of the data set
   !     STRT   - requested start date and time
   !     STPP   - requested stop date and time
   !     INTERP - interpolate(2) or use value(1) flag
   !     C1     - real coefficient to use as fill value or interpolate to
   !     ERRCOD - error code from manipulation operations
   !     CRECOD - create new data set return code

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL, ALLOCATABLE, DIMENSION(:) :: buffer
   REAL, DIMENSION(1) :: c2
   INTEGER, DIMENSION(6) :: date
   INTEGER :: drec, dtovwr, dtran, i, i0, i6, ilen, ind, ldsn, lwdmfl, nget, nval, qfgo, retcod
   REAL :: rdif, rinc
   INTEGER, DIMENSION(1) :: saval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL copyi, timbak, timdif, tsbget, tsbtim, tsbwds, wdbcrl, wdbsai, wddsck, wdtput, wid2ud, &
         & zipr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ALLOCATE(buffer(NSIZ))

   i0 = 0
   i6 = 6
   qfgo = 0
   dtovwr = 0
   Errcod = 0
   Crecod = 0
   dtran = 0

   !     find out how many values to fill
   CALL timdif(Strt, Stpp, Tunit, Tstep, nval)

   IF (Interp == 1) THEN
      !       want to fill in data using value given
      CALL zipr(nval, C1, buffer)
   ELSE
      !       want to fill in data by interpolation,
      !       need to get previous value
      CALL tsbwds(Wdmsfl, Dsn)
      CALL tsbtim(Tunit, Tstep, dtran, qfgo)
      CALL copyi(i6, Strt, date)
      CALL timbak(Tunit, date)
      nget = 1
      CALL tsbget(date, nget, c2, retcod)
      IF (retcod/=0) THEN
         !         problem, cant get a previous value
         Errcod = 1
      ELSE
         !         now calculate interpolated values
         rdif = C1 - c2(1)
         rinc = rdif / nval
         DO i = 1, nval
            !           fill buffer with interpolated values
            buffer(i) = c2(1) + (i * rinc)
         END DO
      END IF
   END IF

   !      CALL WID2UD (I0,DSN,
   !    O             LWDMFL,LDSN)
   lwdmfl = Wdmsfl
   ldsn = Dsn
   !     check if dsn exists
   CALL wid2ud(i0, Dsn, lwdmfl, ldsn)
   CALL wddsck(lwdmfl, ldsn, drec, retcod)
   IF (retcod/=0) THEN
      !       data set does not exist
      IF (Interp == 2) THEN
         !         data set must exist in this case
         Errcod = 3
      ELSE
         !         copy original's attributes to it
         i = 1
         CALL wdbcrl(lwdmfl, ldsn, i, retcod)
         IF (retcod == 0) THEN
            !           label copied, update time units
            ind = 17
            ilen = 1
            saval(1) = Tunit
            CALL wdbsai(Wdmsfl, Dsn, Messfl, ind, ilen, saval, retcod)
            IF (retcod == 0) THEN
               !             time units updated, update time step
               ind = 33
               saval(1) = Tstep
               CALL wdbsai(Wdmsfl, Dsn, Messfl, ind, ilen, saval, retcod)
               IF (retcod == 0) THEN
                  !               time step added, add base year
                  ind = 27
                  saval(1) = Strt(1)
                  CALL wdbsai(Wdmsfl, Dsn, Messfl, ind, ilen, saval, retcod)
                  IF (retcod == 0) THEN
                     !                 base year added, add tsform
                     ind = 84
                     saval(1) = 1
                     CALL wdbsai(Wdmsfl, Dsn, Messfl, ind, ilen, saval, retcod)
                  END IF
               END IF
            END IF
         END IF
         IF (retcod == 0) THEN
            !           label copied and updated successfully
            Crecod = 1
         ELSE
            !           some problem in label copy and update
            Crecod = 2
         END IF
      END IF
   END IF

   IF (Errcod == 0) THEN
      !       put buffer to file
      CALL wdtput(Wdmsfl, Dsn, Tstep, Strt, nval, dtovwr, qfgo, Tunit, buffer, retcod)
      !         error in put operation
      IF (retcod/=0) Errcod = 2
   END IF

END SUBROUTINE gmanex


SUBROUTINE ckbdry(Date, Tsstep, Tcode, Retc)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This routine is used to check that a date and time step will
   !     correctly cross time boundries.  Second time steps must cross
   !     an even hour time boundry.  Minute, hour, and day times steps
   !     must cross a day boundry at midnight.  Month time steps must
   !     cross at midnight between the last day of a month and the first
   !     day of a month.  Month and year time steps must cross at
   !     midnight between the last day of a year and the first day
   !     of a year.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(6) :: Date
   INTEGER, INTENT(IN) :: Tsstep
   INTEGER, INTENT(IN) :: Tcode
   INTEGER, INTENT(OUT) :: Retc

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, DIMENSION(6), SAVE :: tsb

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: itmp, tc, ts

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daymon

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   !                     sc    mn  hr dy  mo yr
   DATA tsb/3600, 1440, 24, 1, 12, 1/

   !  + + + EXTERNALS + + +

   !     + + + ARUGMENT DEFINITIONS + + +
   !     DATE   - date string (yr,mo,dy,hr,mn,sc)
   !     TSSTEP - time step in TCODE units
   !     TCODE  - time units code
   !              1 - second      4 - day
   !              2 - minute      5 - month
   !              3 - hour        6 - year
   !     RETC   - return code
   !              0 - will cross boundry correctly
   !              1 - time step will not cross boundry
   !              2 - date and time step will not cross boundry

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ts = Tsstep
   tc = Tcode
   IF ((tc == 2 .AND. ts == 1440) .OR. (tc == 3 .AND. ts == 24)) THEN
      !       1 day time step
      ts = 1
      tc = 4
   END IF

   IF (mod(tsb(tc), ts) == 0) THEN
      !       time step should cross valid boundry, check with date
      Retc = 0
      SELECT CASE (tc)
      CASE (1)
      CASE (2)
         !           minute time step, through day
         itmp = Date(5) + Date(4) * 60
         IF (mod(itmp, ts)/=0 .OR. Date(6)/=0) Retc = 2
         RETURN
      CASE (3)
         !           hour time step, through day
         itmp = Date(4)
         IF (Date(5)/=0 .OR. Date(6)/=0 .OR. mod(itmp, ts)/=0) Retc = 2
         RETURN
      CASE (4)
         !           day time step, through day boundry
         IF (Date(6)/=0 .OR. Date(5)/=0 .OR. (Date(4)/=0 .AND. Date(4)/=24)) Retc = 2
         RETURN
      CASE (5)
         !           month time step, through month
         IF (Date(6)/=0 .OR. Date(5)/=0) THEN
            Retc = 2
         ELSE IF (Date(4) == 24) THEN
            IF (daymon(Date(1), Date(2))/=Date(3)) Retc = 2
         ELSE IF (Date(4) == 0 .AND. Date(3)/=1) THEN
            Retc = 2
         END IF
         RETURN
      CASE (6)
         !           year time step, through year
         IF (Date(6)/=0 .OR. Date(5)/=0) THEN
            Retc = 2
         ELSE IF (Date(4) == 24) THEN
            IF (Date(3)/=31 .AND. Date(2)/=12) Retc = 2
         ELSE IF (Date(4) == 0) THEN
            IF (Date(3)/=1 .AND. Date(2)/=1) Retc = 2
         END IF
         RETURN
      END SELECT
      !               sc  mm  hr  dy  mo  yr
      !           seconds time step, through hour
      itmp = Date(6) + Date(5) * 60
      IF (mod(itmp, ts)/=0) Retc = 2
   ELSE
      !       time step will not cross valid boundry
      Retc = 1
   END IF

END SUBROUTINE ckbdry

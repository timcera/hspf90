!

SUBROUTINE inwiox(intflg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CIOWDM.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: intflg
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Specifies interaction for wdm input.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INTFLG - Interactive (1) or non-interactive (0)

   !     + + + INCLUDES + + +

   !     + + + END SPECIFICATIONS + + +

   !     set interactive flag in common
   intfg = intflg

END SUBROUTINE inwiox


SUBROUTINE insvts(wdmfl, dsn, retc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CIOWDM.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: wdmfl
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(OUT) :: retc
   !
   ! Local variable declarations
   !
   INTEGER :: i
   EXTERNAL wdtptq, wdtput
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Saves the time-series array VAL to the WDM file.
   !     Error messages are written to Fortran unit 99.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMFL  - Fortran unit number of the wdm file
   !     DSN    - Data-set number for data
   !     RETC   - Return code
   !              0 - successful

   !     + + + INCLUDES + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     write data to wdm file
   IF (qflag >= 0) THEN
      !       all data has same quality code
      CALL wdtput(wdmfl, dsn, tsstep, dates(1, 1), ipt, dtovwr, qflag, tunits, val, retc)
   ELSE
      !       quality code may vary
      CALL wdtptq(wdmfl, dsn, tsstep, dates(1, 1), ipt, dtovwr, valq, tunits, val, retc)
   END IF
   IF (retc/=0) THEN
      !       error adding data to wdm file
      WRITE(99, 99001) dsn, (dates(i, 1), i = 1, 6), ipt, retc

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(1X, "Warning:  problem writing to wdm file    (insvts)", /, 1X, &
            "            dsn =", &
            & i5, /, 1X, "          start =", i5, 5I3, /, 1X, "           nval =", i5, /, 1X, &
            &"           retc =", i5)
   END IF

END SUBROUTINE insvts


SUBROUTINE infree(wdmfl, dstype, dsn, dsninc, dsnf, retc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: wdmfl
   INTEGER :: dstype
   INTEGER, INTENT(IN) :: dsn
   INTEGER, INTENT(IN) :: dsninc
   INTEGER, INTENT(INOUT) :: dsnf
   INTEGER, INTENT(OUT) :: retc
   !
   ! Local variable declarations
   !
   INTEGER :: gpflg, grcnt, inc, loop, lrec, more, ret
   EXTERNAL wdscha
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Identify an unused data set in a wdm file.  Will start checking
   !     at the data set number supplied in DSN.  The value of DSN will
   !     be incremented by 1 untill an unused data set is found.  If no
   !     free data set is found between DSN and 32000, the first free
   !     data set between 1 and DSN will be returned.  If no free data
   !     set can be found (data sets 1-3200 are already used!), a value
   !     of zero will be returned for DSN.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMFL  - Fortran unit number of the wdm data file
   !     DSTYPE - data set type
   !              1 - time series      6 - rastor
   !              2 - table            7 - space-time
   !              3 - schematic        8 - attribute
   !              4 - project          9 - message
   !              5 - vector
   !     DSN    - initial data set to try
   !     DSNINC - increment to use for successive data set to try
   !     DSNF   - free data set found, a value of zero indicates
   !              no free data set was found
   !     RETC   - return code
   !              0 - found a free data set
   !              -1 -unable to find a free data set

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     LOOP   - infinite loop flag
   !              0 - initial dsn supplied is between 1 and 32000, and
   !                  routine is checking between dsn and 32000 for a
   !                  free dsn
   !              1 - either user supplied an invalid initial dsn or
   !                  no free dsn was found between dsn and 32000, so
   !                  program is now checking between 1 and dsn
   !              2 - all data sets between 1 and 32000 have been checked,
   !                  and no free dsn was found.
   !     MORE   - flag to continue looking for free data set
   !              0 - stop looking
   !              1 - continue looking
   !     GPFLG  - read(1)/write(2) flag
   !     LREC   - record number of first record in data set (contains label)
   !     GRCNT  - number of groups in data set
   !     RET    - return code from call to wdscha
   !                0 - data set exists and is correct DSTYPE
   !              -81 - data set does not exist
   !              -82 - data set exists, but is wrong DSTYPE
   !              -84 - data set number out of range
   !              -85 - trying to write to a read-only data set

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   loop = 0
   more = 1
   gpflg = 2

   !     start with supplied dsn and increment
   dsnf = dsn
   inc = dsninc
   !       outside valid range, use 1
   IF (inc < 1 .OR. inc > 3000) inc = 1
   IF (dsnf <= 0 .OR. dsnf > 32000) THEN
      !       outside valid range, start at 1
      dsnf = 1
      loop = 1
   END IF
   loop_1_1: DO
      !       check to see if the data set exists
      CALL wdscha(wdmfl, dsnf, dstype, gpflg, lrec, grcnt, ret)
      IF (ret == -81) THEN
         !         data set does not exist, done
         more = 0
         retc = 0
      ELSE IF (ret == 0 .OR. ret == -85) THEN
         !         data set exists or data set is read only
         dsnf = dsnf + inc
      ELSE IF (ret == -84) THEN
         !         data set is out of valid range, start at 1
         dsnf = 1
         loop = loop + 1
         IF (loop > 1) THEN
            !           infinity check, have been past dsn 1 before, give it up
            more = 0
            retc = -1
            dsnf = 0
            inc = 1
         END IF
      ELSE
         !         unknown error, try next data set
         dsnf = dsnf + inc
      END IF
      IF (more/=1) EXIT loop_1_1
   END DO loop_1_1

END SUBROUTINE infree


SUBROUTINE wdtptq(wdmfl, dsn, delt, date, nval, dtovwr, qual, tunits, valu, retc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: nval
   INTEGER :: wdmfl
   INTEGER :: dsn
   INTEGER :: delt
   INTEGER, DIMENSION(6) :: date
   INTEGER :: dtovwr
   INTEGER, INTENT(IN), DIMENSION(nval) :: qual
   INTEGER :: tunits
   REAL, DIMENSION(nval) :: valu
   INTEGER, INTENT(INOUT) :: retc
   !
   ! Local variable declarations
   !
   INTEGER :: cont, ipt, knt, kpt, qflag
   INTEGER, DIMENSION(6) :: daten, datew
   INTEGER, SAVE :: len6
   EXTERNAL copyi, timadd, wdtput
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine writes a timeseries and its quality flags to a
   !     WDM file.  Error messages are written to Fortran unit 99.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMFL  - Fortran unit number of WDM file
   !     DSN    - WDM dataset number
   !     DELT   - timestep in TUNITS units
   !     DATE   - start date/time of array VALU
   !     NVAL   - number of values to be written to WDM file
   !     DTOVWR - data overwrite flag
   !     QUAL   - array containing quality flags
   !     TUNITS - time units code
   !              1 - seconds       5 - months
   !              2 - minutes       6 - years
   !              3 - hours         7 - centuries
   !              4 - days
   !     VALU   - timeseries array to be written to WDM file
   !     RETC   - return code from WDTPUT

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATION + + +
   DATA len6/6/

   !     + + + END SPECIFICATIONS + + +

   retc = 0
   !     initialize date, flags, counters, and pointers
   CALL copyi(len6, date, datew)
   qflag = qual(1)
   knt = 1
   kpt = 1
   ipt = 1
   cont = 1
   loop_1_1: DO
      !       does time series need to be saved
      IF (ipt == nval) THEN
         !         last time step, set write flag
         cont = 3
      ELSE IF (qual(ipt + 1)/=qflag) THEN
         !         quality is changing set flag to save data with current flag
         cont = 2
      END IF
      IF (cont > 1) THEN
         !         save data for current quality flag
         CALL wdtput(wdmfl, dsn, delt, datew, knt, dtovwr, qflag, tunits, valu(kpt), retc)
         IF (retc/=0) THEN
            !           error adding data to wdm file
            WRITE(99, 99001) wdmfl, dsn, delt, tunits, dtovwr, qflag

            !     + + + OUTPUT FORMATS + + +
            99001 FORMAT(1X, "in wdtptq, after call to wdtput", /, 1X, "         ", i5, &
                  " = wdmfl", /, &
                  & 1X, "         ", i5, " = dsn", /, 1X, "         ", i5, i2, " = time step", /, &
                  & 1X, "         ", 2I4, " = dtovwr, qflag")
            WRITE(99, 99002) datew, knt, retc
            99002 FORMAT(1X, "         ", 3(i5, 5I3), " = dates", /, 1X, "         ", 2I5, &
                  & " = ipt, ret")
         END IF
         IF (cont == 2) THEN
            !           there is still more data, update date, flags, and pointers
            CALL timadd(datew, tunits, delt, knt, daten)
            CALL copyi(len6, daten, datew)
            kpt = ipt + 1
            qflag = qual(kpt)
            knt = 0
            cont = 1
         END IF
      END IF
      !       update counter and array pointer
      knt = knt + 1
      ipt = ipt + 1
      !       next time step if more data
      IF (cont/=1) EXIT loop_1_1
   END DO loop_1_1

END SUBROUTINE wdtptq

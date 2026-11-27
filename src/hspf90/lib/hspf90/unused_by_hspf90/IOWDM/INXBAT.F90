!

SUBROUTINE inwdva(fe, infl, initfg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CIOWDM.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: fe
   INTEGER, INTENT(IN) :: infl
   INTEGER, INTENT(IN) :: initfg
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: id
   INTEGER :: new
   CHARACTER(80) :: record
   CHARACTER(15) :: sta
   EXTERNAL initax, inwrec
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Advance through standard WATSTORE card image daily values
   !     cards from one data set to the next.

   !     + + + KEYWORDS + + +
   !     WDM file, message file, interactive

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     FE     - Fortran unit number for debug output (0 if none)
   !     INFL   - Fortran unit number of daily values file
   !     INITFG - initialize for new watstore file flag

   !     + + + COMMONS + + +

   !     + + + LOCAL VARIABLES + + +
   !     integer       i

   !     + + + LOCAL DEFINITIONS + + +
   !     NEW    - flag indicating record processing status
   !              0 - continuing processing the same time series
   !              1 - starting to process a new time series
   !              2 - processing last input record
   !              3 - read error
   !     ID     - identifier for type of input record
   !              Z - station header, agency record
   !              H - station header, location record
   !              N - station header, station name record
   !              Y - station header, base discharge record
   !              2 - daily values parameter and statistics record
   !              3 - daily values data record

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     initialize counters, pointers, and dates
   kterr = 0
   !       initialize starting record
   IF (initfg == 1) ktrec = 0
   new = 0

   !     initialize identifiers
   sta = "               "
   id = " "
   loop_1_1: DO

      !       process next record
      CALL inwrec(infl, ktrec, id, record, new)
      IF (sta/=record(2:16)) THEN
         !         new station
         IF (sta == "               ") THEN
            !           this is the first time through
            CALL initax
            new = 1
            sta = record(2:16)
         ELSE
            !           need to get out of this routine
            new = 2
            ktrec = ktrec - 1
            BACKSPACE(infl)
         END IF
      END IF
      IF (new == 2) EXIT loop_1_1
   END DO loop_1_1

END SUBROUTINE inwdva


SUBROUTINE inwdvb(messfl, wdmfl, fe, infl, dsninc, initfg, dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CIOWDM.INC'
   INCLUDE 'CATRIB.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: messfl
   INTEGER :: wdmfl
   INTEGER :: fe
   INTEGER :: infl
   INTEGER :: dsninc
   INTEGER, INTENT(IN) :: initfg
   INTEGER, INTENT(INOUT) :: dsn
   !
   ! Local variable declarations
   !
   INTEGER :: dsnf, izip, len, new, psa, ret, retc
   INTEGER, SAVE :: dstype
   CHARACTER(1) :: id
   CHARACTER(10) :: parmst
   CHARACTER(80) :: record
   CHARACTER(15) :: sta
   EXTERNAL cvwtat, inatrb, infree, initax, insvts, inwat2, inwat3, inwatz, inwhdr, inwrec, &
         & inwsta, wdlbax, zipi, zipr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine reads standard WATSTORE card image daily values
   !     cards that include the station header information and outputs
   !     the information to a new data set in a WDM file.
   !     Only one data set is processed at a time.

   !     + + + KEYWORDS + + +
   !     WDM file

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMFL  - Fortran unit number of WDM file
   !     FE     - Fortran unit number for debug output (0 if none)
   !     INFL   - Fortran unit number of daily values file
   !     DSNINC - increment for new data sets
   !     DSN    - data-set number
   !     INITFG - initialize for new watstore file flag

   !     + + + COMMONS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     NEW    - flag indicating record processing status
   !              0 - continuing processing the same time series
   !              1 - starting to process a new time series
   !              2 - processing last input record
   !              3 - read error
   !     ID     - identifier for type of input record
   !              Z - station header, agency record
   !              H - station header, location record
   !              N - station header, station name record
   !              Y - station header, base discharge record
   !              2 - daily values parameter and statistics record
   !              3 - daily values data record

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATION + + +
   DATA dstype/1/

   !     + + + END SPECIFICATIONS + + +

   !     set wdput arguments
   tsstep = 1
   tunits = 4
   dtovwr = 0
   qflag = 0

   !     initialize counters, pointers, and dates
   kterr = 0
   !       initialize starting record
   IF (initfg == 1) ktrec = 0
   ipt = 0
   new = 0
   dsn = dsn - dsninc
   izip = 0
   len = 18
   CALL zipi(len, izip, dates)

   !     initialize identifiers
   parmst = "          "
   sta = "               "
   id = " "

   !       process next record
   !         record is empty or invalid, get a new record
   100 IF (id == " ") CALL inwrec(infl, ktrec, id, record, new)
   !         agency record
   IF (id == "z") CALL inwatz(infl, fe, ktrec, id, record, acval(85), new)
   IF (sta/=record(2:16)) THEN
      !         new station
      IF (sta == "               ") THEN
         !           either this is the first time through or we are
         !           processing multiple data sets
         CALL initax
         parmst = "          "
         new = 1
         sta = record(2:16)
         CALL inwsta(sta, acval(1), aival(13))
      ELSE
         !           need to get out of this routine
         new = 2
         ktrec = ktrec - 1
         BACKSPACE(infl)
      END IF
   END IF
   !       process record according to type
   IF (id == "z" .OR. (sta == record(2:16) .AND. (id == "h" .OR. id == "y" .OR. id == "n"))) THEN
      !         same station record, same station
      CALL inwhdr(infl, fe, sta, ktrec, id, record, new)
   ELSE IF (id == "2" .AND. record(2:16) == sta) THEN
      !         parameter/statistics record, same station
      CALL inwat2(infl, fe, ktrec, id, record, sta, parmst, new, aival(14))
      CALL cvwtat(messfl, aival(14), acval(17))
   ELSE IF (id == "3" .AND. record(2:16) == sta) THEN
      !         daily values record, same station
      IF (new == 1) THEN
         !           this is a new time series, get base year from record
         READ(record(17:20), 99001) aival(6)

         !     + + + INPUT FORMATS + + +
         99001 FORMAT(i4)
         !           get the data set number
         dsn = dsn + dsninc
         retc = 0
         !           get a free dsn
         CALL infree(wdmfl, dstype, dsn, dsninc, dsnf, ret)
         IF (ret == 0) THEN
            !             add data set
            dsn = dsnf
            CALL wdlbax(wdmfl, dsn, dstype, aival(11), aival(12), aival(8), aival(9), aival(10), &
                  & psa)
            retc = 1
            !             data set found, copied, or created, add/update attributes
            CALL inatrb(messfl, fe, wdmfl, dsn, ret)
            !               problem, set return code
            IF (ret/=0) retc = -1
         ELSE
            !             couldn't find a free dsn
            retc = -1
         END IF
         !           fill time-series array with missing value
         ipt = mxval
         CALL zipr(ipt, arval(1), val)
         ipt = 0
         new = 0
      END IF
      loop_1_1: DO
         !           process the daily values records
         CALL inwat3(infl, fe, id, record, sta, new)
         IF (ipt > 0) THEN
            !             save the daily values to the wdm
            CALL insvts(wdmfl, dsn, retc)
            CALL zipr(ipt, arval(1), val)
            ipt = 0
            dates(1, 1) = 0
         END IF
         !           continue reading daily values if same station
         IF (id/="3" .OR. record(2:16)/=sta) EXIT loop_1_1
      END DO loop_1_1
   ELSE IF (new/=2) THEN
      !         invalid or bad record (not end of file)
      kterr = kterr + 1
      WRITE(fe, 99002) ktrec, kterr, record(1:40), record(41:80)

      !     + + + OUTPUT FORMATS + + +
      99002 FORMAT(/, " Warning:  unexpected or invalid record at", i6, ", kount is", i6, &
            " (inwdvx)", &
            & /, "          ", a40, /, "          ", a40)
      id = " "
   END IF
   !       continue processing if end of file not reached
   IF (new/=2) GOTO 100

END SUBROUTINE inwdvb

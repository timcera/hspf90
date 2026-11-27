!

SUBROUTINE inwatz(infl, fe, ktrec, id, record, agency, new)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: infl
   INTEGER, INTENT(IN) :: fe
   INTEGER, INTENT(INOUT) :: ktrec
   CHARACTER(1), INTENT(INOUT) :: id
   CHARACTER(80), INTENT(INOUT) :: record
   CHARACTER(1), INTENT(OUT), DIMENSION(8) :: agency
   INTEGER, INTENT(INOUT) :: new
   !
   ! Local variable declarations
   !
   INTEGER :: i
   EXTERNAL inwrec
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Process the standard Watstore card-image "Z" record for
   !     agency name.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INFL   - Fortran unit number of the input file
   !     FE     - Fortran unit number of file for debug output
   !     KTREC  - record count
   !     ID     - record identifier for input record
   !              Z - agency record
   !     RECORD - record from input file
   !     AGENCY - agency
   !     NEW    - record processing flag
   !              1 - new record, new time series
   !              2 - end of file
   !              3 - read error

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +
   loop_1_1: DO

      !     + + + END SPECIFICATIONS + + +

      !       process next record
      IF (id == "z") THEN
         !         agency: new agency record
         READ(record(33:40), 99001)(agency(i), i = 1, 5)
         !     + + + INPUT FORMATS + + +
         99001 FORMAT(80A1)
         agency(6) = " "
         agency(7) = " "
         agency(8) = " "
      END IF
      !       get a new record
      CALL inwrec(infl, ktrec, id, record, new)
      !         new record is not an agency record
      IF (new == 0 .AND. id/="z") new = 1
      !       if valid station header record, process it
      IF (new/=0) EXIT loop_1_1
   END DO loop_1_1

END SUBROUTINE inwatz


SUBROUTINE inwhdr(infl, fe, sta, ktrec, id, record, new)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CATRIB.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: infl
   INTEGER :: fe
   CHARACTER(15), INTENT(IN) :: sta
   INTEGER :: ktrec
   CHARACTER(1) :: id
   CHARACTER(80) :: record
   INTEGER, INTENT(OUT) :: new
   !
   ! Local variable declarations
   !
   INTEGER :: cont, i, newr
   CHARACTER(80), DIMENSION(4), SAVE :: header
   REAL :: holdr
   EXTERNAL inwath, inwrec
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Process station header records in the standard WATSTORE card-image
   !     format.  Subroutine will keep reading input file until a record
   !     that is not a station header record is encountered, or until a
   !     new station is encountered.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INFL   - Fortran unit number of the input file
   !     FE     - Fortran unit number of file for debug output
   !     STA    - station identifier
   !     KTREC  - record count
   !     ID     - record identifier for input record
   !              Z - agency record
   !              H - location record
   !              N - station name record
   !              Y - base discharge record
   !     RECORD - record from input file
   !     NEW    - processing status indicator
   !              0 - new record being returned
   !              1 - new station
   !              2 - end of file
   !              3 - read error

   !     + + + INCLUDES + + +

   !     + + + SAVES + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA header/"   ", "    ", "    ", "    "/

   !     + + + END SPECIFICATSIONS + + +

   cont = 1
   loop_1_1: DO
      !       process next record
      IF (record(2:16)/=sta .AND. id/="z") THEN
         !         new station (no sta on agency record)
         cont = 2
         new = 1
      ELSE
         !         expected station, get attribute information from header
         IF (id == "z" .AND. header(1)/=record) THEN
            !           agency: new agency record
            header(1) = record
            new = 1
            READ(record(33:37), 99001)(acval(i), i = 85, 89)
            acval(90) = " "
            acval(91) = " "
            acval(92) = " "
         ELSE IF (id == "h" .AND. header(2)/=record) THEN
            !           new location record, initialize attributes
            header(2) = record
            new = 1
            CALL inwath(record)
         ELSE IF (id == "n" .AND. header(3)/=record) THEN
            !           stanam: new station name
            header(3) = record
            new = 1
            READ(record(17:64), 99001)(acval(i), i = 21, 68)
            !             gucode: geologic unit code
            IF (record(65:72)/="        ") READ(record(65:72), 99001)(acval(i), i = 1, 77, 84)
            IF (record(73:73)/=" ") THEN
               !             aqtype: aquifer type
               acval(73) = record(73:73)
               acval(74) = " "
               acval(75) = " "
               acval(76) = " "
            END IF
         ELSE IF (id == "y" .AND. header(4)/=record) THEN
            !           baseq: base discharge
            header(4) = record
            new = 1
            READ(record(17:23), 99002, err=20) holdr
            99002 FORMAT(f7.0)
            arval(8) = holdr
         END IF

         !         get a new record
         20 CALL inwrec(infl, ktrec, id, record, newr)
         IF (newr == 0 .AND. (id/="z" .AND. id/="h" .AND. id/="n" .AND. id/="y")) THEN
            !           new record not station header, assume same station
            cont = 2
         ELSE IF (newr/=0) THEN
            new = newr
            cont = 2
         END IF
      END IF
      !       if valid station header record, process it
      IF (cont/=1) EXIT loop_1_1
   END DO loop_1_1

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(80A1)

END SUBROUTINE inwhdr


SUBROUTINE inwath(record)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CATRIB.INC'
   !
   ! Dummy argument declarations
   !
   CHARACTER(80), INTENT(IN) :: record
   !
   ! Local variable declarations
   !
   INTEGER :: holdi, i
   REAL :: holdr
   REAL, DIMENSION(3) :: ltlg
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Reads information from a Station header location record.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + INCLUDES + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   IF (record(17:22)/="      ") THEN
      !       latdeg: latitude
      READ(record(17:22), 99002, err=100) ltlg
      99002 FORMAT(3F2.0)
      arval(2) = ltlg(1) + ltlg(2) / 60.0 + ltlg(3) / 3600.0
   END IF
   100 IF (record(23:29)/="       ") THEN
      !       lngdeg: longitude
      READ(record(23:29), 99003, err=200) ltlg
      99003 FORMAT(f3.0, 2F2.0)
      arval(3) = ltlg(1) + ltlg(2) / 60.0 + ltlg(3) / 3600.0
   END IF
   200 IF (record(32:33)/="  ") THEN
      !       stfips: state code
      READ(record(32:33), 99004, err=300) holdi
      aival(16) = holdi
   END IF
   300 IF (record(34:35)/="  ") THEN
      !       dscode: district code
      READ(record(34:35), 99004, err=400) holdi
      aival(17) = holdi
   END IF
   400 IF (record(36:38)/="   ") THEN
      !       cocode: county code
      READ(record(36:38), 99005, err=500) holdi
      99005 FORMAT(i3)
      aival(18) = holdi
   END IF
   500 IF (record(39:40)/="  ") THEN
      !       siteco: site code
      READ(record(39:40), 99001)(acval(i), i = 69, 70)

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(80A1)
      acval(71) = " "
      acval(72) = " "
   END IF
   IF (record(41:48)/="        ") THEN
      !       hucode: hydrologic unit code
      READ(record(41:48), 99006, err=600) holdi
      99006 FORMAT(i8)
      aival(19) = holdi
   END IF
   600 IF (record(49:55)/="       ") THEN
      !       darea: total drainage area
      READ(record(49:55), 99007, err=700) holdr
      arval(4) = holdr
   END IF
   700 IF (record(56:62)/="       ") THEN
      !       contda: contributing drainage area
      READ(record(56:62), 99007, err=800) holdr
      arval(5) = holdr
   END IF
   800 IF (record(63:70)/="        ") THEN
      !       datum: datum elevation
      READ(record(63:70), 99008, err=900) holdr
      99008 FORMAT(f8.0)
      arval(6) = holdr
   END IF
   900 IF (record(71:79)/="         ") THEN
      !       welldp: total well depth
      READ(record(71:79), 99009, err=99999) holdr
      99009 FORMAT(f9.0)
      arval(7) = holdr
   END IF
   99004 FORMAT(i2)
   99007 FORMAT(f7.0)

   99999 END SUBROUTINE inwath


SUBROUTINE inwat2(infl, fe, ktrec, id, record, sta, parmst, new, aival)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: infl
   INTEGER :: fe
   INTEGER :: ktrec
   CHARACTER(1) :: id
   CHARACTER(80) :: record
   CHARACTER(15), INTENT(IN) :: sta
   CHARACTER(10), INTENT(INOUT) :: parmst
   INTEGER, INTENT(OUT) :: new
   INTEGER, INTENT(OUT), DIMENSION(2) :: aival
   !
   ! Local variable declarations
   !
   INTEGER :: cont, newt, parm, stat
   EXTERNAL inwrec
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Process the parameter and statistics record.  Subroutine will
   !     keep reading input file until a record that is not a "2" card
   !     is found.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INFL   - Fortran unit number of input file
   !     FE     - Fortran unit number for debug output file
   !     KTREC  - records processed
   !     ID     - type identifier for record
   !              2 - parameter and statistics record
   !     RECORD - record from input file
   !     STA    - station identifier
   !              enters as last station processed
   !              leaves as current station being processed
   !     PARMST - parameter and statistics identifier
   !              enters and parm and stat for last station processed
   !              leaves as parm and stat for current station being processed
   !     NEW    - indicator for processing status
   !              0 - new record, same time series
   !              1 - new record,  new time series
   !              2 - reached end of input file
   !              3 - read error
   !     AIVAL  - parameter and statistics attributes
   !              (1) - PARMCD, parameter code
   !              (2) - STATCD, statistics code

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     look at the record
   cont = 1
   loop_1_1: DO
      !       check for new time series
      IF (record(2:16)/=sta) THEN
         !         station has changed
         new = 1
         cont = 2
      ELSE IF (record(29:38)/=parmst) THEN
         !         parmcd,statcd: parameter or statistics code has changed
         new = 1
         parmst = record(29:38)
         READ(parmst, 99001, err=20) parm, stat

         !     + + + INPUT FORMATS + + +
         99001 FORMAT(2I5)
         !           successful read
         aival(1) = parm
         aival(2) = stat
         GOTO 40
         !           read error
         20 aival(1) = -999
         aival(2) = -999
         !         get a new record
         40 CALL inwrec(infl, ktrec, id, record, newt)
         IF (newt == 0 .AND. id/="2") THEN
            !           new record is not parameter/statistics record
            cont = 2
         ELSE IF (newt/=0) THEN
            new = newt
            cont = 2
         END IF
      ELSE
         !         no change in station, parameter or statistics, get record
         CALL inwrec(infl, ktrec, id, record, newt)
         IF (newt == 0 .AND. id/="2") THEN
            !           new record is not parameter/statistics record
            cont = 2
         ELSE IF (newt/=0) THEN
            new = newt
            cont = 2
         END IF
      END IF
      !       if 2 record, process it
      IF (cont/=1) EXIT loop_1_1
   END DO loop_1_1

END SUBROUTINE inwat2


SUBROUTINE inwat3(infl, fe, id, record, sta, new)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CIOWDM.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: infl
   INTEGER :: fe
   CHARACTER(1) :: id
   CHARACTER(80) :: record
   CHARACTER(15), INTENT(INOUT) :: sta
   INTEGER, INTENT(INOUT) :: new
   !
   ! Local variable declarations
   !
   INTEGER :: cd, cont, j, jn, jpt, kount, len7, retc
   INTEGER, EXTERNAL :: daymon
   EXTERNAL inwrec, rdvalu, timdif
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     reads and process watstore daily values "3" records

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INFL   - Fortran unit number of the input file
   !     FE     - Fortran unit number for debug output
   !     ID     - record type identifier
   !              3 - valid watstore daily values record to be processed
   !              /= 3 - not a daily values record, return to calling program
   !     RECORD - input record being processed
   !     STA    - station number being processed
   !     NEW    - indicator flag for status for time series being processed

   !     + + + COMMONS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     CONT   - flag to continue reading input file
   !              1 - continue reading
   !              2 - stop reading, time-series has changed or buffer
   !                  is full, Return to calling program to empty it.

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   len7 = 7
   cont = 1
   loop_1_1: DO
      !       check for new time series
      IF (record(2:16)/=sta) THEN
         !         station has changed
         sta = record(2:16)
         new = 1
         cont = 2
      ELSE
         !         same station, get year, month, and card number, calculate day
         READ(record, 99001) dates(1, 2), dates(2, 2), cd

         !     + + + INPUT FORMATS + + +
         99001 FORMAT(16X, i4, i2, i2)
         dates(3, 2) = (cd - 1) * 8 + 1
         IF (cd < 4) THEN
            !           first three records contain 8 values
            jn = 8
         ELSE
            !           last record for the month, number depends on the month
            jn = daymon(dates(1, 2), dates(2, 2)) - 24
         END IF
         IF (ipt == 0) THEN
            !           start new array of data
            dates(1, 1) = dates(1, 2)
            dates(2, 1) = dates(2, 2)
            dates(3, 1) = dates(3, 2)
            iptn = 1
         ELSE
            !           add to existing array of data, determine position
            CALL timdif(dates(1, 1), dates(1, 2), tunits, tsstep, iptn)
            iptn = iptn + 1
         END IF
         IF (iptn + jn > mxval) THEN
            !           new data will not fit, empty array
            cont = 2
         ELSE
            !           add data to array
            jpt = 25
            kount = 0
            DO j = 1, jn
               !             read data from card
               IF (record(jpt:jpt + 6)/="       ") THEN
                  !               found data in field
                  ipt = iptn
                  CALL rdvalu(len7, record(jpt:jpt + 6), val(ipt), retc)
                  !                 error reading card
                  IF (retc/=0) kount = kount + 1
               ELSE
                  !               blank field, use missing value filler
                  ipt = iptn
               END IF
               jpt = jpt + 7
               iptn = iptn + 1
            END DO
            !             error on input record
            IF (kount/=0) kterr = kterr + 1

            !           get next record
            CALL inwrec(infl, ktrec, id, record, new)
            IF (new == 0 .AND. id/="3") THEN
               !             not a unit values record
               cont = 2
            ELSE IF (new/=0) THEN
               cont = 2
            END IF
         END IF
      END IF
      !       if still daily value record & same station, continue processing
      IF (cont/=1) EXIT loop_1_1
   END DO loop_1_1

END SUBROUTINE inwat3


SUBROUTINE inwatb(infl, fe, id, record, sta, new)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CIOWDM.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: infl
   INTEGER :: fe
   CHARACTER(1) :: id
   CHARACTER(80) :: record
   CHARACTER(15), INTENT(INOUT) :: sta
   INTEGER, INTENT(INOUT) :: new
   !
   ! Local variable declarations
   !
   INTEGER :: cont, delt, i, j, jn, jpt, kount, len7, retc, rpd
   INTEGER, SAVE :: orpd
   EXTERNAL inhrmn, inwrec, rdvalu, timdif
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     reads and process watstore unit values "B" records

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INFL   - Fortran unit number of the input file
   !     FE     - Fortran unit number for debug output
   !     ID     - record type identifier
   !              B - valid watstore unit values record to be processed
   !              /= B - not a unit values record, return to calling program
   !     RECORD - input record being processed
   !     STA    - station number being processed
   !     NEW    - indicator flag for status for time series being processed

   !     + + + COMMONS + + +

   !     + + + SAVES + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     CONT   - flag to continue reading input file
   !              1 - continue reading
   !              2 - stop reading, time-series has changed or buffer
   !                  is full, Return to calling program to empty it.

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA orpd/0/

   !     + + + END SPECIFICATIONS + + +

   len7 = 7
   cont = 1
   loop_1_1: DO
      !       check for new time series
      IF (record(2:16)/=sta) THEN
         !         station has changed
         sta = record(2:16)
         new = 1
         cont = 2
      ELSE
         !         same station, get date/time and readings per day
         READ(record, 99001)(dates(i, 2), i = 1, 5), rpd

         !     + + + INPUT FORMATS + + +
         99001 FORMAT(16X, i4, 4I2, 2X, i5)
         IF (ipt == 0) THEN
            !           start new array of data
            delt = 1440 / rpd
            tsstep = delt
            !           adjust time from end of time step to begining
            CALL inhrmn(delt, dates(4, 2), dates(5, 2))
            dates(1, 1) = dates(1, 2)
            dates(2, 1) = dates(2, 2)
            dates(3, 1) = dates(3, 2)
            dates(4, 1) = dates(4, 2)
            dates(5, 1) = dates(5, 2)
            iptn = 1
            orpd = rpd
            IF (rpd >= 6) THEN
               !             full records
               jn = 6
            ELSE
               !             record will not be full
               jn = rpd
            END IF
         ELSE IF (orpd/=rpd) THEN
            !           same time series, but time step has changed, empty array
            cont = 2
         ELSE
            !           adjust time from end of time step to beginning
            CALL inhrmn(delt, dates(4, 2), dates(5, 2))
            !           add to existing array of data, determine position
            CALL timdif(dates(1, 1), dates(1, 2), tunits, tsstep, iptn)
            iptn = iptn + 1
         END IF
         !           new data will not fit, empty array
         IF (iptn + jn > mxval) cont = 2

         IF (cont == 1) THEN
            !           add data to array
            jpt = 39
            kount = 0
            DO j = 1, jn
               !             read data from card
               IF (record(jpt:jpt + 6)/="       ") THEN
                  !               found data in field
                  ipt = iptn
                  CALL rdvalu(len7, record(jpt:jpt + 6), val(ipt), retc)
                  !                 error reading card
                  IF (retc/=0) kount = kount + 1
               ELSE
                  !               blank field, use missing value filler
                  ipt = iptn
               END IF
               jpt = jpt + 7
               iptn = iptn + 1
            END DO
            !             error on input record
            IF (kount/=0) kterr = kterr + 1

            !           get next record
            CALL inwrec(infl, ktrec, id, record, new)
            IF (new == 0 .AND. id/="b") THEN
               !             not a unit values record
               cont = 2
            ELSE IF (new/=0) THEN
               cont = 2
            END IF
         END IF
      END IF
      !       if still unit value record & same station, continue processing
      IF (cont/=1) EXIT loop_1_1
   END DO loop_1_1

END SUBROUTINE inwatb


SUBROUTINE inwat1(infl, fe, ktrec, id, record, sta, new, aival, acval)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: infl
   INTEGER :: fe
   INTEGER :: ktrec
   CHARACTER(1) :: id
   CHARACTER(80) :: record
   CHARACTER(15), INTENT(IN) :: sta
   INTEGER :: new
   INTEGER, DIMENSION(15) :: aival
   CHARACTER(1), DIMENSION(76) :: acval
   !
   ! Local variable declarations
   !
   INTEGER :: cont, holdi, i
   EXTERNAL inwrec, inwsta
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Process the station record for basin characteristics.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INFL   - Fortran unit number of the input file
   !     FE     - Fortran unit number for messages and warnings
   !     KTREC  - records processed
   !     ID     - record type identifier
   !              0 or 1 - station identifier
   !     RECORD - input record being processed
   !     STA    - staiton number being processed
   !     NEW    - indicator flag for status of time series being processed
   !     AIVAL  - ????
   !     ACVAL  - ????

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   cont = 1
   loop_1_1: DO
      !       check for new station
      IF (record(2:16)/=sta) THEN
         !         station has changed
         cont = 2
      ELSE
         !         expected station
         !         staid:  station id
         CALL inwsta(record(2:16), acval(1), aival(13))
         !         stanam:  new station name
         READ(record(21:68), 99001)(acval(i), i = 21, 68)
         IF (record(76:80)/="     ") THEN
            !           agency:  agency
            READ(record(76:80), 99001)(acval(i), i = 69, 73)
            acval(74) = " "
            acval(75) = " "
            acval(76) = " "
         END IF
         IF (record(17:18)/="  ") THEN
            !           stfips:  state code
            READ(record(17:18), 99002, err=20) holdi
            aival(14) = holdi
         END IF
         20 IF (record(19:20)/="  ") THEN
            !           dscode:  district code
            READ(record(19:20), 99002, err=40) holdi
            aival(15) = holdi
         END IF
         !         get a new record
         40 CALL inwrec(infl, ktrec, id, record, new)
         IF (new == 0 .AND. (id/="0" .AND. id/="1")) THEN
            !           new record not station identifier
            cont = 2
         ELSE IF (new/=0) THEN
            cont = 2
         END IF
      END IF
      !       continue processing if station identifier record
      IF (cont/=1) EXIT loop_1_1
   END DO loop_1_1

   !     + + + INUT FORMATS + + +
   99001 FORMAT(48A1)
   99002 FORMAT(i2)

END SUBROUTINE inwat1


SUBROUTINE inwatc(infl, fe, ktrec, id, record, sta, new, abval, index, kndx)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: infl
   INTEGER :: fe
   INTEGER :: ktrec
   CHARACTER(1) :: id
   CHARACTER(80) :: record
   CHARACTER(15), INTENT(IN) :: sta
   INTEGER :: new
   REAL, INTENT(OUT), DIMENSION(200) :: abval
   INTEGER, INTENT(OUT), DIMENSION(200) :: index
   INTEGER, INTENT(INOUT) :: kndx
   !
   ! Local variable declarations
   !
   INTEGER :: cont, i, ipt, ipt2, iptn, num
   REAL :: val
   EXTERNAL inwrec
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Process the basin characteristics records

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   cont = 1
   loop_1_1: DO
      !       check for new station
      IF (record(2:16)/=sta) THEN
         !         station has changed
         cont = 2
      ELSE
         !         same station, get characteristics
         ipt = 17
         ipt2 = 20
         iptn = 26
         DO i = 1, 6
            !           look at each field
            IF (record(ipt2:iptn)/="       " .AND. record(ipt2:iptn)/=" 999999") THEN
               !             basin characteristic is not missing
               READ(record(ipt:iptn), 99001, err=10) num, val

               !     + + + INPUT FORMATS + + +
               99001 FORMAT(i3, f7.0)
               !               successful read, save characteristic
               IF (num > 0 .AND. num <= 200) THEN
                  !                 valid characteristic index
                  kndx = kndx + 1
                  abval(kndx) = val
                  index(kndx) = num
               END IF
               !               read error
            END IF
            10 ipt = ipt + 10
            ipt2 = ipt2 + 10
            iptn = iptn + 10
         END DO

         !         get next record
         CALL inwrec(infl, ktrec, id, record, new)
         IF (new/=0 .AND. id/="2") THEN
            !           new record not a basin characteristics record
            cont = 2
         ELSE IF (new/=0) THEN
            cont = 2
         END IF
      END IF
      !       if still basin characteristics record, continue processing
      IF (cont/=1) EXIT loop_1_1
   END DO loop_1_1

END SUBROUTINE inwatc


SUBROUTINE inwtp1(infl, fe, calnd, id, record, sta, new)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CIOWDM.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: infl
   INTEGER, INTENT(IN) :: fe
   INTEGER, DIMENSION(2) :: calnd
   CHARACTER(1) :: id
   CHARACTER(80) :: record
   CHARACTER(15), INTENT(IN) :: sta
   INTEGER, INTENT(INOUT) :: new
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(3) :: datec
   INTEGER, SAVE :: lenq
   REAL :: peak
   CHARACTER(1), DIMENSION(12) :: peakq
   INTEGER, EXTERNAL :: pkqlty
   INTEGER :: year
   EXTERNAL inwrec, ioclnd
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Process watstore card image annual peak flow records to
   !     be written to a wdm time-series data set.  Will read both
   !     the "3" records of annual peak flow and the "4" records for
   !     partial record data.  The highest peak occurring in the year
   !     will be saved to the data set.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INFL   - Fortran unit number of the input peak flow file
   !     FE     - Fortran unit number of file for debug output
   !     CALND  - calender months for year or season
   !              (1) - beginning month (1-Jan,...12-Dec)
   !              (2) - ending month (1-Jan,...12-Dec)
   !     ID     - record identifier for input record
   !     RECORD - record from input file
   !     STA    - station currently being processed
   !     NEW    - indicator for processing
   !              1 - new station
   !              2 - end of file encountered

   !     + + + INCLUDES + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA lenq/12/

   !     + + + END SPECIFICATIONS + + +

   new = 0
   !       check for same time series
   100 IF (record(2:16)/=sta) THEN
      !         station has changed
      new = 1
   ELSE IF (record(25:31)/="       ") THEN
      !         peakf field is blank, skip this record
      !         expected station - get year, peak, and qualification codes
      READ(record(17:43), 99001, err=150) datec, peak, peakq

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(i4, i2, i2, f7.0, 12A1)
      !           successful read - get year based on begin and end months
      CALL ioclnd(calnd, datec(1), datec(2), year)
      IF (year > 0) THEN
         !             valid date
         !               first peak for this time series, save year
         IF (dates(1, 1) == 0) dates(1, 1) = year
         !             determine position in val array
         ipt = year - dates(1, 1) + 1
         IF (ipt > 0 .AND. ipt <= mxval) THEN
            !               date is within valid range
            IF (val(ipt) < 0.001) THEN
               !                 first peak for this year, save it
               val(ipt) = peak
               valq(ipt) = pkqlty(lenq, peakq)
               !                 there is already a peak for this year
            ELSE IF (peak > val(ipt)) THEN
               !                   this peak is higher, save it
               val(ipt) = peak
               valq(ipt) = pkqlty(lenq, peakq)
            END IF
         ELSE IF (ipt <= 0) THEN
            !               this date is before start date, warning
            WRITE(fe, 99003) ktrec, dates(1, 1), record(1:40), record(41:80)
            99003 FORMAT(/, " Warning: unexpected or invalid record at", i6, /, &
                  &"         expected a date after", i5, " found", /, "          ", a40, /, &
                  &"          ", a40)
         ELSE
            !               big problem, too many years, probably input file error
            WRITE(fe, 99005) ktrec, dates(1, 1), record(1:40), record(41:80)
            99005 FORMAT(/, " Warning:  unexpected or invalid record at", i6, /, &
                  &"           too many years after start date", i5, /, "          ", a40, /, &
                  &"          ", a40)
         END IF
      ELSE
         !             date is invalid, skip
         WRITE(fe, 99004) ktrec, record(1:40), record(41:80)
         99004 FORMAT(/, " Warning:  unexpected or invalid record at", i6, /, &
               &"           record contains an invalid date", /, "          ", a40, /, &
               &"          ", a40)
      END IF
      GOTO 200
      !           error reading record, print warning message
      150 WRITE(fe, 99002) record(1:40), record(41:80)

      !     + + + OUTPUT FORMATS + + +
      99002 FORMAT(/, " Warning: unexpected or invalid record at", i6, /, "          ", a40, /, &
            &"          ", a40)
   END IF
   200 IF (new == 0) THEN
      !         get next record
      CALL inwrec(infl, ktrec, id, record, new)
      !           new record not a peak flow record
      IF (new == 0 .AND. (id/="3" .AND. id/="4")) new = 1
   END IF
   !       if still peak flow record, continue processing
   IF (new == 0) GOTO 100

END SUBROUTINE inwtp1


SUBROUTINE inwtp2(infl, fe, ktrec, id, record, sta, new)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CIOWTB.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: infl
   INTEGER, INTENT(IN) :: fe
   INTEGER :: ktrec
   CHARACTER(1) :: id
   CHARACTER(80) :: record
   CHARACTER(15), INTENT(IN) :: sta
   INTEGER, INTENT(INOUT) :: new
   !
   ! Local variable declarations
   !
   INTEGER :: i
   EXTERNAL inwrec
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Process watstore card image annual peak flow records to
   !     be written to a wdm table data set.  Will read both the "3" type
   !     annual peak records and the "4" type partial record peaks.  All
   !     peaks will be stored in the data set.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INFL   - Fortran unit number of the input peak flow file
   !     FE     - Fortran unit number of file for debug output
   !     KTREC  - number of records processed
   !     ID     - record identifier for input record
   !     RECORD - record from input file
   !     STA    - station currently being processed
   !     NEW    - indicator for processing
   !              1 - new station
   !              2 - end of file encountered
   !              3 - read error

   !     + + + INCLUDES + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +
   loop_1_1: DO

      !     + + + END SPECIFICATIONS + + +

      !       check for same time series
      IF (record(2:16)/=sta) THEN
         !         station has changed
         new = 1
      ELSE IF (npt >= mxpk) THEN
         !         too many peaks for this station
         new = 2
         WRITE(fe, 99003) ktrec, mxpk, record(1:40), record(41:80)
         99003 FORMAT(/, " Warning:  unexpected or invalid record at", i6, /, &
               &"           too many peaks, maximum expected is", i4, /, "          ", a40, /, &
               &"          ", a40)
      ELSE
         !         expected station - get year, peak, and qualification codes
         npt = npt + 1
         READ(record(17:80), 99001, err=20) pkyr(npt), pkmo(npt), pkdy(npt), pk(npt), &
               & (pkq(i, npt), i = 1, 12), pkg(npt), (pkgq(i, npt), i = 1, 4), pkhi(npt), ggmo(npt)&
               , &
               & ggdy(npt), gg(npt), (ggq(i, npt), i = 1, 4)

         !     + + + INPUT FORMATS + + +
         99001 FORMAT(i4, i2, i2, f7.0, 12A1, f8.0, 4A1, i4, i2, i2, f8.0, 4A1)
         !           successful read, make sure no false 0.0 data saved
         !             peak field is blank
         IF (record(25:31) == "       ") pk(npt) = -99999.0
         !             gage height field is blank
         IF (record(44:51) == "        ") pkg(npt) = -99999.0
         !             second gage height field is blank
         IF (record(64:71) == "        ") gg(npt) = -99999.0
         GOTO 40
         !           read error
         20 npt = npt - 1
         WRITE(fe, 99002) ktrec, record(1:40), record(41:80)

         !     + + + OUTPUT FORMATS + + +
         99002 FORMAT(/, " Warning: unexpected or invalid record at", i6, /, "          ", a40, /, &
               &"          ", a40)

         !         get next record
         40 CALL inwrec(infl, ktrec, id, record, new)
         !           new record not a peak flow record
         IF (new == 0 .AND. (id/="3" .AND. id/="4")) new = 1
      END IF
      !       if still peak flow record, continue processing
      IF (new/=0) EXIT loop_1_1
   END DO loop_1_1

END SUBROUTINE inwtp2


SUBROUTINE inwhl2(infl, fe, ktrec, id, record, sesn, ndys, loc, year, flag, new)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CATRIB.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: infl
   INTEGER :: fe
   INTEGER :: ktrec
   CHARACTER(1), INTENT(INOUT) :: id
   CHARACTER(80) :: record
   CHARACTER(4), INTENT(INOUT) :: sesn
   CHARACTER(5), INTENT(INOUT) :: ndys
   CHARACTER(37), INTENT(INOUT) :: loc
   INTEGER, INTENT(OUT) :: year
   INTEGER, INTENT(OUT) :: flag
   INTEGER, INTENT(INOUT) :: new
   !
   ! Local variable declarations
   !
   INTEGER :: cont
   EXTERNAL inwrec, inwsta, ndytst
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Process watstore card image n-day high and/or low flow station
   !     identifier records.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INFL   - Fortran unit number of the input peak flow file
   !     FE     - Fortran unit number of file for debug output
   !     KTREC  - count of records processed
   !     ID     - record identifier for input record
   !     RECORD - record from input file
   !     SESN   - begin and end month of season or year
   !              1:2 - 2 digit start month
   !              3:4 - 2 digit end month
   !     NDYS   - n-day identification
   !              1:2 - high or low indication
   !                    " 2" - low flow
   !                    " 3" - high flow
   !                    others - unknown
   !              3:5 - number of days for flow
   !     LOC    - location identification
   !               1:15 - station id
   !              16:21 - cross section
   !              22:27 - depth
   !              28:32 - parameter code
   !              33-37 - statistics code
   !     YEAR   - starting year for this set of values
   !     FLAG   - processing flag
   !              0 - same station, n-day, and season
   !              1 - same station, new n-day or season
   !              2 - new station/location
   !     NEW    - indicator for input file
   !              1 - file still available
   !              2 - end of file encountered

   !     + + + INCLUDES + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   new = 1
   cont = 1
   !       get the starting year
   100 READ(record(44:47), 99001, err=300) year

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(i4)
   !         status: 0-same n-day, 1-new n-day, 2-new location
   IF (record(2:38) == loc .AND. record(39:43) == ndys .AND. record(52:55) == sesn) THEN
      !           same n-day, season, and location, break in record
      flag = 0
   ELSE
      !           new time series
      IF (record(39:43)/=ndys) THEN
         !             new n-day
         flag = 1
         ndys = record(39:43)
         !             tstype: time series type
         CALL ndytst(ndys, acval(17))
      END IF
      IF (record(52:55)/=sesn) THEN
         !             change in season
         flag = 1
         sesn = record(52:55)
         !             seasbg,seasnd: season begin and end months
         READ(sesn, 99002, err=120) aival(16), aival(17)
         99002 FORMAT(2I2)
         !               successful read
         GOTO 150
         !               read error
         120 aival(16) = 0
         aival(17) = 0
      END IF
      150 IF (record(2:38)/=loc) THEN
         !             new location/description
         flag = 2
         loc = record(2:38)
         !             staid,istaid: station number
         CALL inwsta(record(2:16), acval(1), aival(13))
         IF (record(17:22)/="999999" .AND. record(17:22)/="      ") THEN
            !               xseclc: cross-section location
            READ(record(17:22), 99003, err=160) arval(2)
            99003 FORMAT(f6.0)
            GOTO 180
            160 arval(2) = 0
         END IF
         180 IF (record(23:28)/="999999" .AND. record(23:28)/="      ") THEN
            !               depth: sampling depth
            READ(record(23:28), 99004, err=190) arval(3)
            GOTO 200
            190 arval(3) = 0.0
         END IF
         200 IF (record(29:38)/="9999999999" .AND. record(29:38)/="          ") THEN
            !               parmcd,statcd: parameter and statistics codes
            READ(record(29:38), 99004, err=210) aival(14), aival(15)
            GOTO 400
            210 aival(14) = 0
            aival(15) = 0
         END IF
      END IF
   END IF
   GOTO 400
   !         error reading starting year
   300 cont = 2
   id = " "
   400 IF (cont == 1) THEN
      !         get the next record
      CALL inwrec(infl, ktrec, id, record, new)
      !           new kind or record, or read error
      IF (id/="2" .OR. new > 1) cont = 2
   END IF
   !       if next record is a "2" record, go again
   IF (cont == 1) GOTO 100
   99004 FORMAT(2I5)

END SUBROUTINE inwhl2


SUBROUTINE inwhl3(infl, fe, id, record, new)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CIOWDM.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: infl
   INTEGER :: fe
   CHARACTER(1) :: id
   CHARACTER(80) :: record
   INTEGER :: new
   !
   ! Local variable declarations
   !
   INTEGER :: cont, ipty, j, jpt, kount
   REAL :: hold
   EXTERNAL inwrec
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Process watstore card image n-day high and/or low flow records
   !     to be written to a wdm time-series data set.  These records are
   !     expected to have a "3" in column 1.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INFL   - Fortran unit number of the input peak flow file
   !     FE     - Fortran unit number of file for debug output
   !     ID     - record identifier for input record
   !     RECORD - record from input file
   !     NEW    - indicator for processing
   !              1 - new station
   !              2 - end of file encountered

   !     + + + INCLUDES + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   cont = 1
   ipty = 0
   loop_1_1: DO
      !       read n-day values from record
      jpt = 25
      kount = 0
      DO j = 1, 8
         !         look at each field on record
         IF (record(jpt:jpt + 6) == "9999999") THEN
            !           no value, force missing to be included
            ipt = ipty + j
         ELSE IF (record(jpt:jpt + 6)/="       ") THEN
            !           found data in field, try to read it
            ipt = ipty + j
            READ(record(jpt:jpt + 6), 99001, err=10) hold

            !     + + + INPUT FORMATS + + +
            99001 FORMAT(f7.0)
            !             successful read, save it
            val(ipt) = hold
            GOTO 20
            !             error on read
            10 kount = kount + 1
         END IF
         20 jpt = jpt + 7
      END DO
      !         one or more errors on input record
      IF (kount/=0) kterr = kterr + 1
      !       get next record
      CALL inwrec(infl, ktrec, id, record, new)
      IF (id == "3") THEN
         !         more n-day values, advance pointer 8 years for this record
         ipty = ipty + 8
      ELSE
         !         not and n-day high/low record
         cont = 2
      END IF
      !       if still "3" record, continue processing
      IF (cont/=1) EXIT loop_1_1
   END DO loop_1_1

END SUBROUTINE inwhl3


SUBROUTINE inwrec(infl, ktrec, id, record, new)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: infl
   INTEGER, INTENT(INOUT) :: ktrec
   CHARACTER(1), INTENT(OUT) :: id
   CHARACTER(80), INTENT(INOUT) :: record
   INTEGER, INTENT(OUT) :: new
   !
   ! Local variable declarations
   !
   INTEGER :: again
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Reads an 80-character record from the input file INFL.
   !     Records containing an asteric (*) in the first position
   !     are treated as comments and skipped.  Records with a blank
   !     in the first position are skipped.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     INFL   - Fortran unit number of the input file
   !     KTREC  - number of records processed
   !     ID     - record identifier, first character of the input record
   !     RECORD - input record
   !     NEW    - processing status
   !              0 - new record returned
   !              2 - end of file reached
   !              3 - read error, processing discontinued

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + END SPECIFICATIONS + + +

   new = 0
   !       read next input record
   100 again = 0
   READ(infl, 99001, err=200, end=300) record

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(a80)
   !         record successfully read
   ktrec = ktrec + 1
   IF (record(1:1) == "*") THEN
      !           this is a comment, get another record
      again = 1
   ELSE IF (record(1:1) == " ") THEN
      !           unknown type, get another record
      again = 1
   ELSE IF (len(record) == 0) THEN
      !           blank record, get another record
      again = 1
   ELSE
      !           return this record
      id = record(1:1)
   END IF
   GOTO 400
   !         error reading record, give it up
   200 new = 3
   id = " "
   record(2:16) = "read error      "
   GOTO 400
   !         end of file
   300 new = 2
   id = " "
   record(2:16) = "end of file     "
   !       get another record if last one was comment
   400 IF (again == 1) GOTO 100

END SUBROUTINE inwrec


SUBROUTINE rdvalu(len, string, value, retc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: len
   CHARACTER(1), DIMENSION(len) :: string
   REAL, INTENT(OUT) :: value
   INTEGER, INTENT(OUT) :: retc
   !
   ! Local variable declarations
   !
   INTEGER :: errflg, lens
   REAL :: hold
   INTEGER, EXTERNAL :: lenstr
   EXTERNAL chdece
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Return a real value from a character string.  The data value may
   !     be right or left justified in the string or anywhere in the string.
   !     If no decimal is present, it is assumed to follow the last digit.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     LEN    - length of string containing number
   !     STRING - character strin containing real number
   !     VALUE  - real number found in character string,
   !              if RETC = -1, this value is not changed.
   !     RETC   - return code
   !               0 - value successfully read from string
   !              -1 - value not read from string

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     get actual length of character string, excluding trailing blanks
   lens = lenstr(len, string)

   !     convert character string to real
   CALL chdece(lens, string, hold, errflg)

   IF (errflg == 0) THEN
      !       value successfully read
      value = hold
      retc = 0
   ELSE
      !       problem with value
      retc = -1
   END IF

END SUBROUTINE rdvalu

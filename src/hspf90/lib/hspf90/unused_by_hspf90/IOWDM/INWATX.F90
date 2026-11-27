!

SUBROUTINE inwdvx(messfl, wdmfl, fe, infl, otfl, dsstat, dscfrm, dsninc, lpth, pthnam, dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: lpth
   INTEGER, INTENT(IN) :: messfl
   INTEGER, INTENT(IN) :: wdmfl
   INTEGER, INTENT(IN) :: fe
   INTEGER, INTENT(IN) :: infl
   INTEGER, INTENT(IN) :: otfl
   INTEGER, INTENT(IN) :: dsstat
   INTEGER, INTENT(IN) :: dscfrm
   INTEGER, INTENT(IN) :: dsninc
   CHARACTER(8), INTENT(IN), DIMENSION(lpth) :: pthnam
   INTEGER, INTENT(INOUT) :: dsn
   !
   ! Local variable declarations
   !
   INTEGER :: initfg, only1
   EXTERNAL inwdv1
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine reads standard WATSTORE card image daily values
   !     cards that include the station header information and outputs
   !     the information to a WDM file for each data set.

   !     + + + KEYWORDS + + +
   !     WDM file, message file, interactive

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMFL  - Fortran unit number of WDM file
   !     FE     - Fortran unit number for debug output (0 if none)
   !     INFL   - Fortran unit number of daily values file
   !     OTFL   - Fortran unit number for summary output
   !              0 -no summary output file
   !     DSSTAT - data set status
   !              1 - new
   !              2 - find
   !              3 - existing
   !     DSCFRM - confirm data set numbers, space, and attributes
   !              1 - none
   !              2 - first
   !              3 - all
   !     DSNINC - increment for new data sets
   !     DSN    - data-set number

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   only1 = 0
   initfg = 1
   !     process as many data sets as are in watstore file
   CALL inwdv1(messfl, wdmfl, fe, infl, otfl, dsstat, dscfrm, dsninc, lpth, pthnam, only1, initfg, &
         & dsn)

END SUBROUTINE inwdvx


SUBROUTINE inwdv1(messfl, wdmfl, fe, infl, otfl, dsstat, dscfrm, dsninc, lpth, pthnam, only1, &
      & initfg, dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CIOWDM.INC'
   INCLUDE 'CATRIB.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: lpth
   INTEGER :: messfl
   INTEGER :: wdmfl
   INTEGER :: fe
   INTEGER :: infl
   INTEGER :: otfl
   INTEGER :: dsstat
   INTEGER, INTENT(IN) :: dscfrm
   INTEGER :: dsninc
   CHARACTER(8), DIMENSION(lpth) :: pthnam
   INTEGER, INTENT(IN) :: only1
   INTEGER, INTENT(IN) :: initfg
   INTEGER, INTENT(INOUT) :: dsn
   !
   ! Local variable declarations
   !
   INTEGER :: cfrm, flagst, izip, len, new, retc
   INTEGER, SAVE :: dstype
   CHARACTER(1) :: id
   CHARACTER(10) :: parmst
   CHARACTER(80) :: record
   CHARACTER(15) :: sta
   EXTERNAL cvwtat, indsop, initax, inrdst, insvts, inwat2, inwat3, inwatz, inwhdr, inwrec, &
         & inwsta, zipi, zipr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine reads standard WATSTORE card image daily values
   !     cards that include the station header information and outputs
   !     the information to a WDM file.  Contains flag to specify if
   !     only one data set should be processed at a time.

   !     + + + KEYWORDS + + +
   !     WDM file, message file, interactive

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMFL  - Fortran unit number of WDM file
   !     FE     - Fortran unit number for debug output (0 if none)
   !     INFL   - Fortran unit number of daily values file
   !     OTFL   - Fortran unit number for summary output
   !              0 -no summary output file
   !     DSSTAT - data set status
   !              1 - new
   !              2 - find
   !              3 - existing
   !     DSCFRM - confirm data set numbers, space, and attributes
   !              1 - none
   !              2 - first
   !              3 - all
   !     DSNINC - increment for new data sets
   !     DSN    - data-set number
   !     ONLY1  - 1 - process only 1 data set at a time
   !              0 - process all available data sets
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

   !     + + + DATA INITIALIZATION + + +
   DATA dstype/1/

   !     + + + debug formats + + +
   !3000 format ( '  back from   ktrec   new   sta              other',
   !    $       /,' -----------  -----   ---   ---------------  --------')
   !3001 format ( ' <-- inwrec:', i7, i5, 21x, 'rec = ', a80 )
   !3002 format ( ' <-- inwsta:', 15x, a15, 3x,
   !    $                         'acval = ', 16a1,
   !    $                         'aival =', I10 )
   !3003 format ( ' <-- inwhdr:', i7, i5, 3x, a15, 3x, 'rec =', a80 )
   !3004 format ( ' <-- inwat2:', i7, i5, 3x, a15, 3x, 'rec =', a80 )
   !3005 format ( ' --> 3 loop:', i7, i5, 3x, a15, 3x, 'rec =', a80 )
   !3006 format ( ' <-- inrdst:', i7, i5, 3x, a15, 3x, 'rec =', a80 )
   !3007 format ( ' <-- inwat3:', i7, i5, 3x, a15, 3x, 'rec =', a80,
   !    $       /,'            ', 32x, 'ipt =', i5 )
   !3008 format ( ' <-- indsop:', i7, i5, 3x, a15, 3x, 'rec =', a80 )
   !3009 format ( ' <-- insvts:', i7, i5, 3x, a15, 3x, 'retc =', i5 )
   !3010 format ( ' end of 100:', i7, i5, 3x, a15, 3x, 'rec =', a80 )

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
   flagst = 1
   cfrm = dscfrm
   dsn = dsn - dsninc
   izip = 0
   len = 18
   CALL zipi(len, izip, dates)

   !     initialize identifiers
   parmst = "          "
   sta = "               "
   id = " "

   !     write (fe,3000)
   !       process next record
   !         record is empty or invalid, get a new record
   !         write (fe,3001) ktrec, new, record
   100 IF (id == " ") CALL inwrec(infl, ktrec, id, record, new)
   !         agency record
   IF (id == "z") CALL inwatz(infl, fe, ktrec, id, record, acval(85), new)
   IF (sta/=record(2:16)) THEN
      !         new station
      IF (only1 == 0 .OR. sta == "               ") THEN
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
      !        write (fe,3002) sta, (acval(i),i=1,16), aival(13)
   END IF
   !       process record according to type
   IF (id == "z" .OR. (sta == record(2:16) .AND. (id == "h" .OR. id == "y" .OR. id == "n"))) THEN
      !         same station record, same station
      CALL inwhdr(infl, fe, sta, ktrec, id, record, new)
      !         write (fe,3003) ktrec, new, sta, record
   ELSE IF (id == "2" .AND. record(2:16) == sta) THEN
      !         parameter/statistics record, same station
      CALL inwat2(infl, fe, ktrec, id, record, sta, parmst, new, aival(14))
      !         write (fe,3004) ktrec, new, sta, record
      CALL cvwtat(messfl, aival(14), acval(17))
   ELSE IF (id == "3" .AND. record(2:16) == sta) THEN
      !         daily values record, same station
      !         write (fe,3005) ktrec, new, sta, record
      IF (new == 1) THEN
         !           this is a new time series, get base year from record
         READ(record(17:20), 99001) aival(6)

         !     + + + INPUT FORMATS + + +
         99001 FORMAT(i4)
         !           get the data set number
         dsn = dsn + dsninc
         CALL indsop(messfl, wdmfl, fe, otfl, lpth, pthnam, dstype, dsstat, cfrm, dsninc, dsn, &
               & retc)
         !           write (fe,3008) ktrec, new, sta, record
         !             confirm only the first time series
         IF (cfrm == 2) cfrm = 1
         !           fill time-series array with missing value
         ipt = mxval
         CALL zipr(ipt, arval(1), val)
         ipt = 0
         new = 0
         !           set status flag to new
         flagst = 1
      END IF
      loop_1_1: DO
         !           process the daily values records
         !             do interactive routine
         IF (intfg == 1) CALL inrdst(messfl, lpth, pthnam, flagst, sta, dsn)
         !           write (fe,3006)  ktrec, new, sta, record
         flagst = 2
         CALL inwat3(infl, fe, id, record, sta, new)
         !           write (fe,3007)  ktrec, new, sta, record, ipt
         IF (ipt > 0) THEN
            !             save the daily values to the wdm
            CALL insvts(wdmfl, dsn, retc)
            !             write (fe,3009) ktrec, new, sta, retc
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
   !       write (fe,3010) ktrec, new, sta, record
   !       continue processing if end of file not reached
   IF (new/=2) GOTO 100

END SUBROUTINE inwdv1


SUBROUTINE inwuvx(messfl, wdmfl, fe, infl, otfl, dsstat, dscfrm, dsninc, lpth, pthnam, dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CIOWDM.INC'
   INCLUDE 'CATRIB.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: lpth
   INTEGER :: messfl
   INTEGER :: wdmfl
   INTEGER :: fe
   INTEGER :: infl
   INTEGER :: otfl
   INTEGER :: dsstat
   INTEGER, INTENT(IN) :: dscfrm
   INTEGER :: dsninc
   CHARACTER(8), DIMENSION(lpth) :: pthnam
   INTEGER, INTENT(INOUT) :: dsn
   !
   ! Local variable declarations
   !
   INTEGER :: cfrm, flagst, izip, len, new, retc, rpd
   INTEGER, SAVE :: dstype
   CHARACTER(1) :: id
   CHARACTER(10) :: parmst
   CHARACTER(80) :: record
   CHARACTER(15) :: sta
   EXTERNAL cvwtat, indsop, initax, inrdst, insvts, inwat2, inwatb, inwatz, inwhdr, inwrec, &
         & inwsta, zipi, zipr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine reads standard WATSTORE card image unit values
   !     cards that include the station header information and outputs
   !     the information to a WDM file.

   !     + + + KEYWORDS + + +
   !     WDM file, message file, interactive

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMFL  - Fortran unit number of WDM file
   !     FE     - Fortran unit number for debug output (0 if none)
   !     INFL   - Fortran unit number of unit values file
   !     OTFL   - Fortran unit number for summary output
   !              0 -no summary output file
   !     DSSTAT - data set status
   !              1 - new
   !              2 - find
   !              3 - existing
   !     DSCFRM - confirm data set numbers, space, and attributes
   !              1 - none
   !              2 - first
   !              3 - all
   !     DSNINC - increment for new data sets
   !     DSN    - data-set number

   !     + + + COMMONS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     NEW    - flag indicating record processing status
   !              0 - continuing processing the same time series
   !              1 - starting to process a new time series
   !              2 - processing last input record
   !     ID     - identifier for type of input record
   !              Z - station header, agency record
   !              H - station header, location record
   !              N - station header, station name record
   !              Y - station header, base discharge record
   !              2 - unit values parameter and statistics record
   !              3 - unit values data record

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATION + + +
   DATA dstype/1/

   !     + + + END SPECIFICATIONS + + +

   !     set wdput arguments
   tsstep = 15
   tunits = 2
   dtovwr = 0
   qflag = 0

   !     initialize counters, pointers, and dates
   kterr = 0
   ktrec = 0
   ipt = 0
   new = 0
   flagst = 1
   cfrm = dscfrm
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
      CALL initax
      parmst = "          "
      new = 1
      sta = record(2:16)
      CALL inwsta(sta, acval(1), aival(13))
   END IF
   !       process record according to type
   IF (id == "z" .OR. (sta == record(2:16) .AND. (id == "h" .OR. id == "y" .OR. id == "n"))) THEN
      !         station header record, same station
      CALL inwhdr(infl, fe, sta, ktrec, id, record, new)
   ELSE IF (id == "2" .AND. record(2:16) == sta) THEN
      !         parameter/statistics record
      CALL inwat2(infl, fe, ktrec, id, record, sta, parmst, new, aival(14))
      CALL cvwtat(messfl, aival(14), acval(17))
   ELSE IF (id == "b" .AND. record(2:16) == sta) THEN
      !         unit values record, same station
      IF (new == 1) THEN
         !           this is a new time series, get base year from record
         READ(record(17:20), 99001) aival(6)

         !     + + + INPUT FORMATS + + +
         99001 FORMAT(i4)
         !           get time step from record
         READ(record(31:35), 99002) rpd
         99002 FORMAT(i5)
         IF (rpd > 0 .AND. rpd <= 1440) THEN
            !             valid readings per day
            aival(7) = 1440 / rpd
         ELSE
            !             readings per day not valid
            aival(7) = 0
         END IF
         !           get the data set number
         dsn = dsn + dsninc
         CALL indsop(messfl, wdmfl, fe, otfl, lpth, pthnam, dstype, dsstat, cfrm, dsninc, dsn, &
               & retc)
         !             confirm only the first time series
         IF (cfrm == 2) cfrm = 1
         !           fill time-series array with missing value
         ipt = mxval
         CALL zipr(ipt, arval(1), val)
         ipt = 0
         new = 0
         flagst = 1
      END IF
      loop_1_1: DO
         !           process the unit values records
         !             do interactive routine
         IF (intfg == 1) CALL inrdst(messfl, lpth, pthnam, flagst, sta, dsn)
         flagst = 2
         CALL inwatb(infl, fe, id, record, sta, new)
         IF (ipt > 0) THEN
            !             save unit values to the wdm file
            CALL insvts(wdmfl, dsn, retc)
            CALL zipr(ipt, arval(1), val)
            ipt = 0
            dates(1, 1) = 0
         END IF
         !           continue reading daily values if same station
         IF (id/="b" .OR. record(2:16)/=sta) EXIT loop_1_1
      END DO loop_1_1
   ELSE IF (new/=2) THEN
      !         invalid or bad record (not end of file)
      kterr = kterr + 1
      WRITE(fe, 99003) ktrec, kterr, record(1:40), record(41:80)

      !     + + + OUTPUT FORMATS + + +
      99003 FORMAT(/, " Warning:  unexpected or invalid record at", i6, ", kount is", i6, &
            " (inwuvx)", &
            & /, "          ", a40, /, "          ", a40)
      id = " "
   END IF
   !       continue processing if end of file not reached
   IF (new/=2) GOTO 100

END SUBROUTINE inwuvx


SUBROUTINE inwbcx(messfl, wdmfl, fe, infl, otfl, dsstat, dscfrm, dstype, dsninc, lpth, pthnam, &
      & abndx, abname, dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CATRIB.INC'
   INCLUDE 'CIOWDM.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: lpth
   INTEGER :: messfl
   INTEGER :: wdmfl
   INTEGER :: fe
   INTEGER :: infl
   INTEGER :: otfl
   INTEGER :: dsstat
   INTEGER, INTENT(IN) :: dscfrm
   INTEGER :: dstype
   INTEGER :: dsninc
   CHARACTER(8), DIMENSION(lpth) :: pthnam
   INTEGER, DIMENSION(200) :: abndx
   CHARACTER(1), DIMENSION(6, 200) :: abname
   INTEGER, INTENT(INOUT) :: dsn
   !
   ! Local variable declarations
   !
   REAL, DIMENSION(200) :: abval
   INTEGER :: cfrm, flagst, kndx, len, new, old, retc
   CHARACTER(1) :: id
   INTEGER, DIMENSION(200) :: index
   CHARACTER(80) :: record
   CHARACTER(15) :: sta
   EXTERNAL inbca, indsop, inrdst, inwat1, inwatc, inwrec, zipi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine reads standard WATSTORE basin characteristics
   !     card image records and outputs the information to a WDM file.

   !     + + + KEYWORDS + + +
   !     WDM file, message file, interactive

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMFL  - Fortran unit number of WDM file
   !     FE     - Fortran unit number for debug output (0 if none)
   !     INFL   - Fortran unit number of unit values file
   !     OTFL   - Fortran unit number for summary output
   !              0 -no summary output file
   !     DSSTAT - data set status
   !              1 - new
   !              2 - find
   !              3 - existing
   !     DSCFRM - confirm data set numbers, space, and attributes
   !              1 - none
   !              2 - first
   !              3 - all
   !     DSTYPE - type of data set
   !              1 - time series
   !              2 = table
   !     DSNINC - increment for new data sets
   !     DSN    - data-set number

   !     + + + COMMONS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     NEW    - flag indicating record processing status
   !              0 - continuing processing the same time series
   !              1 - starting to process a new time series
   !              2 - processing last input record
   !     OLD    - flag indicating data from a previous stations
   !              0 - time-series array is empty
   !              1 - time-series array contains data
   !              2 - time-series array is full
   !     ID     - identifier for type of input record
   !              Z - station header, agency record
   !              H - station header, location record
   !              N - station header, station name record
   !              Y - station header, base discharge record
   !              2 - unit values parameter and statistics record
   !              3 - unit values data record

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     initialize counters, pointers, and dates
   kterr = 0
   ktrec = 0
   kndx = 0
   len = 200
   CALL zipi(len, kndx, index)
   old = 0
   new = 0
   flagst = 1
   cfrm = dscfrm
   dsn = dsn - dsninc

   !     initialize identifiers
   sta = "               "
   id = " "
   loop_1_1: DO

      !       process next record
      !         record is empty or invalid, get a new record
      IF (id == " ") CALL inwrec(infl, ktrec, id, record, new)

      IF (record(2:16) == sta) THEN
         !         expected station,  process record according to type
         IF (id == "0" .OR. id == "1") THEN
            !           station identifier
            CALL inwat1(infl, fe, ktrec, id, record, sta, new, aival, acval)
         ELSE IF (id == "2") THEN
            !           basin characteristics record
            CALL inwatc(infl, fe, ktrec, id, record, sta, new, abval, index, kndx)
         ELSE
            !           invalid or bad record (not end of file)
            kterr = kterr + 1
            id = " "
            WRITE(fe, 99001) ktrec, kterr, record(1:40), record(41:80)

            !     + + + OUTPUT FORMATS + + +
            99001 FORMAT(/, " Warning:  unexpected or invalid record at", i6, ", kount is", i6, &
                  &" (inwbcx)", /, "          ", a40, /, "          ", a40)
         END IF
      END IF

      IF (record(2:16)/=sta .AND. old == 1) THEN
         !         get dsn to save data to
         ! Note:  there may be a problem with an invalid record
         dsn = dsn + dsninc
         CALL indsop(messfl, wdmfl, fe, otfl, lpth, pthnam, dstype, dsstat, cfrm, dsninc, dsn, &
               & retc)
         !           do interactive routine to print status message
         IF (intfg == 1) CALL inrdst(messfl, lpth, pthnam, flagst, sta, dsn)
         !         add the basin characteristics attributes
         CALL inbca(messfl, wdmfl, fe, dsn, abval, kndx, index, abndx, abname, retc)
         !         update sta
         sta = record(2:16)
         !         zero out attribute indexes and counter
         kndx = 0
         len = 200
         CALL zipi(len, kndx, index)
         !           confirm only the first time series
         IF (cfrm == 2) cfrm = 1
      ELSE
         !         first time thru, initialize STA
         sta = record(2:16)
         old = 1
      END IF
      !       continue processing if end of file not reached
      IF (new == 2) EXIT loop_1_1
   END DO loop_1_1

END SUBROUTINE inwbcx


SUBROUTINE inwpkx(messfl, wdmfl, fe, infl, otfl, lpth, pthnam, dsstat, dscfrm, dstype, calnd, &
      & dsninc, dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CIOWDM.INC'
   INCLUDE 'CIOWTB.INC'
   INCLUDE 'CATRIB.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: lpth
   INTEGER :: messfl
   INTEGER :: wdmfl
   INTEGER :: fe
   INTEGER :: infl
   INTEGER :: otfl
   CHARACTER(8), DIMENSION(lpth) :: pthnam
   INTEGER :: dsstat
   INTEGER, INTENT(IN) :: dscfrm
   INTEGER :: dstype
   INTEGER, DIMENSION(2) :: calnd
   INTEGER :: dsninc
   INTEGER, INTENT(INOUT) :: dsn
   !
   ! Local variable declarations
   !
   INTEGER :: cfrm, flagst, indx, izip, len, mxcol, mxrow, new, retc, year
   CHARACTER(1) :: id
   CHARACTER(6) :: name
   CHARACTER(80) :: record
   CHARACTER(15) :: sta
   CHARACTER(1), DIMENSION(4) :: svtype
   REAL, DIMENSION(mxcl, mxpk) :: trbuff
   EXTERNAL chrchr, indsop, initax, inrdst, insvtb, insvts, intbbf, inwatz, inwhdr, inwrec, &
         & inwsta, inwtp1, inwtp2, wdbsai, zipi, zipr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine reads standard WATSTORE card image peak values
   !     cards that include the station header information and outputs
   !     the information to a WDM file.

   !     + + + KEYWORDS + + +
   !     WDM file, message file, interactive

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMFL  - Fortran unit number of WDM file
   !     FE     - Fortran unit number for debug output (0 if none)
   !     INFL   - Fortran unit number of daily values file
   !     OTFL   - Fortran unit number for summary output
   !              0 -no summary output file
   !     LPTH   -
   !     PTHNAM -
   !     DSSTAT - status of data set
   !              1 - new
   !              2 - existing, to be supplied
   !              3 - find
   !     DSCFRM - confirm data set numbers, space, and attributes
   !              1 - none
   !              2 - first
   !              3 - all
   !     DSTYPE - type of data set
   !              1 - time
   !              2 - table
   !     CALND  - calender months for year or season
   !              (1) - beginning month (1-Jan,...12-Dec)
   !              (2) - ending month (1-Jan,...12-Dec)
   !     DSNINC - increment for new data sets
   !     DSN    - data-set number

   !     + + + COMMONS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     NEW    - flag indicating record processing status
   !              0 - continuing processing the same time series
   !              1 - starting to process a new time series
   !              2 - processing last input record
   !     ID     - identifier for type of input record
   !              Z - station header, agency record
   !              H - station header, location record
   !              N - station header, station name record
   !              Y - station header, base discharge record
   !              2 - daily values parameter and statistics record
   !              3 - daily values data record

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     initialize counters, pointers, and flags
   kterr = 0
   ktrec = 0
   ipt = 0
   new = 0
   flagst = 1
   cfrm = dscfrm
   dsn = dsn - dsninc
   izip = 0
   !     default tstype to PEAK
   acval(17) = "P"
   acval(18) = "E"
   acval(19) = "A"
   acval(20) = "K"
   len = 4
   CALL chrchr(len, acval(17), svtype)
   IF (dstype == 1) THEN
      !       time-series data set, set related values
      len = 18
      CALL zipi(len, izip, dates)
      dates(1, 1) = 0
      dates(2, 1) = 1
      dates(3, 1) = 1
      dates(4, 1) = 0
      dates(5, 1) = 0
      dates(6, 1) = 0
      !       set wdput arguments
      tsstep = 1
      tunits = 6
      dtovwr = 0
      qflag = -1
   ELSE
      !       table data set, set related values
      mxcol = mxcl
      mxrow = mxpk
   END IF

   !     initialize identifiers
   sta = "               "
   id = " "
   loop_1_1: DO

      !       process next record
      !         record is empty or invalid, get a new record
      IF (id == " ") CALL inwrec(infl, ktrec, id, record, new)
      !         agency record
      IF (id == "z") CALL inwatz(infl, fe, ktrec, id, record, acval(85), new)
      IF (sta/=record(2:16)) THEN
         !         new station
         CALL initax
         len = 4
         CALL chrchr(len, svtype, acval(17))
         new = 1
         sta = record(2:16)
         CALL inwsta(sta, acval(1), aival(13))
      END IF
      IF (sta == record(2:16) .AND. (id == "h" .OR. id == "y" .OR. id == "n")) THEN
         !         station header record, same station
         CALL inwhdr(infl, fe, sta, ktrec, id, record, new)
      ELSE IF (id == "3" .OR. id == "4") THEN
         !         peak flow record, same station, get base year from record
         READ(record(17:20), 99001) year

         !     + + + INPUT FORMATS + + +
         99001 FORMAT(i4)
         aival(6) = ((year - 1) / 100) * 100
         !         get the data set number
         dsn = dsn + dsninc
         CALL indsop(messfl, wdmfl, fe, otfl, lpth, pthnam, dstype, dsstat, cfrm, dsninc, dsn, &
               & retc)
         !         save tstype
         len = 4
         CALL chrchr(len, acval(17), svtype)
         !           confirm only the first time series
         IF (cfrm == 2) cfrm = 1
         !           do interactive routine to print status message
         IF (intfg == 1) CALL inrdst(messfl, lpth, pthnam, flagst, sta, dsn)
         IF (dstype == 1) THEN
            !           time series, save calendar as attributes
            len = 1
            indx = 256
            name = "SEASBG"
            CALL wdbsai(wdmfl, dsn, messfl, indx, len, calnd(1), retc)
            IF (retc == 0) THEN
               WRITE(fe, 99003) name, calnd(1)
            ELSE
               WRITE(fe, 99004) name, retc, calnd(1)
            END IF
            indx = 257
            name = "SEASND"
            CALL wdbsai(wdmfl, dsn, messfl, indx, len, calnd(2), retc)
            IF (retc == 0) THEN
               WRITE(fe, 99003) name, calnd(2)
            ELSE
               WRITE(fe, 99004) name, retc, calnd(2)
            END IF
            !           fill array with missing value
            ipt = mxval
            CALL zipr(ipt, arval(1), val)
            CALL zipi(ipt, izip, valq)
            ipt = 0
            new = 0
            CALL inwtp1(infl, fe, calnd, id, record, sta, new)
            IF (ipt > 0) THEN
               !             save the peak flows
               CALL insvts(wdmfl, dsn, retc)
               ipt = 0
               dates(1, 1) = 0
            END IF
         ELSE IF (dstype == 2) THEN
            !           table data set
            npt = 0
            new = 0
            CALL inwtp2(infl, fe, ktrec, id, record, sta, new)
            IF (npt > 0) THEN
               !             move data into table buffer
               CALL intbbf(mxcol, mxrow, trbuff, retc)
               !             write table to dsn
               CALL insvtb(messfl, wdmfl, dsn, mxcol, mxrow, trbuff, retc)
            END IF
         END IF
      ELSE IF (new/=2) THEN
         !         invalid or bad record
         kterr = kterr + 1
         id = " "
         WRITE(fe, 99002) ktrec, kterr, record(1:40), record(41:80)

         !     + + + OUTPUT FORMATS + + +
         99002 FORMAT(/, " Warning:  unexpected or invalid record at", i6, ", kount is", i6, &
               &" (inwpkx)", /, "          ", a40, /, "          ", a40)
      END IF
      !       continue processing if end of file not reached
      IF (new == 2) EXIT loop_1_1
   END DO loop_1_1
   99003 FORMAT(2X, "              ", a6, 2X, i10)
   99004 FORMAT(2X, "    --->      ", a6, 2X, "return code = ", i3, ",  value =", i10)

END SUBROUTINE inwpkx


SUBROUTINE intbbf(mxcol, mxrow, trbuff, retc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CIOWTB.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: mxcol
   INTEGER, INTENT(IN) :: mxrow
   REAL, DIMENSION(mxcol, mxrow) :: trbuff
   INTEGER, INTENT(OUT) :: retc
   !
   ! Local variable declarations
   !
   INTEGER :: index, lenth, nindex
   EXTERNAL wtbcdc, wtbcdi, wtbcdr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Puts the peak flow values arrays into the table buffer.

   !     + + + LOCAL VARIABLES + + +

   !     + + + COMMONS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   retc = 0
   IF (npt > mxrow) THEN
      !       too many rows
      retc = -1
   ELSE
      !       put the data in the buffer
      nindex = 14
      !       put year in buffer
      index = 1
      CALL wtbcdi(npt, nindex, index, pkyr, trbuff)

      !       put month in buffer
      index = 2
      CALL wtbcdi(npt, nindex, index, pkmo, trbuff)

      !       put day in buffer
      index = 3
      CALL wtbcdi(npt, nindex, index, pkdy, trbuff)

      !       put peak in buffer
      index = 4
      CALL wtbcdr(npt, nindex, index, pk, trbuff)

      !       put peak qualification codes in buffer
      index = 5
      lenth = 12
      CALL wtbcdc(npt, nindex, index, lenth, pkq, trbuff)

      !       put associated gage height in buffer
      index = 8
      CALL wtbcdr(npt, nindex, index, pkg, trbuff)

      !       put associated gage height qualification codes in buffer
      index = 9
      lenth = 4
      CALL wtbcdc(npt, nindex, index, lenth, pkgq, trbuff)

      !       put highest peak since year in buffer
      index = 10
      CALL wtbcdi(npt, nindex, index, pkhi, trbuff)

      !       put month of highest gage height IN buffer
      index = 11
      CALL wtbcdi(npt, nindex, index, ggmo, trbuff)

      !       put day of highest gage height in buffer
      index = 12
      CALL wtbcdi(npt, nindex, index, ggdy, trbuff)

      !       put highest gage height in buffer
      index = 13
      CALL wtbcdr(npt, nindex, index, gg, trbuff)

      !       put highest gage height qualifications codes in buffer
      index = 14
      lenth = 4
      CALL wtbcdc(npt, nindex, index, lenth, ggq, trbuff)
   END IF

END SUBROUTINE intbbf


SUBROUTINE inwhlx(messfl, wdmfl, fe, infl, otfl, dsstat, dscfrm, dsninc, lpth, pthnam, dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CIOWDM.INC'
   INCLUDE 'DIOWDM.INC'
   INCLUDE 'CATRIB.INC'
   INCLUDE 'DATRIB.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: lpth
   INTEGER :: messfl
   INTEGER :: wdmfl
   INTEGER :: fe
   INTEGER :: infl
   INTEGER :: otfl
   INTEGER :: dsstat
   INTEGER, INTENT(IN) :: dscfrm
   INTEGER, DIMENSION(2) :: dsninc
   CHARACTER(8), DIMENSION(lpth) :: pthnam
   INTEGER, INTENT(INOUT) :: dsn
   !
   ! Local variable declarations
   !
   INTEGER :: cfrm, dscpy, dsnew, dsnt, flag, flagst, izip, len, mxd, new, retc, year
   INTEGER, SAVE :: dstype
   CHARACTER(1) :: id
   CHARACTER(37) :: loc
   CHARACTER(5) :: ndys
   CHARACTER(80) :: record
   CHARACTER(4) :: sesn
   EXTERNAL indsop, inrdst, insvts, inwhl2, inwhl3, inwrec, zipi, zipr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine reads standard WATSTORE card image n-day high
   !     and/or low flow values records and outputs the information
   !     to a WDM file.

   !     + + + KEYWORDS + + +
   !     WDM file, message file, interactive

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMFL  - Fortran unit number of WDM file
   !     FE     - Fortran unit number for debug output (0 if none)
   !     INFL   - Fortran unit number of daily values file
   !     OTFL   - Fortran unit number for summary output
   !              0 -no summary output file
   !     DSSTAT - data set status
   !              1 - new
   !              2 - find
   !              3 - enter
   !     DSCFRM - confirm data set numbers, space, and attributes
   !              1 - none
   !              2 - first dsn
   !              3 - each station
   !              3 - all data sets
   !     DSNINC - increment for new data sets
   !              (1) - increment between n-day for same station
   !              (2) - increment between different stations
   !     DSN    - data-set number

   !     + + + COMMONS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     FLAGST - 1 - new station
   !              2 - continue with same station

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATION + + +
   DATA dstype/1/

   !     + + + END SPECIFICATIONS + + +

   !     initialize counters, pointers, and flags
   kterr = 0
   ktrec = 0
   ipt = 0
   new = 0
   mxd = 200
   cfrm = dscfrm
   dscpy = 4
   flagst = 1
   dsnew = 2
   dsnt = dsn
   tsstep = 1
   tunits = 6
   dtovwr = 0
   qflag = 0
   len = 18
   izip = 0
   CALL zipi(len, izip, dates)
   dates(2, 1) = 1
   dates(3, 1) = 1

   !     initialize identifiers
   id = " "
   sesn = "    "
   ndys = "     "
   loc = "                                     "
   loop_1_1: DO

      !       process next record
      !         record is empty or invalid, get a new record
      IF (id == " ") CALL inwrec(infl, ktrec, id, record, new)

      IF (id == "2") THEN
         !         station identifier record
         CALL inwhl2(infl, fe, ktrec, id, record, sesn, ndys, loc, year, flag, new)
         IF (flag == 1) THEN
            !           processing same station but new n-day, copy attributes
            CALL indsop(messfl, wdmfl, fe, otfl, lpth, pthnam, dstype, dscpy, cfrm, dsninc(1), &
                  & dsn, retc)
         ELSE IF (flag == 2) THEN
            !           new station or location, find attributes
            IF (dscfrm >= 3) THEN
               !             confirm each station or each data set
               cfrm = dscfrm
               flagst = 1
            END IF
            CALL indsop(messfl, wdmfl, fe, otfl, lpth, pthnam, dstype, dsnew, cfrm, dsninc(2), &
                  & dsnt, retc)
            !             confirm no, first, or each station
            IF (dscfrm <= 3) cfrm = 1
            dsn = dsnt
            dsnt = dsnt + dsninc(2)
         END IF
      END IF
      IF (id == "3") THEN
         !         n-day record, print station
         !           do interactive routine to print station
         IF (intfg == 1) CALL inrdst(messfl, lpth, pthnam, flagst, loc(1:15), dsn)
         flagst = 2
         CALL zipr(mxd, arval(1), val)
         ipt = 0
         dates(1, 1) = year
         CALL inwhl3(infl, fe, id, record, new)
         !         save n-day to data set
         CALL insvts(wdmfl, dsn, retc)
      END IF
      IF (id/="2" .AND. id/="3" .AND. id/=" ") THEN
         !         invalid record
         kterr = kterr + 1
         id = " "
         WRITE(fe, 99001) ktrec, kterr, record(1:40), record(41:80)

         !     + + + OUTPUT FORMATS + + +
         99001 FORMAT(/, " Warning:  unexpected or invalid record at", i6, ", kount is", i6, &
               &" (inhlvx)", /, "          ", a40, /, "          ", a40)
      END IF
      !       continue processing input if not done
      IF (new >= 2) EXIT loop_1_1
   END DO loop_1_1

END SUBROUTINE inwhlx

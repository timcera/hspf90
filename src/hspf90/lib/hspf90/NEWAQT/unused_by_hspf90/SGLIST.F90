!

SUBROUTINE sglist(Messfl, Wdmsfl, Pthnam, Numdsn, Dsn, Cscenm, Clocnm, Cconnm)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSLST.INC'
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MXNHDR = 3
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Numdsn
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   CHARACTER(8), INTENT(IN), DIMENSION(1) :: Pthnam
   INTEGER, INTENT(IN), DIMENSION(Numdsn) :: Dsn
   CHARACTER(8), INTENT(IN), DIMENSION(Numdsn) :: Cscenm
   CHARACTER(8), INTENT(IN), DIMENSION(Numdsn) :: Clocnm
   CHARACTER(8), INTENT(IN), DIMENSION(Numdsn) :: Cconnm
   !
   ! Local variable declarations
   !
   INTEGER :: act, cnmdsn, dsnerr, dtran, i, i0, i1, lnmdsn, numhdr, resp, sclu, sgrp
   CHARACTER(8) :: cdsid
   CHARACTER(1), DIMENSION(250, MXNHDR) :: headr
   INTEGER, DIMENSION(2) :: sedate, ssdate
   CHARACTER(1), DIMENSION(78) :: title
   CHARACTER(8), DIMENSION(1) :: tpthnm
   EXTERNAL dtact, dtget, qfclos, qresp, sgdate, sglhdr, tslign, tslini, tslors, tslout, tslsum, &
         & zipi, zstcma, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     List information on up to 30 timeseries from a WDM file.
   !     The user is asked to specify formats and the optional sums
   !     to be output.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMSFL - Fortran unit number of WDM file
   !     PTHNAM - character string of path of options selected to get here
   !     NUMDSN - number of data sets in buffer
   !     DSN    - array of data-set numbers in buffer
   !     CSCENM - Scenario name assoc with data in dataset
   !     CLOCNM - Location name assoc with data in dataset
   !     CCONNM - Constituent name assoc with data in dataset

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   sclu = 40
   i0 = 0
   i1 = 1

   !     init listing parameters, check number of data sets
   CALL tslini(Messfl, sclu, Numdsn, cnmdsn, dsnerr)
   IF (dsnerr == 0) THEN
      !       set default time parameters based on selected data sets
      CALL dtact(i)
      CALL dtget(i, act, cdsid, SDate, EDate, ssdate, sedate, TUnits, TStep, dtran)
   END IF

   !       do main list menu
   100 IF (dsnerr == 0) THEN
      !         ok to do menu
      CALL zwnsop(i1, Pthnam)
      sgrp = 1
      CALL qresp(Messfl, sclu, sgrp, resp)
   END IF

   !       allow 'Prev' command
   i = 4
   CALL zstcma(i, i1)

   SELECT CASE (resp)
   CASE (1)
   CASE (2)

      !         get output options
      lnmdsn = cnmdsn
      CALL tslout(Messfl, sclu, Pthnam, Numdsn, cnmdsn)
      IF (cnmdsn/=lnmdsn) THEN
         !           different data sets, set default time parameters for them
         CALL dtact(i)
         CALL dtget(i, act, cdsid, SDate, EDate, ssdate, sedate, TUnits, TStep, dtran)
      END IF
      GOTO 200
   CASE (3)

      !         get summary options
      CALL tslsum(Messfl, sclu, Pthnam)
      GOTO 200
   CASE (4)

      !         List/Screen timeseries parameters
      CALL tslors(Messfl, sclu, Pthnam)
      GOTO 200
   CASE (5)

      !         generate the listing
      CALL zipi(MAXD, dtran, TRans)
      !         get the headers for the listing
      CALL sglhdr(cnmdsn, Dsn, MXNHDR, dtran, Cscenm, Clocnm, Cconnm, title, headr, numhdr)
      CALL tslign(Messfl, sclu, Pthnam, Wdmsfl, cnmdsn, Dsn, title, numhdr, headr)

      !         return to timeseries menu
      GOTO 200
   CASE (6)
      GOTO 200
   END SELECT

   !         time parameters
   sclu = 64
   tpthnm(1) = "AOL"
   CALL sgdate(Messfl, sclu, tpthnm)
   CALL dtact(i)
   CALL dtget(i, act, cdsid, SDate, EDate, ssdate, sedate, TUnits, TStep, dtran)
   sclu = 40

   !       turn off 'Prev' command
   200 i = 4
   CALL zstcma(i, i0)

   IF (resp/=6) GOTO 100

   IF (TOrf == 2) CALL qfclos(FUnit, i0)

END SUBROUTINE sglist


SUBROUTINE sglhdr(Numdsn, Dsn, Mxnhdr, Dtran, Cscenm, Clocnm, Cconnm, Title, Headr, Numhdr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSLST.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Numdsn
   INTEGER, INTENT(IN) :: Mxnhdr
   INTEGER, DIMENSION(Numdsn) :: Dsn
   INTEGER, INTENT(IN) :: Dtran
   CHARACTER(8), DIMENSION(Numdsn) :: Cscenm
   CHARACTER(8), DIMENSION(Numdsn) :: Clocnm
   CHARACTER(8), DIMENSION(Numdsn) :: Cconnm
   CHARACTER(1), DIMENSION(78) :: Title
   CHARACTER(1), DIMENSION(250, Mxnhdr) :: Headr
   INTEGER, INTENT(INOUT) :: Numhdr
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(1) :: blnk
   CHARACTER(21) :: clabl
   INTEGER :: cntcon, cntloc, cntsen, hlen, i, i8, id, ilen, j, k
   CHARACTER(8) :: ctran, ctunit
   CHARACTER(78) :: titl
   CHARACTER(8), DIMENSION(MAXD) :: unicon, uniloc, unisen
   EXTERNAL cvarar, struni, zipc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Build headers for GENSCN time-series listing.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NUMDSN - number of data sets being listed
   !     DSN    - array of data-set numbers being listed
   !     MXNHDR - max number of header rows
   !     DTRAN  - transformation for data being listed
   !     CSCENM - Scenario name assoc with data in dataset
   !     CLOCNM - Location name assoc with data in dataset
   !     CCONNM - Constituent name assoc with data in dataset
   !     TITLE  - title for time-series listing
   !     HEADR  - character array of headers
   !     NUMHDR - actual number of header rows to be listed

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i8 = 8
   blnk(1) = " "

   !     init output arguments
   ilen = 78
   CALL zipc(ilen, blnk, Title)
   ilen = 250 * Mxnhdr
   CALL zipc(ilen, blnk, Headr)
   Numhdr = 0

   !     build title for list output
   IF (Dtran == 0) THEN
      ctran = "AVERAGE"
   ELSE IF (Dtran == 1) THEN
      ctran = "SUMMED "
   ELSE IF (Dtran == 2) THEN
      ctran = "MAXIMUM"
   ELSE IF (Dtran == 3) THEN
      ctran = "MINIMUM"
   END IF
   IF (TUnits == 1) THEN
      ctunit = "SECONDLY"
   ELSE IF (TUnits == 2) THEN
      ctunit = "MINUTELY"
   ELSE IF (TUnits == 3) THEN
      ctunit = "HOURLY  "
   ELSE IF (TUnits == 4) THEN
      ctunit = "DAILY   "
   ELSE IF (TUnits == 5) THEN
      ctunit = "MONTHLY "
   ELSE IF (TUnits == 6) THEN
      ctunit = "YEARLY  "
   END IF
   IF (Numdsn == 1) THEN
      !       only one data set, put all info in title (no headers)
      titl = " Timeseries List for " // ctran // " " // ctunit // " " // Cscenm(1) // " " &
            // Cconnm(1) &
            & // " at " // Clocnm(1)
   ELSE
      !       count occurances of locations
      CALL struni(Numdsn, Clocnm, cntloc, uniloc)
      !       count occurances of constit
      CALL struni(Numdsn, Cconnm, cntcon, unicon)
      !       count occurances of scenarios
      CALL struni(Numdsn, Cscenm, cntsen, unisen)
      IF (cntcon == 1 .AND. cntloc == 1) THEN
         !         only scen varies
         titl = " Timeseries List for " // ctran // " " // ctunit // " " // Cconnm(1) // " at " &
               // Clocnm(1)
      ELSE IF (cntsen == 1 .AND. cntloc == 1) THEN
         !         only const varies
         titl = " Timeseries List for " // ctran // " " // ctunit // " " // Cscenm(1) // " at " &
               // Clocnm(1)
      ELSE IF (cntsen == 1 .AND. cntcon == 1) THEN
         !         only locn varies
         titl = " Timeseries List for " // ctran // " " // ctunit // " " // Cscenm(1) // " " &
               // Cconnm(1)
      ELSE IF (cntloc == 1) THEN
         !         scen and con vary
         titl = " Timeseries List for " // ctran // " " // ctunit // " at " // Clocnm(1)
      ELSE IF (cntcon == 1) THEN
         !         scen and loc vary
         titl = " Timeseries List for " // ctran // " " // ctunit // " " // Cconnm(1)
      ELSE IF (cntsen == 1) THEN
         !         locn and con vary
         titl = " Timeseries List for " // ctran // " " // ctunit // " " // Cscenm(1)
      ELSE
         !         everything varies
         titl = " Scenario Generator Timeseries List for " // ctran // " " // ctunit // " Values"
      END IF

      !       create header lines
      hlen = (WIdth - 22) / Numdsn
      IF (hlen > 12) hlen = 12
      i = 26 + hlen * Numdsn
      IF (i < WIdth) WIdth = i

      ilen = 21
      IF (cntsen > 1) THEN
         !         multiple data sets, multiple scenarios, want this header
         Numhdr = Numhdr + 1
         clabl = " Scenario            "
         CALL cvarar(ilen, clabl, ilen, Headr(1, Numhdr))
      END IF
      IF (cntloc > 1) THEN
         !         multiple data sets, multiple locations, want this header
         Numhdr = Numhdr + 1
         clabl = " Location            "
         CALL cvarar(ilen, clabl, ilen, Headr(1, Numhdr))
      END IF
      IF (cntcon > 1) THEN
         !         multiple data sets, multiple constits, want this header
         Numhdr = Numhdr + 1
         clabl = " Constituent         "
         CALL cvarar(ilen, clabl, ilen, Headr(1, Numhdr))
      END IF
      IF (hlen < 8) THEN
         k = hlen - 1
      ELSE
         k = 8
      END IF
      DO id = 1, Numdsn
         !         scenario, location, constituent names into headers
         i = 0
         j = 23 + hlen - k + hlen * (id - 1)
         IF (cntsen > 1) THEN
            i = i + 1
            CALL cvarar(i8, Cscenm(id), k, Headr(j, i))
         END IF
         IF (cntloc > 1) THEN
            i = i + 1
            CALL cvarar(i8, Clocnm(id), k, Headr(j, i))
         END IF
         IF (cntcon > 1) THEN
            i = i + 1
            CALL cvarar(i8, Cconnm(id), k, Headr(j, i))
         END IF
      END DO
   END IF

   !     put built title in output arg
   ilen = 78
   CALL cvarar(ilen, titl, ilen, Title)

END SUBROUTINE sglhdr

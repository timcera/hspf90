!

SUBROUTINE tslist(Messfl, Wdmsfl, Pthnam, Numdsn, Dsn, Editfg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSLST.INC'
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MXNHDR = 2
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Numdsn
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   CHARACTER(8), INTENT(IN), DIMENSION(1) :: Pthnam
   INTEGER, INTENT(IN), DIMENSION(Numdsn) :: Dsn
   INTEGER, INTENT(IN) :: Editfg
   !
   ! Local variable declarations
   !
   INTEGER :: cnmdsn, dsnerr, i, i0, i1, iret, lnmdsn, numhdr, resp, retcod, sclu, sgrp, tdsn
   CHARACTER(1), DIMENSION(8, MAXD) :: dsname
   CHARACTER(1), DIMENSION(250, MXNHDR) :: headr
   CHARACTER(1), DIMENSION(78) :: title
   EXTERNAL dsntmp, qfclos, qresp, timprm, tsdscp, tsldat, tslegn, tslhdr, tslign, tslini, tslors, &
         & tslout, tslsum, zstcma, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     List information on up to 30 timeseries from a WDM file.
   !     The user is asked to specify formats and the optional sums
   !     to be output.  Allows user to edit values in the first column
   !     when EDITFG is set to 1.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMSFL - Fortran unit number of WDM file
   !     PTHNAM - character string of path of options selected to get here
   !     NUMDSN - number of data sets in buffer
   !     DSN    - array of data-set numbers in buffer
   !     EDITFG - specify whether editing of values is allowed
   !              0 - no editing of listed values
   !              1 - values listed in first column may be edited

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
   !       set default time parameters (in common) based on selected data sets
   IF (dsnerr == 0) CALL timprm(Wdmsfl, cnmdsn, Dsn, dsname)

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
      !           different data sets, set default time parameters (in common)
      IF (cnmdsn/=lnmdsn) CALL timprm(Wdmsfl, cnmdsn, Dsn, dsname)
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
      !         get the headers for the listing
      CALL tslhdr(Messfl, sclu, cnmdsn, Dsn, MXNHDR, dsname, title, headr, numhdr)
      IF (Editfg == 1 .AND. TOrf == 1) THEN
         !           generate listing, allow editing of 1st data set
         !           get temporary data set for storing edited values
         CALL dsntmp(Messfl, sclu, Wdmsfl, Dsn(1), tdsn, iret)
         IF (iret/=-1) THEN
            !             user ok to continue
            CALL tslegn(Messfl, sclu, Pthnam, Wdmsfl, cnmdsn, Dsn, tdsn, title, numhdr, headr)
            !               copy edited data back to original data set?
            IF (tdsn > 0) CALL tsdscp(Messfl, sclu, Wdmsfl, tdsn, Dsn(1), retcod)
         END IF
      ELSE
         !           generate listing to file or to screen w/out editing allowed
         CALL tslign(Messfl, sclu, Pthnam, Wdmsfl, cnmdsn, Dsn, title, numhdr, headr)
      END IF

      !         return to timeseries menu
      GOTO 200
   CASE (6)
      GOTO 200
   END SELECT

   !         time parameters
   CALL tsldat(Messfl, sclu, Pthnam, cnmdsn, Dsn)

   !       turn off 'Prev' command
   200 i = 4
   CALL zstcma(i, i0)

   IF (resp/=6) GOTO 100

   IF (TOrf == 2) CALL qfclos(FUnit, i0)

END SUBROUTINE tslist


SUBROUTINE tslini(Messfl, Sclu, Numdsn, Cnmdsn, Dsnerr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSLST.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER, INTENT(IN) :: Numdsn
   INTEGER, INTENT(OUT) :: Cnmdsn
   INTEGER, INTENT(OUT) :: Dsnerr
   !
   ! Local variable declarations
   !
   INTEGER :: i, i0, i1, iret, sgrp
   EXTERNAL prntxt, zgtret, zipi, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Initialize parameters for time-series data listing
   !     and check that the number of data sets being listed is ok.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     NUMDSN - number of data sets available for listing
   !     CNMDSN - actual number of data set to use for listing
   !     DSNERR - flag indicating user wants to change data sets for listing
   !              0 - data sets are ok for listing
   !              1 - user wants to change data-set numbers

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   i = 5
   CALL zipi(i, i0, TOtave)
   ENdmo = 12
   !     init transformation codes
   CALL zipi(MAXD, i1, TRans)
   !     init quality code and output format parms
   QFlg = 30
   DPla = 2
   SGfd = 5
   !     init list/screen thresholds
   THrsh(1) = 0.0
   THrsh(2) = 9.0E9
   THrsh(3) = -999.0
   THrsh(4) = -999.0
   !     init output parameters
   TOrf = 1
   LInes = 16
   WIdth = 78
   !     init List/Screen flag to List
   LOrs = 1

   Dsnerr = 0
   Cnmdsn = 0
   IF (Numdsn > 7) THEN
      !       can't list more than seven data sets to screen
      !       allow previous
      i = 4
      CALL zstcma(i, i1)
      sgrp = 2
      CALL prntxt(Messfl, Sclu, sgrp)
      !       get user exit command value
      CALL zgtret(iret)
      IF (iret == 1) THEN
         !         user wants to continue, set default for main menu
         Cnmdsn = 7
      ELSE
         !         user wants to go back from where they came
         Dsnerr = 1
      END IF
      !       turn off previous
      CALL zstcma(i, i0)
   ELSE
      !       use all available data sets
      Cnmdsn = Numdsn
   END IF

END SUBROUTINE tslini


SUBROUTINE tsldat(Messfl, Sclu, Pthnam, Cnmdsn, Dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSLST.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Cnmdsn
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(8), DIMENSION(1) :: Pthnam
   INTEGER, DIMENSION(Cnmdsn) :: Dsn
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(1, MAXD) :: cval
   INTEGER, DIMENSION(6) :: err
   INTEGER :: i, i1, i6, inum, iret, sgrp
   INTEGER, DIMENSION(13) :: ival
   EXTERNAL ckdate, copyi, datchk, prntxt, q1edit, q1init, q2edit, q2gtco, q2init, q2seti, q2stco, &
         & qgetco, qgeti, qsetco, qseti, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Specify start/end dates, time step, time units, and
   !     data transformations for time-series data listing.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     SCLU   - cluster number on message file
   !     PTHNAM - character string of path of options selected to get here
   !     CNMDSN - number of data sets in buffer
   !     DSN    - array of data-set numbers in buffer

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1
   i6 = 6
   Loop_1_1: DO

      !       back here on prev from 1st screen
      !       get start/end date and time step/units
      CALL zwnsop(i1, Pthnam)
      !       get screen info
      sgrp = 21
      CALL q1init(Messfl, Sclu, sgrp)
      !       set integer values
      inum = 13
      CALL copyi(i6, SDate, ival)
      CALL copyi(i6, EDate, ival(7))
      ival(inum) = TStep
      CALL qseti(inum, ival)
      !       set character values
      cval(1, 1) = TUnits
      CALL qsetco(i1, cval)
      !       edit screen of values
      CALL q1edit(iret)
      IF (iret == 1) THEN
         !         user wants to continue
         sgrp = 0
         !         get integer values
         CALL qgeti(inum, ival)
         !         get character values
         CALL qgetco(i1, cval)
         !         check starting date
         CALL datchk(ival, err)
         DO i = 1, 6
            !             bad start date specified
            IF (err(i) > 0) sgrp = 23
         END DO
         IF (sgrp == 0) THEN
            !           check ending date
            CALL datchk(ival(7), err)
            DO i = 1, 6
               !               bad start date specified
               IF (err(i) > 0) sgrp = 24
            END DO
         END IF
         IF (sgrp == 0) THEN
            !           check order of dates
            CALL ckdate(ival(1), ival(7), err(1))
            !             ending date not later than starting date
            IF (err(1) >= 0) sgrp = 25
         END IF
         IF (sgrp == 0) THEN
            !           dates check out ok
            CALL copyi(i6, ival, SDate)
            CALL copyi(i6, ival(7), EDate)
            TStep = ival(13)
            TUnits = cval(1, 1)

            !           get Totals or Rates for each data set
            CALL zwnsop(i1, Pthnam)
            !           init screen
            sgrp = 22
            CALL q2init(Messfl, Sclu, sgrp)
            !           set character values
            DO i = 1, Cnmdsn
               cval(1, i) = TRans(i) + 1
            END DO
            CALL q2stco(i1, Cnmdsn, cval)
            CALL q2seti(i1, Cnmdsn, Dsn)
            !           edit screen
            CALL q2edit(Cnmdsn, iret)
            IF (iret == 1) THEN
               !             user wants to continue
               CALL q2gtco(i1, Cnmdsn, cval)
               DO i = 1, Cnmdsn
                  TRans(i) = cval(1, i) - 1
               END DO
            END IF
         ELSE
            !           problem with dates
            CALL zwnsop(i1, Pthnam)
            CALL prntxt(Messfl, Sclu, sgrp)
            !           set IRET to go back to 1st screen
            iret = 2
         END IF
      ELSE
         !         user wants main list menu
         iret = 1
      END IF
      IF (iret/=2) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE tsldat


SUBROUTINE tslout(Messfl, Sclu, Pthnam, Numdsn, Cnmdsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSLST.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(8), DIMENSION(1) :: Pthnam
   INTEGER, INTENT(IN) :: Numdsn
   INTEGER, INTENT(OUT) :: Cnmdsn
   !
   ! Local variable declarations
   !
   INTEGER :: i, i0, iret, retcod, sgrp
   CHARACTER(25) :: wndnam
   INTEGER, EXTERNAL :: zlntxt
   EXTERNAL optout, prntxt, zgtret, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Specify output options for time-series data listing.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     SCLU   - cluster number on message file
   !     PTHNAM - character string of path of options selected to get here
   !     NUMDSN - number of available data sets in buffer
   !     CNMDSN - number of data sets in buffer to use for listing

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0

   i = zlntxt(Pthnam(1))
   IF (i > 0) THEN
      !       something in path to insert into window name
      wndnam = "Output (" // Pthnam(1)(1:i) // "LO)"
   ELSE
      !       no path
      wndnam = "Output (LO)"
   END IF
   CALL optout(Messfl, wndnam, TOrf, LInes, WIdth, FUnit, retcod)
   IF ((TOrf == 1 .AND. Numdsn > 7) .OR. (TOrf == 2 .AND. Numdsn > MAXD)) THEN
      !       too many data sets in buffer, let user know
      IF (TOrf == 1) THEN
         !         too many to screen
         sgrp = 3
         Cnmdsn = 7
      ELSE
         !         too many to file
         sgrp = 4
         Cnmdsn = MAXD
      END IF
      !       turn off Previous command
      i = 4
      CALL zstcma(i, i0)
      CALL prntxt(Messfl, Sclu, sgrp)
      !       get user exit command value
      CALL zgtret(iret)
   ELSE
      !       use all available data sets
      Cnmdsn = Numdsn
   END IF

END SUBROUTINE tslout


SUBROUTINE tslsum(Messfl, Sclu, Pthnam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSLST.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(8), DIMENSION(1) :: Pthnam
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(5) :: cval
   INTEGER :: i, i1, iret, sgrp
   EXTERNAL prntxt, q1edit, q1init, qgetco, qrespi, qsetco, zgtret, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Specify summary options for time-series data listing.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     SCLU   - cluster number on message file
   !     PTHNAM - character string of path of options selected to get here

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1

   IF (LOrs == 1) THEN
      Loop_1_1: DO
         !       select summary options (TOTAVE(5)) (1=None,2=Sum,3=Ave)
         !          5 = Hourly sum     4 = Daily sum      3 = Monthly sum
         !          2 = Annual sum     1 = Grand total
         !         get here on prev from month to end year screen
         CALL zwnsop(i1, Pthnam)
         !         init screen
         SNum = 7 - TUnits
         sgrp = 50 + SNum
         CALL q1init(Messfl, Sclu, sgrp)
         !         set summary fields
         DO i = 1, SNum
            cval(i) = TOtave(i) + 1
         END DO
         CALL qsetco(SNum, cval)
         !         edit screen
         CALL q1edit(iret)
         IF (iret == 1) THEN
            !           user wants to continue, get edited values
            CALL qgetco(SNum, cval)
            DO i = 1, SNum
               TOtave(i) = cval(i) - 1
            END DO

            IF (TOtave(2) > 0) THEN
               !             which month to end year
               CALL zwnsop(i1, Pthnam)
               sgrp = 56
               CALL qrespi(Messfl, Sclu, sgrp, ENdmo)
               !             get user exit command value
               CALL zgtret(iret)
            END IF
         ELSE
            !           user wants back to main List menu
            iret = 1
         END IF
         IF (iret/=2) EXIT Loop_1_1
      END DO Loop_1_1
   ELSE
      !       screening values, no summaries allowed
      CALL zwnsop(i1, Pthnam)
      sgrp = 57
      CALL prntxt(Messfl, Sclu, sgrp)
   END IF

END SUBROUTINE tslsum


SUBROUTINE tslors(Messfl, Sclu, Pthnam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSLST.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(8), DIMENSION(1) :: Pthnam
   !
   ! Local variable declarations
   !
   INTEGER :: i1, inum, iret, rnum, sgrp
   INTEGER, DIMENSION(3) :: ival
   EXTERNAL q1edit, q1init, qgeti, qgetr, qresp, qseti, qsetr, zgtret, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Specify Listing or Screening options for time-series data listing.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     SCLU   - cluster number on message file
   !     PTHNAM - character string of path of options selected to get here

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1
   Loop_1_1: DO

      !     List(1) or Screen(2) timeseries
      !       back here on prev from 2nd screen
      CALL zwnsop(i1, Pthnam)
      sgrp = 41
      CALL qresp(Messfl, Sclu, sgrp, LOrs)
      !       get user exit command value
      CALL zgtret(iret)
      IF (iret == 1) THEN
         !         user wants to continue, select listing options
         CALL zwnsop(i1, Pthnam)
         IF (LOrs == 1) THEN
            !           listing options for good data values
            !           1 = low value threshold       4 = decimal places
            !           2 = high value threshold      5 = significant digits
            !           3 - quality flag
            rnum = 2
            sgrp = 42
         ELSE
            !           select outliers listing options
            !           1 = low value threshold       5 = quality flag
            !           2 = high value threshold      6 = decimal places
            !           3 = percent change            7 = significant digits
            !           4 = absolute change
            rnum = 4
            sgrp = 43
         END IF
         !         init screen
         CALL q1init(Messfl, Sclu, sgrp)
         !         set real fields
         CALL qsetr(rnum, THrsh)
         !         set integer fields
         inum = 3
         ival(1) = QFlg
         ival(2) = DPla
         ival(3) = SGfd
         CALL qseti(inum, ival)
         !         edit screen
         CALL q1edit(iret)
         IF (iret == 1) THEN
            !           user wants to continue, get edited values
            CALL qgeti(inum, ival)
            QFlg = ival(1)
            DPla = ival(2)
            SGfd = ival(3)
            CALL qgetr(rnum, THrsh)
         END IF
      ELSE
         !         user wants back to main List menu
         iret = 1
      END IF
      IF (iret/=2) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE tslors


SUBROUTINE tslhdr(Messfl, Sclu, Numdsn, Dsn, Mxnhdr, Dsname, Title, Headr, Numhdr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSLST.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Numdsn
   INTEGER, INTENT(IN) :: Mxnhdr
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER, DIMENSION(Numdsn) :: Dsn
   CHARACTER(1), DIMENSION(8, Numdsn) :: Dsname
   CHARACTER(1), DIMENSION(78) :: Title
   CHARACTER(1), DIMENSION(250, Mxnhdr) :: Headr
   INTEGER, INTENT(OUT) :: Numhdr
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(1) :: blnk
   INTEGER :: i, i0, id, ilen, j, k, m, olen, sgrp
   CHARACTER(1), DIMENSION(250) :: tbuff
   EXTERNAL chrchr, gettxt, intchr, zipc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Build headers for time-series listing.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     SCLU   - cluster number on message file
   !     NUMDSN - number of data sets being listed
   !     DSN    - array of data-set numbers being listed
   !     MXNHDR - max number of header rows
   !     DSNAME - character arrays of data-set names
   !     TITLE  - title for time-series listing
   !     HEADR  - character array of headers
   !     NUMHDR - actual number of header rows to be listed

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   blnk(1) = " "

   !     init output arguments
   ilen = 78
   CALL zipc(ilen, blnk, Title)
   ilen = 250 * Mxnhdr
   CALL zipc(ilen, blnk, Headr)
   Numhdr = 2
   !     create header lines
   ilen = (WIdth - 22) / Numdsn
   IF (ilen > 12) ilen = 12
   i = 26 + ilen * Numdsn
   IF (i < WIdth) WIdth = i
   sgrp = 63
   i = 42
   CALL gettxt(Messfl, Sclu, sgrp, i, tbuff)
   i = 21
   !     data set number
   CALL chrchr(i, tbuff, Headr(1, 1))
   !     data set name
   CALL chrchr(i, tbuff(22), Headr(1, 2))
   IF (ilen < 8) THEN
      k = ilen - 1
   ELSE
      k = 8
   END IF
   DO id = 1, Numdsn
      !       put data set numbers and names in header line
      m = 22 + ilen * (id - 1)
      CALL intchr(Dsn(id), ilen, i0, olen, Headr(m, 1))
      j = 22 + ilen - k + ilen * (id - 1)
      CALL chrchr(k, Dsname(1, id), Headr(j, 2))
   END DO

END SUBROUTINE tslhdr


SUBROUTINE timprm(Wdmsfl, Numdsn, Dsn, Dsname)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CTSLST.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Numdsn
   INTEGER :: Wdmsfl
   INTEGER, DIMENSION(Numdsn) :: Dsn
   CHARACTER(1), INTENT(OUT), DIMENSION(8, Numdsn) :: Dsname
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(1) :: blnk
   CHARACTER(8) :: ctmp
   INTEGER, DIMENSION(MAXD) :: dsdelt, grpsiz, tcode
   INTEGER :: dsfrec, flg, i, i1, ind, ista, j, mincod, mindel, retcod, saind, salen, tcdcmp, &
         & tstepf
   INTEGER, DIMENSION(6, MAXD) :: edatim, sdatim
   CHARACTER(1), DIMENSION(4) :: tstype
   EXTERNAL ckdate, cmptim, dlimit, wdbsgc, wdbsgi, wtfndt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Set default time parameter values for time-series listing
   !     based on selected data sets.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMSFL - Fortran unit number for WDM file
   !     NUMDSN - number of data sets
   !     DSN    - array of data-set numbers
   !     DSNAME - array of text identifiers for each data set

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1
   blnk(1) = " "

   DO i = 1, 6
      edatim(6, i) = 0
      sdatim(6, i) = 0
   END DO

   !     set defaults based on selected data sets
   DO i = 1, Numdsn
      !       get time step
      salen = 1
      saind = 33
      CALL wdbsgi(Wdmsfl, Dsn(i), saind, salen, dsdelt(i), retcod)
      !         set time step to default of 1
      IF (retcod/=0) dsdelt(i) = 1
      !       get time units
      saind = 17
      CALL wdbsgi(Wdmsfl, Dsn(i), saind, salen, tcode(i), retcod)
      !         set to default of daily time units
      IF (retcod/=0) tcode(i) = 4
      !       get data-set name
      saind = 51
      CALL wdbsgi(Wdmsfl, Dsn(i), saind, salen, ista, retcod)
      IF (retcod == 0) THEN
         !         put station ID in temp variable
         WRITE(ctmp, 99001) ista

         !     + + + OUTPUT FORMATS + + +
         99001 FORMAT(i8)
      ELSE
         !         get time-series type
         saind = 1
         salen = 4
         CALL wdbsgc(Wdmsfl, Dsn(i), saind, salen, tstype, retcod)
         IF (retcod == 0) THEN
            !           put time-series type in temp variable
            WRITE(ctmp, 99002)(blnk(1), j = 1, 4), tstype
         ELSE
            !           put blank in temp variable
            ctmp = " "
         END IF
      END IF
      READ(ctmp, 99002)(Dsname(j, i), j = 1, 8)
      !       get start and end dates for each data set
      CALL wtfndt(Wdmsfl, Dsn(i), i1, dsfrec, sdatim(1, i), edatim(1, i), retcod)
   END DO

   !     find smallest delta time
   mindel = dsdelt(1)
   mincod = tcode(1)
   !kmf   write (99,*)'DSDELT,TCODE',DSDELT(1),TCODE(1)
   IF (Numdsn > 1) THEN
      DO i = 2, Numdsn
         CALL cmptim(mincod, mindel, tcode(i), dsdelt(i), tstepf, tcdcmp)
         !kmf   write (99,*)'DSDELT,TCODE,TCDCMP',DSDELT(I),TCODE(I),TCDCMP
         IF (tcdcmp == 2) THEN
            !             next timestep shorter, so change minimum
            mindel = dsdelt(i)
            mincod = tcode(i)
         END IF
      END DO
   END IF
   TUnits = mincod
   TStep = mindel
   !kmf   write (99,*)'TSTEP,TUNITS',TSTEP,TUNITS

   !     find latest start date
   ind = 2
   CALL dlimit(sdatim, Numdsn, ind, SDate)

   !     find earliest end date
   ind = 1
   CALL dlimit(edatim, Numdsn, ind, EDate)

   !     check start vs end date
   CALL ckdate(SDate, EDate, flg)
   IF (flg == 1) THEN
      !       end date before start date, default to first dsn
      DO i = 1, 6
         SDate(i) = sdatim(i, 1)
         EDate(i) = edatim(i, 1)
      END DO
   END IF

   !     find largest group size of the DSNs
   GRpmax = 1
   DO i = 1, Numdsn
      salen = 1
      saind = 34
      CALL wdbsgi(Wdmsfl, Dsn(i), saind, salen, grpsiz(i), retcod)
      !         could not get group size, set to default
      IF (retcod/=0) grpsiz(i) = 6
      !         new max group size
      IF (grpsiz(i) > GRpmax) GRpmax = grpsiz(i)
   END DO
   99002 FORMAT(8A1)

END SUBROUTINE timprm


SUBROUTINE prwmtl(Messfl, Wdmsfl, Pthnam, Numdsn, Dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Numdsn
   INTEGER :: Messfl
   INTEGER :: Wdmsfl
   CHARACTER(8), DIMENSION(1) :: Pthnam
   INTEGER, DIMENSION(Numdsn) :: Dsn
   !
   ! Local variable declarations
   !
   INTEGER :: editfg
   EXTERNAL tslist
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     List information on up to 30 timeseries from a WDM file.
   !     The user is asked to specify formats and the optional sums
   !     to be output. Calls time-series list routine without
   !     allowing editing of data values.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMSFL - Fortran unit number of WDM file
   !     PTHNAM - character string of path of options selected to get here
   !     NUMDSN - number of data sets in buffer
   !     DSN    - array of data-set numbers in buffer

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   editfg = 0
   CALL tslist(Messfl, Wdmsfl, Pthnam, Numdsn, Dsn, editfg)

END SUBROUTINE prwmtl

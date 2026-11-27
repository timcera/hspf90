!

SUBROUTINE prwmst(Messfl, Wdmsfl, Maxdsn, Dsn, Dsncnt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MXGEN = 1
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Maxdsn
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(INOUT), DIMENSION(Maxdsn) :: Dsn
   INTEGER, INTENT(INOUT) :: Dsncnt
   !
   ! Local variable declarations
   !
   INTEGER :: editfg, gencnt, resp, sclu, sgrp
   INTEGER, DIMENSION(MXGEN) :: genbuf
   CHARACTER(8), DIMENSION(1) :: pthnam
   EXTERNAL ogener, prntxt, prwmse, prwmta, prwmtc, prwmtd, prwmtm, prwmtt, qresp, tslist
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     processes WDMSFL timeseries data

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMSFL - Fortran unit number of WDM file
   !     MAXDSN - maximum size of DSN array
   !     DSN    - array of dataset numbers
   !     DSNCNT - count of datasets to work with

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +
   !     INTEGER     DSN,DELT,DATES(6),NVAL,DTRAN,QUALFG,TUNITS,RETCOD,
   !    >            DATMP1(6),DATMP2(6),I,J,K
   !     REAL        RVAL(100)
   !     CHARACTER*1 ANS
   !     CHARACTER*5 CPW

   !     + + + INTRINSICS + + +
   !     INTRINSIC  FLOAT

   !     + + + EXTERNALS + + +
   !KMF  EXTERNAL   WDTGET, WDTPUT, TIMADD

   !TMPC     + + + INPUT FORMATS + + +
   !TMP 1000 FORMAT (A1)
   !TMP 1001 FORMAT (A5)
   !TMPC
   !TMPC     + + + OUTPUT FORMATS + + +
   !TMP 2000 FORMAT (I5,6G12.4)

   !     + + + END SPECIFICATIONS + + +

   sclu = 39
   editfg = 0
   pthnam(1) = "DT      "

   !       option-1select,2list,3table,4modify,5add,6copy,7delete,
   !              8generate,9return
   100 sgrp = 1
   CALL qresp(Messfl, sclu, sgrp, resp)

   IF ((resp == 2 .OR. resp == 3) .AND. Dsncnt == 0) THEN
      !         can't do option, no data sets selected
      sgrp = resp
      CALL prntxt(Messfl, sclu, sgrp)
   ELSE
      !         ok to do option
      SELECT CASE (resp)
      CASE (1)
      CASE (2)

         !           list data or screen data for outliers
         CALL tslist(Messfl, Wdmsfl, pthnam, Dsncnt, Dsn, editfg)
         GOTO 200
      CASE (3)

         !           table data from dataset
         CALL prwmtt(Messfl, Wdmsfl, pthnam, Dsncnt, Dsn)
         GOTO 200
      CASE (4)

         !           mod timeseries data in file
         CALL prwmtm(Messfl, sclu, Wdmsfl)
         GOTO 200
      CASE (5)

         !           add timeseries data in file
         CALL prwmta(Messfl, sclu, Wdmsfl)
         GOTO 200
      CASE (6)

         !           copy a timeseries dataset
         CALL prwmtc(Messfl, sclu, Wdmsfl)
         GOTO 200
      CASE (7)

         !           delete part of data in timeseries dataset
         CALL prwmtd(Messfl, sclu, Wdmsfl)
         GOTO 200
      CASE (8)

         !TMP 700      CONTINUE
         !TMP            debug mode
         !TMP            write(*,*) 'Enter password'
         !TMP            read(*,1001) CPW
         !TMP            IF (CPW .EQ. 'DEBUG') THEN
         !TMP             prevent users from screwing up WDM file
         !TMP              WRITE (*,*) 'ENTER DSN,DELT,NVAL,DTRAN,QUALFG,TUNITS:'
         !TMP              READ  (*,*)        DSN,DELT,NVAL,DTRAN,QUALFG,TUNITS
         !TMP              WRITE (*,*) 'ENTER START DATE:'
         !TMP              READ  (*,*)        DATES
         !TMP              WRITE (*,*) 'WRITE VALUES TO WDMSFL?'
         !TMP              READ  (*,1000) ANS
         !TMP              IF (NVAL.GT.100) THEN
         !TMP                WRITE (*,*) 'NVAL RESET TO 100'
         !TMP                NVAL= 100
         !TMP              END IF
         !TMP              IF (ANS.EQ.'Y') THEN
         !TMP                DO 710 K= 1,6
         !TMP                  DATMP1(K)= DATES(K)
         !TMP 710            CONTINUE
         !TMP                J= 1
         !TMP               fill in data array for put
         !TMP                DO 730 I= 1,NVAL
         !TMP                  CALL TIMADD (DATMP1,TUNITS,DELT,J,
         !TMP     O                       DATMP2)
         !TMP                  RVAL(I)= DATMP2(2)+ FLOAT(DATMP2(3))/100.+
         !TMP     1                   FLOAT(DATMP2(4))/10000.
         !TMP                  DO 720 K= 1,6
         !TMP                    DATMP1(K)= DATMP2(K)
         !TMP 720              CONTINUE
         !TMP 730            CONTINUE
         !TMP                WRITE (*,*) 'LIST VALUES TO WRITE?'
         !TMP                READ  (*,1000) ANS
         !TMP                IF (ANS.EQ.'Y') THEN
         !TMP                  DO 740 I=1,NVAL,6
         !TMP                    K= I+ 5
         !TMP                    IF (K.GT.NVAL) K= NVAL
         !TMP                    WRITE (*,2000) I,(RVAL(J),J=I,K)
         !TMP 740              CONTINUE
         !TMP                END IF
         !TMP                K= 0
         !TMP                CALL WDTPUT (WDMSFL,DSN,DELT,DATES,NVAL,K,QUALFG,TUNITS,
         !TMP     1                     RVAL,
         !TMP     O                     RETCOD)
         !TMP                WRITE (*,*) 'PUT RETCOD:',RETCOD
         !TMP                END IF
         !TMP
         !TMP                CALL WDTGET (WDMSFL,DSN,DELT,DATES,NVAL,DTRAN,QUALFG,
         !TMP     I                   TUNITS,
         !TMP     O                   RVAL,RETCOD)
         !TMP                WRITE (*,*) 'GET RETCOD:',RETCOD
         !TMP                WRITE (*,*) 'LIST VALUES READ?'
         !TMP                READ  (*,1000) ANS
         !TMP                IF (ANS.EQ.'Y') THEN
         !TMP                DO 750 I=1,NVAL,6
         !TMP                  K= I+ 5
         !TMP                  IF (K.GT.NVAL) K= NVAL
         !TMP                  WRITE (*,2000) I,(RVAL(J),J=I,K)
         !TMP 750            CONTINUE
         !TMP              END IF
         !TMP            END IF
         !TMP            GO TO 999

         !           generate a time series
         CALL ogener(Messfl, Wdmsfl, MXGEN, pthnam, gencnt, genbuf)

         !           return to opening screen
         GOTO 200
      CASE (9)
         GOTO 200
      END SELECT

      !           select data sets
      CALL prwmse(Messfl, Wdmsfl, Maxdsn, pthnam, Dsn, Dsncnt)

   END IF
   200 IF (resp/=9) GOTO 100

END SUBROUTINE prwmst


SUBROUTINE prwmtm(Messfl, Sclu, Wdmsfl)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CFBUFF.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Wdmsfl
   !
   ! Local variable declarations
   !
   INTEGER, SAVE :: addafg, badjfg, i6, justr, kntmx, len10, len37
   INTEGER, DIMENSION(6) :: bledat, blsdat, curdat, datex, gpsdat, sdate, tbsdat
   CHARACTER(1), DIMENSION(1), SAVE :: blnk
   INTEGER :: curbks, curcmp, curpos, curqua, currec, curtst, curtun, delfg, dind, dsfrc, dsn, &
         & dstyp, gposst, grcnt, i, i0, i1, i64, i80, iret, j, knt, lentx, oldqua, open, outfl, &
         & pdat, pdatv, qupd, retcod, rind, sgrp, tgrnum, tgroup, tgrpst, tsptad, vorq
   INTEGER(KIND=INT32) :: curcnt, curnov, grpoff, nval
   REAL :: curval, oldval, preval, tolr, tsfill
   INTEGER, DIMENSION(6), SAVE :: datmax, datmin
   INTEGER, DIMENSION(12) :: datstr
   CHARACTER(1), DIMENSION(64) :: flnam1
   INTEGER, DIMENSION(1) :: ival
   REAL, DIMENSION(1) :: rval
   CHARACTER(1), DIMENSION(80) :: tbuff
   INTEGER(KIND=INT32), EXTERNAL :: wbcwcl
   INTEGER, EXTERNAL :: wdrcgo
   CHARACTER(22) :: wndnam
   EXTERNAL copyi, datlst, gettxt, intchr, pmxcnw, prterr, prtstr, q1edit, q1init, qfclos, qfopfn, &
         & qgeti, qgetr, qgtctf, qrespi, qscsti, qseti, qsetr, qstctf, timadd, timcvt, timdif, &
         & tsbclr, wdmodt, wdrcup, wdscha, wtdspm, wtfndt, wtsgrp, wtskvx, zbldwr, zgtret, zipc, &
         & zipi, zmnsst, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     modifys existing WDM timeseries data sets.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     SCLU   - cluster number on message file
   !     WDMSFL - Fortran unit number of WDM file

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +
   !     INTEGER     AGAIN

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +
   !     EXTERNAL    QRESP

   !     + + + DATA INITIALIZATIONS + + +
   DATA kntmx, len10, len37, justr/50, 10, 37, 0/
   DATA blnk, i6, badjfg, addafg/" ", 6, 0, 0/
   DATA datmin/0, 1, 1, 0, 0, 0/
   DATA datmax/0, 12, 31, 24, 59, 59/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i64 = 64
   i80 = 80

   dsn = -999
   !     initialize data to undef
   i = 12
   CALL zipi(i, dsn, datstr)
   CALL zipc(i80, blnk, tbuff)
   CALL zipc(i64, blnk, flnam1)
   open = 0

   retcod = 0
   !PRH 10   CONTINUE
   !PRHC       what modify option 1-Values,2-Fill,3-Return
   vorq = 1
   !PRH        SGRP = 10
   !PRH        CALL QRESP (MESSFL,SCLU,SGRP,VORQ)
   IF (vorq <= 2) THEN
      !         get text for modify message
      sgrp = 10 + vorq
      lentx = 80
      CALL gettxt(Messfl, Sclu, sgrp, lentx, tbuff)
   END IF
   !         set counter to output to summary file
   IF (vorq == 2) knt = kntmx
   IF (vorq <= 2) THEN
      !         user wants to modify, allow previous and interrupt
      i = 4
      CALL zstcma(i, i1)
      i = 16
      CALL zstcma(i, i1)
      !           back here on previous from date screen, get data set number
      50 sgrp = 14
      CALL qrespi(Messfl, Sclu, sgrp, dsn)
      !           get user exit command value
      CALL zgtret(iret)
      IF (iret == 1) THEN
         !             user wants to continue, check validity of data set
         i = 2
         dstyp = 1
         CALL wdscha(Wdmsfl, dsn, dstyp, i, dsfrc, grcnt, retcod)
         IF (retcod == 0) THEN
            !               good data set, check for dates
            CALL wtfndt(Wdmsfl, dsn, i1, dsfrc, datstr, datstr(7), retcod)
            CALL copyi(i6, datstr, sdate)
            IF (vorq == 1) THEN
               !                 get start date each time user modifies
               qupd = 0
            ELSE
               !                 recover all data after specified date, only need one date
               qupd = 1
            END IF
         END IF
         IF (retcod/=0) THEN
            !               problem with data set
            wndnam = "Modify (DTM) Problem"
            CALL prterr(Messfl, wndnam, retcod)
            dsn = -999
            !               get user exit command value
            CALL zgtret(iret)
         END IF
      END IF
      IF (retcod == 0 .AND. vorq/=3 .AND. iret == 1) THEN
         Loop_1_1: DO
            !             all ok, user wants to continue modifying
            !               back here on previous from data modify screen
            IF (qupd/=2) THEN
               !                 specify date to modify, init screen
               IF (vorq == 2 .AND. open == 0) THEN
                  !                   need output file for summary and start date
                  sgrp = 15
               ELSE
                  !                   just prompt for start date
                  sgrp = 16
               END IF
               CALL q1init(Messfl, Sclu, sgrp)
               !                 set min/max/default values on the fly
               datmin(1) = sdate(1)
               datmax(1) = datstr(7)
               CALL qscsti(i6, i1, datmin, datmax, datstr)
               !                   set current value for file name
               IF (vorq == 2 .AND. open == 0) CALL qstctf(i1, i64, flnam1)
               !                 set current values for data fields
               CALL qseti(i6, datstr)
               !                 perform editing of date to begin deleting
               CALL q1edit(iret)
               IF (iret == 1) THEN
                  !                   user wants to continue, check validity of data set
                  CALL qgeti(i6, datstr)
                  IF (vorq == 2 .AND. open == 0) THEN
                     !                     try to open specified file
                     CALL qgtctf(i1, i64, flnam1)
                     sgrp = 13
                     CALL qfopfn(Messfl, Sclu, sgrp, flnam1, i0, outfl, retcod)
                     !                     dont prompt for file name again
                     open = 1
                  END IF
                  !                     only ask date first time through
                  IF (qupd == 1) qupd = 2
               ELSE IF (iret == 2) THEN
                  !                   user wants previous screen, back to data set number
                  iret = -1
               END IF
            END IF
            IF (iret == 1) THEN
               !                 user continuing, get directory record
               dind = wdrcgo(Wdmsfl, dsfrc)
               !                 get units for data group pointer and start of data
               CALL wtdspm(Wdmsfl, WIbuff(1, dind), WRbuff(1, dind), tsfill, tgroup, tolr, tbsdat, &
                     & tsptad)
               !                 calculate pointer to first group pointer
               pdat = WIbuff(11, dind)
               tgrpst = pdat + 2
               !                 calculate max number of group pointers
               pdatv = WIbuff(12, dind)
               tgrnum = pdatv - pdat - 2
               !                 determine beginning of first group
               CALL wtsgrp(datstr, tgroup, gpsdat)
               !                 determine starting pointer index
               i = 1
               CALL timdif(tbsdat, gpsdat, tgroup, i, grpoff)
               IF (grpoff < i0 .OR. grpoff >= tgrnum) THEN
                  !                   error: date selected out of range for this dsn
                  retcod = -10
               ELSE
                  gposst = tgrpst + grpoff
                  !                     error: no data present for date selected
                  IF (WIbuff(gposst, dind) == 0) retcod = -10
               END IF
               IF (retcod == 0) THEN
                  !                   skip values in this group as required, dont need VBTIME
                  !                   because ADDAFG is 0
                  CALL wtskvx(Wdmsfl, gposst, gpsdat, datstr, dsfrc, tsfill, tgroup, badjfg, &
                        & addafg, addafg, currec, curbks, curpos, curnov, curval, preval, &
                        & curtst, curtun, curcmp, curqua, curcnt, curdat, retcod, blsdat, &
                        & bledat)
                  nval = 1
                  CALL timadd(curdat, curtun, curtst, nval, datex)
                  !                   write out where we are
                  IF (curcmp == 0) THEN
                     !                     one interval will be changed
                     CALL copyi(i6, datstr, blsdat)
                     CALL copyi(i6, datex, bledat)
                  END IF

                  oldqua = curqua
                  oldval = curval

                  IF (qupd == 0) THEN
                     CALL datlst(blsdat, tbuff(16), i, retcod)
                     CALL datlst(bledat, tbuff(56), i, retcod)
                     CALL zbldwr(i0, blnk, i1, -i1, j)
                     CALL zbldwr(len37, tbuff(41), i0, -i1, j)
                     CALL zbldwr(len37, tbuff, i0, -i1, j)
                     IF (curcmp/=0) THEN
                        !                       note, more than 1 interval will be changed
                        sgrp = 18
                        CALL pmxcnw(Messfl, Sclu, sgrp, i1, -i1, -i1, j)
                        CALL timcvt(blsdat)
                     END IF
                     !                     save text written
                     CALL zmnsst
                     !                     init data screen
                     sgrp = 17
                     CALL q1init(Messfl, Sclu, sgrp)
                     !                     set current values
                     ival(1) = curqua
                     CALL qseti(i1, ival)
                     rval(1) = curval
                     CALL qsetr(i1, rval)
                     !                     perform screen editing
                     CALL q1edit(iret)
                  ELSE IF (curqua == 31) THEN
                     !                     update quality code
                     curqua = 30
                     CALL datlst(blsdat, tbuff(lentx + 1), i, retcod)
                  END IF
                  IF (iret == 1) THEN
                     !                     user wants to continue, get edited values
                     CALL qgeti(i1, ival)
                     curqua = ival(1)
                     CALL qgetr(i1, rval)
                     curval = rval(1)
                     IF (curqua/=oldqua .OR. abs(curval - oldval) > 1.0E-20) THEN
                        !                       user modified value
                        rind = wdrcgo(Wdmsfl, currec)
                        !                         recalc BCW
                        IF (curqua/=oldqua) WIbuff(curbks, rind) &
                              & = wbcwcl(curnov, curtst, curtun, curcmp, curqua)
                        WRbuff(curpos, rind) = curval
                        !                       update WDM record
                        CALL wdrcup(Wdmsfl, rind)
                        !                       clear modified data from time-series buffer
                        CALL tsbclr(Wdmsfl, dsn)
                        !                       set dataset modification date attribute
                        CALL wdmodt(Wdmsfl, dsn)
                        IF (qupd/=0) THEN
                           !                         output summary to file
                           CALL intchr(curnov, len10, justr, i, tbuff(1))
                           i = lentx + 21
                           CALL prtstr(outfl, i, tbuff)
                           IF (knt >= kntmx) THEN
                              !                           reminder to screen
                              knt = 0
                              CALL zbldwr(i, tbuff, i0, i1, j)
                           END IF
                           knt = knt + 1
                        END IF
                     END IF
                     !                     make end of current value new start
                     CALL copyi(i6, bledat, datstr)
                     CALL timcvt(datstr)
                  ELSE IF (iret == 2) THEN
                     !                     user wants previous screen, back to dates
                     iret = -2
                  END IF
               ELSE IF (vorq == 1) THEN
                  !                   print data not available message
                  wndnam = "Modify (DTM) Problem"
                  CALL prterr(Messfl, wndnam, retcod)
                  !                   get user exit command value
                  CALL zgtret(iret)
               END IF
               !PRH                  IF (RETCOD.EQ.0 .AND. VORQ.EQ.1) THEN
               !PRHC                   another value (1-NO,2-YES)
               !PRH                    AGAIN = 1
               !PRH                    SGRP = 12
               !PRH                    CALL QRESP (MESSFL,SCLU,SGRP,AGAIN)
               !PRH                    IF (AGAIN .EQ. 1) RETCOD = 1
               !PRH                  END IF
            END IF
            IF (.NOT.((iret == 1 .AND. retcod == 0) .OR. iret == -2)) EXIT Loop_1_1
         END DO Loop_1_1
      END IF
      IF (iret == -1) GOTO 50
   END IF
   !       turn off previous and interrupt
   i = 4
   CALL zstcma(i, i0)
   i = 16
   CALL zstcma(i, i0)
   !PRH      IF (VORQ .NE. 3) GO TO 10

   IF (open == 1) THEN
      !       close summary output file
      delfg = 0
      CALL qfclos(outfl, delfg)
   END IF

END SUBROUTINE prwmtm


SUBROUTINE prwmtc(Messfl, Sclu, Wdmsfl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Wdmsfl
   !
   ! Local variable declarations
   !
   INTEGER :: ans, cnum, copyfg, dlen, dsnfg, gpflg, i, i0, i1, inum, iret, j, k, lcopfg, len, &
         & ntype, nwdmfl, resp, retcod, rnum, sdsfrc, sdsn, sgrp, slen, tdsfrc, tdsn, trdtfg, &
         & updt, uptfl, xwdmsf
   CHARACTER(1) :: blnk
   INTEGER, DIMENSION(6) :: cedat, csdat, erdat, sedat, ssdat, tdat, tedat, tsdat
   INTEGER, DIMENSION(3) :: cval
   INTEGER, DIMENSION(8) :: ival
   REAL, DIMENSION(1000) :: rval
   CHARACTER(1), DIMENSION(80) :: tbuff
   CHARACTER(1), DIMENSION(60) :: tbuff2
   INTEGER, EXTERNAL :: timchk
   CHARACTER(25) :: wndnam
   EXTERNAL chrchr, datchk, datesq, intchr, pmxcnw, pmxtxi, prntxt, prterr, qfclos, qfopen, qresp, &
         & qrespm, timadd, wdatcp, wddscl, wtdscu, wtfndt, zgtret, zipc, zmnsst, zstcma, zwnset
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     copies an existing WDM timeseries dataset
   !     into a new one, with optional updates

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     SCLU   - cluster number on message file
   !     WDMSFL - Fortran unit number of WDM file

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   blnk = " "
   dlen = 6
   slen = 60
   sdsn = -999
   tdsn = -999
   retcod = 0
   lcopfg = 0
   dsnfg = 0
   copyfg = 0
   uptfl = 0

   !       do main copy menu
   100 sgrp = 20
   CALL qresp(Messfl, Sclu, sgrp, resp)

   !       allow previous command
   i = 4
   CALL zstcma(i, i1)

   SELECT CASE (resp)
   CASE (1)
   CASE (2)

      !         specify dates to copy
      IF (dsnfg == 1) THEN
         Loop_1_1: DO
            !           source and target data sets have been properly specified
            retcod = 0
            !             what period do we copy?
            wndnam = "Period (DTCP)"
            CALL zwnset(wndnam)
            CALL datesq(dlen, csdat, cedat)

            !             date errors

            IF (trdtfg == 1 .AND. timchk(csdat, tedat) == 1) THEN
               !               target data ends after start of copy, cant overwrite
               retcod = 23
               CALL pmxcnw(Messfl, Sclu, retcod, i1, i1, -i1, j)
               CALL wdatcp(tedat, csdat)
            ELSE IF (timchk(csdat, ssdat) == 1) THEN
               !               source data starts after start of copy
               retcod = 24
               CALL pmxcnw(Messfl, Sclu, retcod, i1, i1, -i1, j)
               CALL wdatcp(ssdat, csdat)
            ELSE IF (timchk(cedat, sedat) == -1) THEN
               !               source data ends before end of copy
               retcod = 25
               CALL pmxcnw(Messfl, Sclu, retcod, i1, i1, -i1, j)
               CALL wdatcp(sedat, cedat)
            ELSE IF (trdtfg == 1 .AND. timchk(csdat, tsdat) == 1) THEN
               !               target data present after start of copy
               retcod = 26
               CALL pmxcnw(Messfl, Sclu, retcod, i1, i1, -i1, j)
               CALL wdatcp(tedat, csdat)
            END IF
            ans = 2
            IF (retcod/=0) THEN
               !               ask if we should try again, save problem message
               CALL zmnsst
               sgrp = 27
               CALL qresp(Messfl, Sclu, sgrp, ans)
               !               get user exit command value
               CALL zgtret(iret)
            END IF
            IF (ans/=1 .AND. iret/=2) EXIT Loop_1_1
         END DO Loop_1_1
      ELSE
         !           data sets not yet specified, select Datasets option
         sgrp = 35
         CALL prntxt(Messfl, Sclu, sgrp)
      END IF
      GOTO 200
   CASE (3)
      DO

         !         specify source for updating values
         !           back here on previous from 2nd update screen
         sgrp = 36
         CALL qresp(Messfl, Sclu, sgrp, updt)
         !           get user exit command value
         CALL zgtret(iret)
         IF (iret == 1) THEN
            !             user wants to continue
            IF (uptfl > 0) THEN
               !               user changing source of updates, close old update file
               CALL qfclos(uptfl, i0)
               uptfl = 0
            END IF
            IF (updt == 1) THEN
               !               get file containing data value updates
               sgrp = 28
               CALL qfopen(Messfl, Sclu, sgrp, uptfl, retcod)
            ELSE IF (updt == 2) THEN
               sgrp = 29
               CALL qfopen(Messfl, Sclu, sgrp, uptfl, retcod)
               IF (retcod == 0) THEN
                  !                 fill in new file
                  inum = 8
                  rnum = 1
                  cnum = 1
                  ival(8) = 1
                  ival(1) = 0
                  rval(1) = -999.0
                  cval(1) = 4
                  !                 copy starting date
                  CALL wdatcp(csdat, tdat)
                  !                 initialize buffer
                  CALL zipc(slen + 20, blnk, tbuff)
                  !                 allow interrupt command
                  i = 16
                  CALL zstcma(i, i1)
                  Loop_2_2: DO

                     !                   loop to get and write updates
                     CALL wdatcp(tdat, ival(2))
                     sgrp = 30
                     CALL qrespm(Messfl, Sclu, sgrp, inum, rnum, cnum, ival, rval, cval, tbuff)
                     !                   get user exit command value
                     CALL zgtret(iret)
                     !                     user set year to 0, so no more processing
                     IF (ival(2) <= 0) iret = 7
                     IF (timchk(ival(2), cedat) <= 0) THEN
                        !                     reached end of copy period
                        iret = 7
                        sgrp = 39
                        CALL prntxt(Messfl, Sclu, sgrp)
                     END IF
                     IF (iret == 1) THEN
                        !                     user wants to continue, check dates
                        CALL datchk(ival(2), erdat)
                        DO k = 1, 6
                           IF (erdat(k) > 0) retcod = erdat(k)
                        END DO
                        IF (retcod/=0) THEN
                           !                       bad date format
                           sgrp = 31
                           CALL prntxt(Messfl, Sclu, sgrp)
                           retcod = 0
                        ELSE IF (timchk(tdat, ival(2)) == -1) THEN
                           !                       dates not in order
                           sgrp = 32
                           CALL prntxt(Messfl, Sclu, sgrp)
                        ELSE
                           !                       fill in buffer to write to scratch file
                           CALL zipc(slen, blnk, tbuff2)
                           !                       use numeric equivalent for time units
                           !                       write (99,*) 'CVAL',CVAL
                           CALL intchr(cval(1), cval(3), i0, i, tbuff(cval(2)))
                           len = 34
                           CALL chrchr(len, tbuff(19), tbuff2(1))
                           len = 11
                           CALL chrchr(len, tbuff(1), tbuff2(35))
                           len = 7
                           CALL chrchr(len, tbuff(12), tbuff2(46))
                           !                       write (99,*) 'TBUFF,TBUFF2,SLEN,UPTFL',SLEN,UPTFL
                           !                       write (99,*) TBUFF
                           !                       write (99,*) TBUFF2
                           !                       write update to file
                           WRITE(uptfl, 99001) tbuff2

                           !     + + + OUTPUT FORMATS + + +
                           99001 FORMAT(60A1)
                           !                       add time
                           CALL timadd(ival(2), cval(1), ival(8), i1, tdat)
                        END IF
                     END IF
                     IF (iret/=1) THEN
                        !                 force complete write of scratch file
                        ENDFILE uptfl
                        REWIND uptfl
                        !                 turn off interrupt command
                        i = 16
                        CALL zstcma(i, i0)
                        EXIT Loop_2_2
                     END IF
                  END DO Loop_2_2
               END IF
            END IF
         END IF
         IF (iret/=2) GOTO 200
      END DO
   CASE (4)

      !         perform copy function
      IF (dsnfg == 1) THEN
         !           dsns specified, ok to try copy
         sgrp = 33
         CALL pmxcnw(Messfl, Sclu, sgrp, i1, i1, i1, j)

         IF (lcopfg == 1) THEN
            !             target data set does not exist, copy label from source
            !             default to same wdm file and data set type
            nwdmfl = Wdmsfl
            ntype = 0
            CALL wddscl(Wdmsfl, sdsn, nwdmfl, tdsn, ntype, retcod)
         END IF
         xwdmsf = Wdmsfl
         rnum = 1000
         CALL wtdscu(xwdmsf, sdsn, Wdmsfl, tdsn, uptfl, csdat, cedat, rnum, rval, retcod)
         !           copy complete
         sgrp = 34
         CALL pmxtxi(Messfl, Sclu, sgrp, i1, -i1, i0, i1, retcod)
         !           set flag indicating copy is complete
         copyfg = 1
      ELSE
         !           data sets not yet specified, cant do copy
         sgrp = 38
         CALL prntxt(Messfl, Sclu, sgrp)
         resp = 1
      END IF
      GOTO 200
   CASE (5)

      !         return to values screen
      IF (dsnfg == 1 .AND. copyfg == 0) THEN
         !           datasets specified, but copy not performed, sure you want to return
         sgrp = 37
         resp = 2
         CALL qresp(Messfl, Sclu, sgrp, resp)
         !           get user exit command value
         CALL zgtret(iret)
         IF (resp == 1 .AND. iret == 1) THEN
            !             yes, get me outta here
            resp = 5
         ELSE
            !             no, dont return, let me try again
            resp = 4
         END IF
      END IF
      GOTO 200
   END SELECT

   !         specify source and target DSNs
   inum = 2
   rnum = 1
   cnum = 1
   Loop_1_3: DO
      !           back here on previous from problem with specified data sets
      ival(1) = sdsn
      ival(2) = tdsn
      sgrp = 21
      CALL qrespm(Messfl, Sclu, sgrp, inum, rnum, cnum, ival, rval, cval, tbuff)
      !           get user exit command value
      CALL zgtret(iret)
      IF (iret == 1) THEN
         !             user wants to continue
         sdsn = ival(1)
         tdsn = ival(2)
         IF (sdsn > 0 .AND. tdsn > 0) THEN
            !               get information on source data set
            gpflg = 1
            CALL wtfndt(Wdmsfl, sdsn, gpflg, sdsfrc, ssdat, sedat, retcod)
            IF (retcod/=0) THEN
               !                 check for no data return code
               wndnam = "Datasets (DTCD) Problem"
               CALL prterr(Messfl, wndnam, retcod)
               sdsn = -999
               dsnfg = 0
            END IF
         ELSE
            retcod = 1
            dsnfg = 0
         END IF
      END IF
      IF (retcod == 0 .AND. iret == 1) THEN
         !             get information on target data set
         gpflg = 2
         CALL wtfndt(Wdmsfl, tdsn, gpflg, tdsfrc, tsdat, tedat, retcod)
         IF (retcod == -81) THEN
            !               target dsn does not exist, copy source label(1-yes,2-no)
            sgrp = 22
            CALL qresp(Messfl, Sclu, sgrp, lcopfg)
            !               get user exit command value
            CALL zgtret(iret)
            IF (iret == 1) THEN
               !                 user wants to continue
               IF (lcopfg == 2) THEN
                  !                   user does not want to copy source label
                  tdsn = -999
                  dsnfg = 0
               ELSE
                  !                   copy source when copy is performed
                  !                   set flag indicating data sets properly defined
                  dsnfg = 1
                  !                   may be new set of data sets, reset not copied flag
                  copyfg = 0
               END IF
            END IF
         ELSE IF (retcod == -6) THEN
            !               no data in file
            trdtfg = 0
            retcod = 0
            dsnfg = 1
            !               may be new set of data sets, reset not copied flag
            copyfg = 0
         ELSE IF (retcod/=0) THEN
            !               other problem with target data set
            wndnam = "Datasets (DTCD) Problem"
            CALL prterr(Messfl, wndnam, retcod)
            !               get user exit command value
            CALL zgtret(iret)
            tdsn = -999
            dsnfg = 0
         ELSE
            !               target dsn exists and contains data
            trdtfg = 1
            dsnfg = 1
            !               may be new set of data sets, reset not copied flag
            copyfg = 0
         END IF
      ELSE IF (retcod == 0) THEN
         !             user selected previous screen, reset IRET to exit loop
         iret = 1
      END IF
      IF (iret/=2) THEN
         IF (dsnfg == 1) THEN
            !           source/target data sets defined, copy start/end dates to copy dates
            CALL wdatcp(ssdat, csdat)
            CALL wdatcp(sedat, cedat)
         END IF
         EXIT Loop_1_3
      END IF
   END DO Loop_1_3

   !       turn off previous command
   200 i = 4
   CALL zstcma(i, i0)

   IF (resp/=5) GOTO 100

   !       close update file
   IF (uptfl/=0) CALL qfclos(uptfl, i0)

END SUBROUTINE prwmtc


SUBROUTINE prwmtd(Messfl, Sclu, Wdmsfl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Wdmsfl
   !
   ! Local variable declarations
   !
   INTEGER :: allflg, ans, chk, dsfrec, dsn, gpflg, i, i0, i1, i6, iret, retcod, sgrp
   INTEGER, DIMENSION(6) :: datdel, datend, datstr
   INTEGER, DIMENSION(6), SAVE :: datmax, datmin
   INTEGER, EXTERNAL :: timchk
   CHARACTER(22) :: wndnam
   EXTERNAL pmxcnw, prntxi, prntxt, prterr, q1edit, q1init, qgeti, qresp, qrespi, qscsti, qseti, &
         & tsbclr, wdatcp, wtddel, wtfndt, zgtret, zmnsst, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Delete part of data in an existing WDM timeseries dataset.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     SCLU   - cluster number on message file
   !     WDMSFL - Fortran unit number of WDM file

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIIALIZATIONS + + +
   DATA datmin/0, 1, 1, 0, 0, 0/
   DATA datmax/0, 12, 31, 24, 59, 59/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i6 = 6
   gpflg = 2
   retcod = 0
   !     allow previous and interrupt
   i = 4
   CALL zstcma(i, i1)
   i = 16
   CALL zstcma(i, i1)
   Loop_1_2: DO

      !       which dsn (0 to quit)?
      dsn = -999
      sgrp = 41
      CALL qrespi(Messfl, Sclu, sgrp, dsn)
      !       get user exit command value
      CALL zgtret(iret)

      IF (dsn > 0 .AND. iret == 1) THEN
         !         check existance of dsn, get start and end dates
         CALL wtfndt(Wdmsfl, dsn, gpflg, dsfrec, datstr, datend, retcod)
         IF (retcod/=0) THEN
            !           problem with dsn
            wndnam = "Delete (DTD) Problem"
            CALL prterr(Messfl, wndnam, retcod)
         ELSE
            Loop_2_1: DO
               !           specify date to begin deleting
               !             back here on previous from 3rd screen, init screen
               sgrp = 42
               CALL q1init(Messfl, Sclu, sgrp)
               !             determine min/max for start year based on available data
               CALL wdatcp(datend, datdel)
               datmin(1) = datstr(1)
               datmax(1) = datend(1)
               !             set min/max/default based on period of record for data set
               CALL qscsti(i6, i1, datmin, datmax, datdel)
               !             set current values for data fields
               CALL qseti(i6, datdel)
               !             perform editing of date to begin deleting
               CALL q1edit(iret)

               IF (iret == 1) THEN
                  !               user wants to continue, get edited values
                  CALL qgeti(i6, datdel)
                  !               check against start date
                  chk = timchk(datstr, datdel)
                  IF (chk <= 0) THEN
                     !                 date preceeds start date, all data will be deleted
                     CALL wdatcp(datstr, datdel)
                     allflg = 1
                  ELSE
                     !                 not all data to be deleted
                     allflg = 0
                  END IF
               ELSE IF (iret == 2) THEN
                  !               user wants previous screen (specify DSN number)
                  iret = -1
               END IF

               IF (retcod == 0 .AND. iret == 1) THEN
                  !               check end date
                  chk = timchk(datdel, datend)
                  IF (chk <= 0) THEN
                     !                 no data to delete
                     sgrp = 43
                     CALL prntxt(Messfl, Sclu, sgrp)
                     retcod = 2
                  ELSE
                     !                 some data to delete
                     IF (allflg == 1) THEN
                        !                   in fact, all data will be deleted
                        sgrp = 44
                        CALL pmxcnw(Messfl, Sclu, sgrp, i1, i1, -i1, i)
                        !                   save this message for the upcoming menu
                        CALL zmnsst
                     END IF
                     !                 are you sure? (1-Yes,2-No)
                     sgrp = 45
                     CALL qresp(Messfl, Sclu, sgrp, ans)
                     !                   cancel deletion
                     IF (ans == 2) retcod = 3
                  END IF
                  !               get user exit command value
                  CALL zgtret(iret)
               END IF
               IF (iret/=2) EXIT Loop_2_1
            END DO Loop_2_1
         END IF

         IF (retcod/=0) THEN
            !           delete aborted
            sgrp = 46
            CALL prntxi(Messfl, Sclu, sgrp, retcod)
         ELSE IF (iret == 1) THEN
            !           do delete
            CALL wtddel(Wdmsfl, dsn, datdel, allflg, retcod)
            !           clear modified data from time-series buffer
            CALL tsbclr(Wdmsfl, dsn)
            sgrp = 47
            CALL prntxi(Messfl, Sclu, sgrp, retcod)
         END IF
      END IF

      IF (.NOT.((dsn > 0 .OR. iret == -1) .AND. iret/=7)) THEN

         !     turn off previous and interrupt
         i = 4
         CALL zstcma(i, i0)
         i = 16
         CALL zstcma(i, i0)
         EXIT Loop_1_2
      END IF
   END DO Loop_1_2

END SUBROUTINE prwmtd


SUBROUTINE prwmta(Messfl, Sclu, Wdmsfl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MXB = 512
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Wdmsfl
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(80) :: buf
   INTEGER, SAVE :: cnum, inum, rnum
   INTEGER :: datlen, dsdelt, dsfrc, dsn, dstyp, dtovwr, flg, grcnt, i, i0, i1, iret, nval, qflg, &
         & retcod, saind, salen, sgrp, tunits
   INTEGER, DIMENSION(6) :: edatim, err, sdatim
   INTEGER, DIMENSION(9) :: ival
   REAL, DIMENSION(MXB) :: obuff
   REAL, DIMENSION(1) :: rval
   INTEGER, DIMENSION(1, 3) :: tu
   CHARACTER(23) :: wndnam
   EXTERNAL ckdate, cktstu, copyi, datchk, prntxt, prterr, qrespi, qrespm, qrspra, timcvt, wdbsgi, &
         & wdscha, wdtput, wtfndt, zgtret, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine adds data to a WDM file.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     SCLU   - cluster number on message file
   !     WDMSFL - Fortran unit number of WDM file

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA inum, rnum, cnum/9, 1, 1/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   nval = -999
   qflg = -999
   !     allow previous and interrupt
   i = 4
   CALL zstcma(i, i1)
   i = 16
   CALL zstcma(i, i1)
   dsn = 0

   !       back here on previous from 1st Add screen, which dataset?
   !myg    use GRP 73 which does not tell user to enter 0 for dsn in order to
   !myg    return to Timeseries screen; entering 0 doesn't work--should it?
   100 sgrp = 73
   !myg    SGRP= 51
   CALL qrespi(Messfl, Sclu, sgrp, dsn)
   !       get user exit command value
   CALL zgtret(iret)
   IF (iret == 1) THEN
      !         user wants to continue, check validity of data set
      i = 2
      dstyp = 1
      CALL wdscha(Wdmsfl, dsn, dstyp, i, dsfrc, grcnt, retcod)
      IF (retcod == 0) THEN
         !           good data set, check for dates
         CALL wtfndt(Wdmsfl, dsn, i1, dsfrc, sdatim, edatim, retcod)
         IF (retcod/=0) THEN
            !             use base year, month,day
            salen = 1
            saind = 27
            CALL wdbsgi(Wdmsfl, dsn, saind, salen, edatim(1), retcod)
            IF (retcod/=0) edatim(1) = 1900
            salen = 1
            saind = 28
            CALL wdbsgi(Wdmsfl, dsn, saind, salen, edatim(2), retcod)
            IF (retcod/=0) edatim(2) = 1
            salen = 1
            saind = 29
            CALL wdbsgi(Wdmsfl, dsn, saind, salen, edatim(3), retcod)
            IF (retcod/=0) edatim(3) = 1
            salen = 1
            saind = 30
            CALL wdbsgi(Wdmsfl, dsn, saind, salen, edatim(4), retcod)
            IF (retcod/=0) edatim(4) = 0
            edatim(5) = 0
            edatim(6) = 0
            retcod = 0
         END IF
         !           get time step
         salen = 1
         saind = 33
         CALL wdbsgi(Wdmsfl, dsn, saind, salen, dsdelt, retcod)
         !             assign default time step
         IF (retcod/=0) dsdelt = 1
         saind = 17
         CALL wdbsgi(Wdmsfl, dsn, saind, salen, tunits, retcod)
      END IF
      IF (retcod/=0) THEN
         !           big problem with data set
         wndnam = "Add - 1 (DTA) Problem"
         CALL prterr(Messfl, wndnam, retcod)
         !           get user exit command value
         CALL zgtret(iret)
         !             process continue the same as interrupt
         IF (iret == 1) iret = 7
      END IF
   END IF

   IF (iret == 1) THEN
      !         user wants to continue
      datlen = 6
      CALL copyi(datlen, edatim, sdatim)
      CALL timcvt(sdatim)

      !         get start date, number of values, quality code, time step, time units
      !           back here on previous from data values screen
      150 CALL copyi(datlen, sdatim, ival)
      ival(7) = nval
      ival(8) = qflg
      ival(9) = dsdelt
      tu(1, 1) = tunits
      Loop_1_1: DO
         !             back here on back values entered
         sgrp = 52
         CALL qrespm(Messfl, Sclu, sgrp, inum, rnum, cnum, ival, rval, tu, buf)
         !             get user exit command value
         CALL zgtret(iret)
         IF (iret == 1) THEN
            !               user wants to continue
            flg = 0
            sgrp = 0
            !               check validity of date entered
            CALL datchk(ival, err)
            DO i = 1, datlen
               IF (err(i)/=0) THEN
                  !                   problem with date
                  flg = 1
                  sgrp = 55
               END IF
            END DO
            IF (flg == 0) THEN
               !                 make sure specified starting date
               !                 is after end of current data
               CALL ckdate(ival, edatim, flg)
               !                   date to start adding is not after curren end of data
               IF (flg <= 0) sgrp = 54
            END IF
            IF (flg == 0) THEN
               !                 check time step and units
               wndnam = "Add - 2 (DTA) Problem"
               CALL cktstu(ival(9), tu(1, 1), i1, wndnam, flg)
            END IF
            IF (flg/=0 .AND. sgrp/=0) THEN
               !                 had problem, display message
               CALL prntxt(Messfl, Sclu, sgrp)
               !                 get user exit command value
               CALL zgtret(iret)
               !                   user not interrupting, back to dates screen
               IF (iret/=7) iret = 1
            ELSE
               !                 flag may have been set to non-zero, but was not a problem
               flg = 0
            END IF
         END IF
         IF (flg == 0 .OR. iret/=1) THEN
            IF (iret == 1) THEN
               !             user continuing
               CALL copyi(datlen, ival, sdatim)
               nval = ival(7)
               qflg = ival(8)
               dsdelt = ival(9)
               tunits = tu(1, 1)

               !             fill array with input from terminal
               sgrp = 53
               CALL qrspra(Messfl, Sclu, sgrp, MXB, i1, nval, obuff)
               !             get user exit command value
               CALL zgtret(iret)
               IF (iret == 1) THEN
                  !               user wants to continue, add values to wdm
                  dtovwr = 0
                  CALL wdtput(Wdmsfl, dsn, dsdelt, sdatim, nval, dtovwr, qflg, tunits, obuff, &
                        & retcod)
                  IF (retcod/=0) THEN
                     !                 problem writing to data set
                     wndnam = "Add - 3 (DTA) Problem"
                     CALL prterr(Messfl, wndnam, retcod)
                  END IF
               END IF
            ELSE IF (iret == 2) THEN
               !             back to 1st screen
               iret = 1
            END IF
            IF (iret/=2) EXIT Loop_1_1
            GOTO 150
         END IF
      END DO Loop_1_1
   END IF
   IF (iret == 1) GOTO 100

   !     turn off previous command
   i = 4
   CALL zstcma(i, i0)
   i = 16
   CALL zstcma(i, i0)

END SUBROUTINE prwmta

SUBROUTINE tscmpr(Messfl, Wdmfl, Igr, Selfg, Pthnam, Dsncnt, Dsnbmx, Dsnbuf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dsnbmx
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmfl
   INTEGER, INTENT(IN) :: Igr
   INTEGER, INTENT(IN) :: Selfg
   CHARACTER(8), INTENT(IN), DIMENSION(1) :: Pthnam
   INTEGER, INTENT(INOUT) :: Dsncnt
   INTEGER, INTENT(INOUT), DIMENSION(Dsnbmx) :: Dsnbuf
   !
   ! Local variable declarations
   !
   REAL, DIMENSION(2) :: badval, bound, rval
   CHARACTER(1) :: blnk
   INTEGER :: delfg, fout, i, i0, i1, i2, i3, i64, iplot, iret, iret2, iscn, nci, optc, precfg, &
         & retcod, sclu, sgrp, tstufg
   CHARACTER(64) :: flname
   INTEGER, DIMENSION(1) :: iar
   REAL, DIMENSION(35) :: iclass
   INTEGER, DIMENSION(35) :: ival
   CHARACTER(8) :: lpthnm
   EXTERNAL carvar, chrchr, cvarar, flodr2, getfun, prntxt, prwmse, q1edit, q1init, q2edit, &
         & q2getr, q2init, q2seti, q2setr, qfclos, qgetco, qgeti, qgetop, qgetr, qgtcob, qgtctf, &
         & qresp, qsetco, qseti, qsetop, qsetr, qstcob, qstctf, stclas, stflop, wdbsgr, zgtret, &
         & zipc, zipi, zstcma, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Control the calculation of flow-duration statistics,
   !     flow-duration tables and flow-duration plots when
   !     comparing 2 time series.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMFL  - Fortran unit number of users WDM file
   !     IGR    - graphics available flag
   !              1 - graphics available, 2 - graphics not available
   !     DSNCNT - number of data sets in the buffer
   !     DSNBMX - size of data set buffer
   !     DSNBUF - array of data set numbers to be processed
   !     SELFG  - flag indication if user can select data sets from here
   !     PTHNAM - path chosen to get here

   !     + + + LOCAL VARIABLES   + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   i3 = 3
   i64 = 64
   fout = 0
   flname = "compar.out"
   blnk = " "
   retcod = 0
   i = 35
   CALL zipi(i, i0, ival)
   rval(1) = 0.0
   badval(1) = -999.0
   badval(2) = -999.0

   !     message file cluster used
   sclu = 155
   !     set window path name
   CALL zwnsop(i1, Pthnam)

   !     init output options
   IF (Igr == 1) THEN
      !       init to output graphics
      iplot = 1
   ELSE
      !       graphics not available
      iplot = 0
   END IF
   iscn = 1
   !     init period of record and time step/units flags
   precfg = 1
   tstufg = 1
   !     init to default number of intervals and set classes
   nci = 35
   bound(1) = 1.0
   bound(2) = 10000.0
   CALL stclas(nci, bound, iclass)

   !     set default for compare option
   IF (Selfg == 1) THEN
      !       start with Select
      optc = 6
   ELSE
      !       start with Output
      optc = 2
   END IF
   !       do main compare menu
   100 IF (Selfg == 1) THEN
      !         optc:1-Return,2-Output,3-Define,4-Class,5-Analyze,6-Select
      sgrp = 1
   ELSE
      !         optc:1-Return,2-Output,3-Define,4-Class,5-Analyze
      sgrp = 50
   END IF
   CALL qresp(Messfl, sclu, sgrp, optc)

   !       allow previous
   i = 4
   CALL zstcma(i, i1)

   SELECT CASE (optc)
   CASE (1)
      GOTO 400
   CASE (2)
      DO

         !         modify output options
         !           return here on oops
         !           iplot: 0-No,1-LogProg,2-ArithProb,3-LogArith,4-Arith,Arith
         !           iscn:  1-Yes,2-No
         sgrp = 2
         CALL q1init(Messfl, sclu, sgrp)
         CALL qstctf(i1, i64, flname)
         iplot = iplot + 1
         CALL qstcob(i1, i2, iplot)
         CALL qstcob(i1, i3, iscn)
         CALL q1edit(iret)
         IF (iret == 1) THEN
            !             user wants to continue
            CALL qgtcob(i1, i2, iplot)
            iplot = iplot - 1
            CALL qgtcob(i1, i3, iscn)
            CALL qgtctf(i1, i64, flname)
            sgrp = 3
            CALL stflop(Messfl, sclu, sgrp, fout, flname, retcod)
         ELSE
            !             user wants back to main compare menu
            iret = 1
         END IF
         IF (iret/=2) THEN

            !         turn off previous command
            i = 4
            CALL zstcma(i, i0)
            IF (iplot >= 1 .AND. Igr == 2) THEN
               !           user wants graphics, but it is not available
               sgrp = 25
               CALL prntxt(Messfl, sclu, sgrp)
               iplot = 0
            END IF
            optc = 3
            GOTO 400
         END IF
      END DO
   CASE (3)

      !         get time period, step, and missing value indicator
      IF (Dsncnt >= 2) THEN
         !           assume currently selected data sets will be used
         i = 32
         CALL wdbsgr(Wdmfl, Dsnbuf(1), i, i1, badval(1), retcod)
         CALL wdbsgr(Wdmfl, Dsnbuf(2), i, i1, badval(2), retcod)
      END IF
      GOTO 200
   CASE (4)
      GOTO 300
   CASE (5)

      !         do analysis
      IF (Dsncnt <= 0) THEN
         !           nothing to analyze
         sgrp = 19
         CALL prntxt(Messfl, sclu, sgrp)
      ELSE IF (mod(Dsncnt, 2)/=0) THEN
         !           must have even number of stations
         Dsncnt = Dsncnt - 1
         sgrp = 43
         CALL prntxt(Messfl, sclu, sgrp)
      ELSE
         !           data sets to analyze
         IF (fout == 0) THEN
            !             open default output file
            CALL getfun(i1, fout)
            flname = "compar.out"
            OPEN(UNIT = fout, FILE=flname, STATUS="UNKNOWN")
         END IF
         CALL flodr2(Messfl, sclu, Wdmfl, Dsncnt, Dsnbuf, iplot, iscn, nci, iclass, precfg, &
               & tstufg, fout, Pthnam, Selfg, badval)
      END IF
      !         turn off previous command
      i = 4
      CALL zstcma(i, i0)
      optc = 2

      !         all done
      GOTO 400
   CASE (6)
   END SELECT
   !         select data sets to analyze
   lpthnm = "SC      "
   CALL prwmse(Messfl, Wdmfl, Dsnbmx, lpthnm, Dsnbuf, Dsncnt)
   IF (mod(Dsncnt, 2)/=0) THEN
      !           must have even number of stations
      Dsncnt = Dsncnt - 1
      sgrp = 43
      CALL prntxt(Messfl, sclu, sgrp)
   END IF
   !         turn off previous command
   i = 4
   CALL zstcma(i, i0)
   !         reset window path name
   CALL zwnsop(i1, Pthnam)
   optc = 2
   GOTO 400
   200 iret2 = 1
   sgrp = 5
   CALL q1init(Messfl, sclu, sgrp)
   i = 2
   ival(1) = precfg
   ival(2) = tstufg
   CALL qsetco(i, ival)
   CALL qsetr(i, badval)
   CALL q1edit(iret)
   IF (iret == 1) THEN
      !             user wants to continue
      CALL qgetco(i, ival)
      precfg = ival(1)
      tstufg = ival(2)
      CALL qgetr(i, rval)
      IF (abs(rval(1)) > 0.0000001 .AND. abs(rval(2)) > 0.0000001) THEN
         !               no problem with 0.0 missing value
         badval(1) = rval(1)
         badval(2) = rval(2)
      ELSE
         Loop_1_1: DO
            !               potential problem with zero tsfill, are you sure?
            sgrp = 6
            CALL q1init(Messfl, sclu, sgrp)
            CALL qsetr(i, rval)
            CALL q1edit(iret2)
            !                   user wants to continue, get missing values
            IF (iret2 == 1) CALL qgetr(i, badval)
            IF (iret2/=-1) EXIT Loop_1_1
         END DO Loop_1_1
      END IF
   END IF
   !           turn off previous command
   i = 4
   CALL zstcma(i, i0)
   IF (iret == -1 .OR. iret2 == 2) GOTO 200
   optc = 4
   GOTO 400

   !         class intervals
   300 iret2 = 1
   sgrp = 8
   CALL q1init(Messfl, sclu, sgrp)
   !           set option
   iar(1) = 1
   CALL qsetop(i1, i1, iar, iar, iar)
   CALL qsetr(i2, bound)
   CALL qseti(i1, [nci])
   CALL q1edit(iret)
   IF (iret == 1) THEN
      !             user wants to continue, Class opt: 1-Standard,2-Specify
      CALL qgetop(i1, iar)
      IF (iar(1) == 1) THEN
         !               Standard class, get lower and upper bounds, set no classes
         CALL qgetr(i2, bound)
         nci = 35
         !               set up class intervals
         CALL stclas(nci, bound, iclass)
      ELSE
         !               Specified class intervals, get no. of classes
         CALL qgeti(i1, nci)
         !               set index numbers, get classes
         DO i = 1, nci
            ival(i) = i
         END DO
         Loop_1_2: DO
            sgrp = 9
            CALL q2init(Messfl, sclu, sgrp)
            CALL q2setr(i1, nci, iclass)
            CALL q2seti(i1, nci, ival)
            CALL q2edit(nci, iret2)
            !                   user wants to continue, get classes
            IF (iret2 == 1) CALL q2getr(i1, nci, iclass)
            IF (iret2/=-1) EXIT Loop_1_2
         END DO Loop_1_2
      END IF
   END IF
   IF (iret == -1 .OR. iret2 == 2) GOTO 300
   !         turn off previous command
   i = 4
   CALL zstcma(i, i0)
   optc = 5

   !       turn off previous
   400 i = 4
   CALL zstcma(i, i0)

   IF (optc/=1) GOTO 100

   !     close files
   delfg = 0
   CALL qfclos(fout, delfg)

END SUBROUTINE tscmpr


SUBROUTINE flodr2(Messfl, Sclu, Wdmfl, Dsncnt, Dsn, Iplot, Iscn, Nci, Iclass, Precfg, Tstufg, &
      & Fout, Pthnam, Selfg, Badval)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Dsncnt
   INTEGER :: Nci
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Wdmfl
   INTEGER, DIMENSION(Dsncnt) :: Dsn
   INTEGER :: Iplot
   INTEGER, INTENT(IN) :: Iscn
   REAL, DIMENSION(Nci) :: Iclass
   INTEGER, INTENT(INOUT) :: Precfg
   INTEGER, INTENT(IN) :: Tstufg
   INTEGER :: Fout
   CHARACTER(8), DIMENSION(1) :: Pthnam
   INTEGER :: Selfg
   REAL, DIMENSION(2) :: Badval
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: blnk
   INTEGER :: cmptyp, cnum, corm, dtran, errflg, grpflg, i, i0, i1, i12, i2, i20, i6, i8, i80, &
         & iclos, inum, iret, iwait, iwrt, ixtyp, j, ldevcd, ldevty, len, maxl, n, nj, resp, &
         & retcod, rnum, saind, salen, sclux, scnfg, sgrp, tnum, tstep, tunits, wndflg, wsid, &
         & xtyp, za, zab, zanb, zb, zbna
   REAL, DIMENSION(35) :: cpcta, cpctb
   CHARACTER(1), DIMENSION(12, 2), SAVE :: ctitl
   INTEGER, DIMENSION(2, 3) :: cval
   CHARACTER(1), DIMENSION(80) :: cxlab, tbuff
   INTEGER, DIMENSION(6) :: edatim, sdatim
   INTEGER, DIMENSION(8) :: etot
   INTEGER, DIMENSION(7), SAVE :: ichk
   INTEGER, DIMENSION(13) :: ival
   CHARACTER(1), DIMENSION(20, 2) :: lbc
   CHARACTER(20) :: lbc20
   CHARACTER(1), DIMENSION(80, 2) :: ltitle
   REAL, DIMENSION(8) :: rval
   REAL :: stest, tbias, tpbias, tpdif, tpdif2, tsdif, tsdif2
   INTEGER, DIMENSION(12) :: temp
   CHARACTER(8), DIMENSION(2) :: wndnam
   INTEGER, EXTERNAL :: zlntxt
   EXTERNAL anprgt, chrchr, ckdate, copyi, cvarar, dsinfo, gettxt, ggatxb, gplbxb, grfcpr, grfdit, &
         & mktitl, pdnplt, pltone, pmxcnw, pmxtxi, prntxi, prntxt, proplt, pstupw, q1edit, &
         & q1init, qresp, qrespm, qseti, qsetr, tscbat, wdbsgi, wtdate, zgtret, zipc, zmnsst, &
         & zstcma, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine calculates flow-duration statistics and prints
   !     the flow-duration table and calls routine to plot the flow-
   !     duration data for use in comparing 2 time series.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     SCLU   - cluster number on message file
   !     WDMFL  - Fortran unit number for input direct access file
   !     DSNCNT - count of data sets
   !     DSN    - array of data-set numbers for analysis
   !     IPLOT  - plotting flag, 0- dont plot, 1- log-normal,
   !              2- arith-normal, 3- log-arith, 4- arith-log
   !     ISCN   - results to screen flag, 1-do, 2-don't
   !     NCI    - number of class intervals
   !     iCLASS  - array of class interval values
   !     PRECFG - indicates how to determine period of record
   !              1 - use full period of record
   !              2 - use common period of record
   !              3 - user will specify period for each data set
   !     TSTUFG - indicates how to determine time step/units
   !              1 - use data set values
   !              2 - allow user to specify time step/units
   !     FOUT   - Fortran unit number of output file
   !     PTHNAM - path chosen to get here
   !     SELFG  - select data sets flag, if 1 user can select data sets
   !              and values are assumed to be simulated/observed
   !     BADVAL - array containing value recognized as missing for
   !              each of the time series

   !     + + + LOCAL VARIABLES   + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS   + + +
   DATA ctitl/"S", "i", "m", "u", "l", "a", "t", "e", "d", " ", "-", " ", "O", "b", "s", "e", "r", &
         &"v", "e", "d", " ", " ", "-", " "/
   DATA ichk/1, 2, 1, 1, 1, 1, 1/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   i6 = 6
   i8 = 8
   i12 = 12
   i20 = 20
   i80 = 80

   blnk = " "
   dtran = 1
   errflg = 0
   retcod = 0
   maxl = 10
   scnfg = 1
   iwrt = 0
   !     build window names
   wndnam(1) = "Modify  "
   wndnam(2) = Pthnam(1)(1:zlntxt(Pthnam(1))) // "CAM     "

   !     get computer type
   i = 1
   CALL anprgt(i, cmptyp)

   IF (Precfg == 2) THEN
      !       need to get common time period for analysis
      corm = 1
      CALL wtdate(Wdmfl, Dsncnt, Dsn, corm, sdatim, edatim, retcod)
      IF (retcod == 0) THEN
         Loop_1_1: DO
            !         common period found
            !           back here on bad dates
            errflg = 0
            !           allow previous
            i = 4
            CALL zstcma(i, i1)
            CALL copyi(i6, sdatim, ival)
            CALL copyi(i6, edatim, ival(7))
            inum = 12
            sgrp = 10
            CALL qrespm(Messfl, Sclu, sgrp, inum, i1, i1, ival, rval, cval, tbuff)
            !           get user exit command value
            CALL zgtret(iret)
            IF (iret == 1) THEN
               !             continue
               CALL copyi(i6, ival, sdatim)
               CALL copyi(i6, ival(7), edatim)
               !             check order of dates
               CALL ckdate(sdatim, edatim, errflg)
               IF (errflg > 0) THEN
                  !               dates out of range
                  ival(2) = ival(7)
                  ival(3) = sdatim(1)
                  ival(4) = edatim(1)
                  inum = 4
                  sgrp = 11
                  CALL pmxtxi(Messfl, Sclu, sgrp, i1, i1, i0, i, ival)
               ELSE
                  !               dates are ok
                  errflg = 0
                  !               save dates in temporary variable
                  CALL copyi(i6, sdatim, temp)
                  CALL copyi(i6, edatim, temp(7))
               END IF
            ELSE
               !             user doesnt want to analyze now
               errflg = -1
            END IF
            IF (errflg <= 0) THEN
               !         turn off previous
               i = 4
               CALL zstcma(i, i0)
               EXIT Loop_1_1
            END IF
         END DO Loop_1_1
      ELSE
         !         no common period
         sgrp = 12
         CALL prntxt(Messfl, Sclu, sgrp)
         CALL zgtret(iret)
         IF (iret == 1) THEN
            !           set to use full period
            Precfg = 1
         ELSE
            !           dont do analysis
            errflg = -1
         END IF
      END IF
   END IF

   IF (errflg == 0) THEN
      !       all ok so far

      IF (Iplot >= 1) THEN
         !         initialize common block for graphics; set device type to screen
         ldevty = 1
         CALL grfdit(ldevty)
         !         get device code
         i = 40
         CALL anprgt(i, ldevcd)
      END IF

      DO n = 1, Dsncnt, 2
         !         do analysis for each pair of data sets
         !           had problems on last data set, but ok to try the next one
         IF (retcod < 0) retcod = 0
         IF (retcod == 0) THEN
            !           always continue unless user 'Interrupts' analysis
            IF (Selfg/=1) THEN
               !             make default titles from scen/loc/constit attribs if poss
               CALL mktitl(Wdmfl, Dsn(n), Dsn(n + 1), ltitle)
               CALL chrchr(i20, ltitle(1, 1), lbc(1, 1))
               CALL chrchr(i20, ltitle(1, 2), lbc(1, 2))
            ELSE
               !             use default sim/observed as title
               DO j = 1, 2
                  !               set default title
                  CALL zipc(i80, blnk, ltitle(1, j))
                  CALL chrchr(i12, ctitl(1, j), ltitle(1, j))
                  !               retrieve data for each pair
                  nj = n - 1 + j
                  !               add info about data set
                  len = 80 - 13
                  CALL dsinfo(Wdmfl, Dsn(nj), len, ltitle(13, j))
               END DO
               lbc20 = "Simulated           "
               CALL cvarar(i20, lbc20, i20, lbc(1, 1))
               lbc20 = "Observed            "
               CALL cvarar(i20, lbc20, i20, lbc(1, 2))
            END IF

            IF (Precfg/=2) THEN
               !             get start/end dates from data set
               !             CALL WTFNDT (WDMFL,DSN(N),I1,
               !    O                     J,SDATIM,EDATIM,RETCOD)
               !             need to get common time period for analysis
               corm = 1
               CALL wtdate(Wdmfl, i2, Dsn(n), corm, sdatim, edatim, retcod)
            ELSE
               !             using common period from above, put saved dates back in place
               CALL copyi(i6, temp, sdatim)
               CALL copyi(i6, temp(7), edatim)
            END IF
            grpflg = 0
            IF (Precfg == 3) THEN
               !             user wants to specify dates
               grpflg = 1
               inum = 12
               CALL copyi(i6, sdatim, ival)
               CALL copyi(i6, edatim, ival(7))
            END IF
            !           get time step/units on data set
            salen = 1
            saind = 33
            CALL wdbsgi(Wdmfl, Dsn(n), saind, salen, tstep, retcod)
            IF (retcod == 0) THEN
               !             time step found, now get units
               saind = 17
               CALL wdbsgi(Wdmfl, Dsn(n), saind, salen, tunits, retcod)
            END IF
            IF (Tstufg == 2 .OR. retcod/=0) THEN
               !             user wants (or needs) to specify time step/units
               grpflg = grpflg + 2
               IF (grpflg == 2) THEN
                  !               only need time step/units and transformation type
                  inum = 1
               ELSE
                  !               doing dates too
                  inum = 13
               END IF
               ival(inum) = tstep
               cnum = 2
               cval(1, 1) = tunits
               cval(2, 1) = dtran + 1
            END IF
            IF (grpflg > 0) THEN
               Loop_2_2: DO
                  !             user needs to specify something
                  !               back here on bad date specification
                  errflg = 0
                  !               show which data set
                  sgrp = 13
                  CALL pmxtxi(Messfl, Sclu, sgrp, i1, i1, -i1, i1, Dsn(n))
                  !               save text
                  CALL zmnsst
                  !               allow interrupt
                  i = 16
                  CALL zstcma(i, i1)
                  sgrp = 13 + grpflg
                  CALL qrespm(Messfl, Sclu, sgrp, inum, i1, cnum, ival, rval, cval, tbuff)
                  !               get user exit command value
                  CALL zgtret(iret)
                  IF (iret/=1) THEN
                     !                 user wants out of analysis
                     retcod = 1
                     !                 user wants to continue
                  ELSE IF (grpflg == 2) THEN
                     tstep = ival(1)
                     tunits = cval(1, 1)
                     dtran = cval(2, 1) - 1
                  ELSE
                     CALL copyi(i6, ival, sdatim)
                     CALL copyi(i6, ival(7), edatim)
                     !                   check order of dates
                     CALL ckdate(sdatim, edatim, errflg)
                     IF (errflg > 0) THEN
                        !                     invalid dates
                        sgrp = 17
                        CALL prntxt(Messfl, Sclu, sgrp)
                     END IF
                     IF (grpflg == 3) THEN
                        tstep = ival(13)
                        tunits = cval(1, 1)
                        dtran = cval(2, 1) - 1
                     END IF
                  END IF
                  IF (errflg <= 0) THEN
                     !             turn off interrupt
                     i = 16
                     CALL zstcma(i, i0)
                     EXIT Loop_2_2
                  END IF
               END DO Loop_2_2
            END IF

            IF (retcod == 0) THEN
               !             ok so far, file being read message
               sgrp = 23
               CALL pmxcnw(Messfl, Sclu, sgrp, i1, i1, i1, j)

               !             call routine to do comparison
               CALL tscbat(Wdmfl, Dsncnt, Dsn, n, ltitle, Nci, Iclass, Fout, Selfg, Badval, &
                     & sdatim, edatim, tunits, tstep, dtran, zanb, zb, za, zbna, zab, tnum, &
                     & tsdif, tpdif, tsdif2, tpdif2, tbias, tpbias, stest, etot, cpcta, cpctb, &
                     & retcod)

               IF (retcod/=0) THEN
                  !               error reading file, error code &
                  sgrp = 24
                  CALL prntxi(Messfl, Sclu, sgrp, retcod)
               END IF
               !             print to screen
               rval(1) = tnum
               rval(2) = tsdif
               rval(3) = tpdif
               rval(4) = tsdif2
               rval(5) = tpdif2
               rval(6) = tbias
               rval(7) = tpbias
               rval(8) = stest
               rnum = 8
               sgrp = 40
               IF (Iscn == 1) THEN
                  CALL q1init(Messfl, Sclu, sgrp)
                  CALL qsetr(rnum, rval)
                  CALL q1edit(iret)
               END IF
               IF ((za + zb + zab + zanb + zbna) > 0) THEN
                  !               _____ MEASURED ARE ZERO
                  !               _____ SIMULATED ARE ZERO
                  !               _____ MEASURED ARE ZERO WHEN SIMULATED ARE ZERO
                  !               _____ MEASURED ARE ZERO WHEN SIMULATED ARE NOT ZERO
                  !               _____ MEASURED ARE NOT ZERO WHEN SIMULATED ARE ZERO
                  ival(1) = zb
                  ival(2) = za
                  ival(3) = zab
                  ival(4) = zbna
                  ival(5) = zanb
                  IF (Selfg == 1) THEN
                     !                 use sim/observed wording
                     sgrp = 41
                  ELSE
                     !                 use data set number wording
                     sgrp = 46
                  END IF
                  inum = 5
                  IF (Iscn == 1) CALL pmxtxi(Messfl, Sclu, sgrp, maxl, scnfg, iwrt, inum, ival)
               END IF
               !             write totals to screen
               sgrp = 42
               IF (Iscn == 1) THEN
                  CALL q1init(Messfl, Sclu, sgrp)
                  CALL qseti(i8, etot)
                  CALL q1edit(iret)
               END IF
            END IF

            IF (Iplot >= 1) THEN
               !             do plotting, set defaults
               CALL grfcpr(Messfl, Sclu, Iclass, cpcta, cpctb, ltitle, Nci, Iplot, lbc)
               wsid = 1
               Loop_2_3: DO
                  !               do plotting menu
                  CALL zwnsop(i1, Pthnam)
                  sgrp = 18
                  CALL qresp(Messfl, Sclu, sgrp, resp)
                  IF (resp == 1) THEN
                     !                 modify stuff
                     CALL ggatxb(ixtyp)
                     CALL proplt(Messfl, ichk, wndnam, wndflg)
                     CALL ggatxb(xtyp)
                     IF (ixtyp/=xtyp) THEN
                        !                   user changed x axis type so change label
                        len = 80
                        sclux = 153
                        sgrp = 40 + xtyp
                        CALL gettxt(Messfl, sclux, sgrp, len, cxlab)
                        CALL gplbxb(cxlab)
                     END IF
                     IF (wndflg == 1) THEN
                        !                   user changed device
                        IF (cmptyp/=1) THEN
                           !                     not pc, so close old workstation
                           iwait = 0
                           iclos = 1
                           CALL pdnplt(wsid, iclos, iwait)
                        END IF
                     END IF
                  ELSE IF (resp == 2) THEN
                     !                 generate the plot
                     iwait = 0
                     CALL pstupw(wsid, retcod)
                     CALL pltone
                     IF (cmptyp == 1) THEN
                        !                   pc, always close workstation after plot
                        iclos = 1
                     ELSE
                        !                   for other types, just deactivate workstation
                        iclos = 0
                     END IF
                     CALL pdnplt(wsid, iclos, iwait)
                  END IF
                  IF (resp == 3) EXIT Loop_2_3
               END DO Loop_2_3
            END IF
         END IF

         IF (Iscn == 2) THEN
            !           no results to screen so show progress
            IF (n + 1 < Dsncnt) THEN
               !             not last
               iwrt = 1
               sgrp = 44
               CALL pmxtxi(Messfl, Sclu, sgrp, maxl, scnfg, iwrt, i2, Dsn(n))
            ELSE
               iwrt = 0
               sgrp = 45
               CALL prntxt(Messfl, Sclu, sgrp)
            END IF
         END IF

      END DO
      IF (cmptyp/=1) THEN
         !         not pc, need to close workstation
         iclos = 1
         iwait = 0
         CALL pdnplt(wsid, iclos, iwait)
      END IF
   END IF

END SUBROUTINE flodr2


SUBROUTINE grfcpr(Messfl, Sclu, Iclass, Cpcta, Cpctb, Ltitle, Nci, Iplot, Lbc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   REAL, INTENT(IN), DIMENSION(35) :: Iclass
   REAL, DIMENSION(35) :: Cpcta
   REAL, DIMENSION(35) :: Cpctb
   CHARACTER(1), DIMENSION(80, 2) :: Ltitle
   INTEGER :: Nci
   INTEGER, INTENT(IN) :: Iplot
   CHARACTER(1), DIMENSION(20, 2) :: Lbc
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(80), SAVE :: alab
   REAL :: alen, ymn, ymx
   CHARACTER(1), SAVE :: blnk
   INTEGER, DIMENSION(4) :: bvalfg, tics
   CHARACTER(1), DIMENSION(20), SAVE :: cinvl, cproba, cprobb
   INTEGER, DIMENSION(2), SAVE :: color, lntyp, patrn, symbl
   INTEGER, DIMENSION(2) :: ctype, ytype
   REAL, EXTERNAL :: gausex
   INTEGER :: i, i1, i2, i20, i240, i3, i80, ilen, ipos, ncim1, ncrv, nvar, retcod, sgrp, var, &
         & xtype
   CHARACTER(1), DIMENSION(20, 3) :: lbv
   INTEGER, EXTERNAL :: lenstr
   REAL, DIMENSION(4) :: plmn, plmx
   CHARACTER(1), DIMENSION(240) :: titl
   INTEGER, DIMENSION(3) :: transf, which
   REAL, DIMENSION(35) :: xa, xb, y
   CHARACTER(1), DIMENSION(80) :: ylabl, yxlabl
   REAL, DIMENSION(3) :: ymax, ymin
   EXTERNAL chrchr, gettxt, gpcurv, gpdatr, gplabl, gplbxb, gpncrv, gpscle, gpvar, gpwcxy, lftstr, &
         & scalit, zipc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine fills the common block to plot a flow duration
   !     curve using the HASS GKS routines.

   !     + + + DUMMY VARIABLES + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - cluster number on message file
   !     iCLASS  - top of class interval
   !     CPCTA  - probabilities for first time series (measured)
   !     CPCTB  - probabilities for second time series (observed)
   !     LDEVTY - device type
   !              1 - display monitor
   !              2 - laser printer
   !              3 - pen plotter
   !              4 - CGM or GKS meta file
   !              5 - DISSPLA meta file
   !     LTITLE - title generated from data set station id or ts type
   !     NCI    - number of class intervals
   !     IPLOT  - plotting flag, 0- dont plot, 1- log-normal,
   !              2- arith-normal, 3- log-arith, 4- arith-arith
   !     LBC    - labels for each line on plot

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA cinvl/"C", "l", "a", "s", "s", " ", "i", "n", "t", "e", "r", "v", "a", "l", " ", " ", " ", &
         &" ", " ", " "/
   DATA cproba/"N", "o", "r", "m", "a", "l", " ", "d", "e", "v", "i", "a", "t", "e", "s", " ", &
         & "S", "i", "m", "."/
   DATA cprobb/"N", "o", "r", "m", "a", "l", " ", "d", "e", "v", "i", "a", "t", "e", "s", " ", &
         & "O", "b", "s", "."/
   DATA lntyp, symbl, color, patrn/1, 2, 0, 0, 1, 1, 0, 0/
   DATA alab/80*" "/, blnk/" "/

   !     + + + END SPECIFICATIONS + + +

   i1 = 1
   i2 = 2
   i3 = 3
   i20 = 20
   i80 = 80
   i240 = 240

   !     variable 2 = percents for flow A (measured)
   !     variable 3 = percents for flow B (observed)
   !     variable 1 = flow class intervals
   ncrv = 2
   nvar = 3
   CALL gpncrv(ncrv, nvar)

   ilen = 80
   sgrp = 21
   CALL gettxt(Messfl, Sclu, sgrp, ilen, ylabl)
   ilen = 80
   sgrp = 22
   CALL gettxt(Messfl, Sclu, sgrp, ilen, yxlabl)
   !     set up plot title
   CALL zipc(i240, blnk, titl)
   CALL chrchr(i80, Ltitle(1, 1), titl(1))
   CALL lftstr(i80, titl(1))
   ipos = lenstr(i80, titl(1))
   IF (ipos > 0) THEN
      !       add line separator symbol
      titl(ipos + 1) = "&"
      CALL chrchr(i80, Ltitle(1, 2), titl(ipos + 2))
      CALL lftstr(i80, titl(ipos + 2))
   ELSE
      CALL chrchr(i80, Ltitle(1, 2), titl(1))
      CALL lftstr(i80, titl(1))
   END IF

   IF (Iplot <= 2) THEN
      xtype = 6
      transf(2) = 1
      transf(3) = 1
   ELSE
      xtype = 1
      transf(2) = 1
      transf(3) = 1
   END IF
   IF (Iplot == 1 .OR. Iplot == 3) THEN
      ytype(1) = 2
      transf(1) = 2
   ELSE
      ytype(1) = 1
      transf(1) = 1
   END IF
   ytype(2) = 0
   ctype(1) = 6
   ctype(2) = 6
   alen = 0.0
   !     set variable labels
   CALL gplabl(xtype, ytype, alen, ylabl, yxlabl, alab, titl)
   CALL gplbxb(yxlabl)

   ncim1 = Nci - 1
   DO i = 1, ncim1
      y(i) = Iclass(i + 1)
      IF (xtype == 6) THEN
         xa(i) = -gausex(0.01 * Cpcta(i + 1))
         xb(i) = -gausex(0.01 * Cpctb(i + 1))
      ELSE
         xa(i) = Cpcta(i + 1)
         xb(i) = Cpctb(i + 1)
      END IF
   END DO
   var = 1
   CALL gpdatr(var, i1, ncim1, y, retcod)
   var = 2
   CALL gpdatr(var, Nci, ncim1, xa, retcod)
   var = 3
   CALL gpdatr(var, Nci + ncim1, ncim1, xb, retcod)

   !     1st curve has variable 1 & 2, 2nd curve has variable 1 & 3
   CALL gpwcxy(i1, i1, i2)
   CALL gpwcxy(i2, i1, i3)

   which(1) = 1
   which(2) = 4
   which(3) = 4
   ymin(1) = Iclass(2)
   ymax(1) = Iclass(Nci)
   ymax(2) = xa(1)
   ymin(2) = xa(ncim1)
   ymax(3) = xb(1)
   ymin(3) = xb(ncim1)
   CALL chrchr(i20, cproba, lbv(1, 3))
   CALL chrchr(i20, cprobb, lbv(1, 2))
   CALL chrchr(i20, cinvl, lbv(1, 1))
   CALL gpvar(ymin, ymax, which, transf, lbv)

   !     set curve type
   CALL gpcurv(ctype, lntyp, symbl, color, patrn, Lbc)

   !     generate axis mins and maxs
   IF (xtype == 1) THEN
      ymn = amin1(ymin(2), ymin(3))
      ymx = amax1(ymax(2), ymax(3))
      CALL scalit(xtype, ymn, ymx, plmn(4), plmx(4))
   ELSE
      plmn(4) = -3.0
      plmx(4) = 3.0
   END IF
   CALL scalit(ytype(1), ymin(1), ymax(1), plmn(1), plmx(1))
   bvalfg(1) = 1
   bvalfg(2) = 1
   bvalfg(3) = 4
   bvalfg(4) = 4
   tics(1) = 10
   tics(4) = 10
   CALL gpscle(plmn, plmx, tics, bvalfg)

END SUBROUTINE grfcpr


SUBROUTINE mktitl(Wdmsfl, Dsn1, Dsn2, Ltitle)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wdmsfl
   INTEGER :: Dsn1
   INTEGER :: Dsn2
   CHARACTER(1), DIMENSION(80, 2) :: Ltitle
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(8) :: cbuff1
   CHARACTER(8), DIMENSION(2) :: ccons, clocn, cscen
   CHARACTER(80), DIMENSION(2) :: ctitle
   INTEGER, DIMENSION(2) :: dsn
   INTEGER :: i, i1, i8, noatfg, retcod, saind, salen
   EXTERNAL carvar, cvarar, intchr, wdbsgc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine creates a title for each data set from
   !     the wdm attributes for scenario,location, and constituent

   !     + + + DUMMY VARIABLES + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMSFL - wdm file unit number
   !     DSN1   - first data set number
   !     DSN2   - second data set number
   !     LTITLE - title generated from data set station id or ts type

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1
   i8 = 8

   dsn(1) = Dsn1
   dsn(2) = Dsn2

   noatfg = 0
   DO i = 1, 2
      !       for each dsn get scen,locn,const

      !       get attribute for scenario name
      saind = 288
      salen = 8
      CALL wdbsgc(Wdmsfl, dsn(i), saind, salen, cbuff1, retcod)
      IF (retcod == 0) THEN
         !         put attrib to text array
         CALL carvar(i8, cbuff1, i8, cscen(i))
      ELSE
         noatfg = 1
      END IF

      !       get next attribute for constituent name
      saind = 289
      salen = 8
      CALL wdbsgc(Wdmsfl, dsn(i), saind, salen, cbuff1, retcod)
      IF (retcod == 0) THEN
         !         put attrib to text array
         CALL carvar(i8, cbuff1, i8, ccons(i))
      ELSE
         noatfg = 1
      END IF

      !       get next attribute for location name
      saind = 290
      salen = 8
      CALL wdbsgc(Wdmsfl, dsn(i), saind, salen, cbuff1, retcod)
      IF (retcod == 0) THEN
         !         put attrib to text array
         CALL carvar(i8, cbuff1, i8, clocn(i))
      ELSE
         noatfg = 1
      END IF
   END DO

   IF (noatfg == 1) THEN
      !       these attributes were not found, used defaults
      Ltitle(1, 1) = " "
   ELSE
      !       attributes found, create title
      ctitle(1) = " "
      ctitle(2) = " "
      IF (cscen(1)/=cscen(2) .AND. clocn(1)/=clocn(2) .AND. ccons(1)/=ccons(2)) THEN
         !         all three attribs differ
         ctitle(1) = cscen(1) // " " // ccons(1) // " at " // clocn(1)
         ctitle(2) = cscen(2) // " " // ccons(2) // " at " // clocn(2)
      ELSE IF (cscen(1)/=cscen(2) .AND. clocn(1)/=clocn(2)) THEN
         !         constituents are same
         ctitle(1) = cscen(1) // " at " // clocn(1)
         ctitle(2) = cscen(2) // " at " // clocn(2)
      ELSE IF (cscen(1)/=cscen(2) .AND. ccons(1)/=ccons(2)) THEN
         !         locations are same
         ctitle(1) = cscen(1) // " " // ccons(1)
         ctitle(2) = cscen(2) // " " // ccons(2)
      ELSE IF (clocn(1)/=clocn(2) .AND. ccons(1)/=ccons(2)) THEN
         !         scenarios are same
         ctitle(1) = ccons(1) // " at " // clocn(1)
         ctitle(2) = ccons(2) // " at " // clocn(2)
      ELSE IF (clocn(1)/=clocn(2)) THEN
         !         only location differs
         ctitle(1) = clocn(1)
         ctitle(2) = clocn(2)
      ELSE IF (ccons(1)/=ccons(2)) THEN
         !         only constituent differs
         ctitle(1) = ccons(1)
         ctitle(2) = ccons(2)
      ELSE IF (cscen(1)/=cscen(2)) THEN
         !         only scenario differs
         ctitle(1) = cscen(1)
         ctitle(2) = cscen(2)
      ELSE
         !         nothing differs, use data set numbers
         CALL intchr(Dsn1, i8, i1, i, cbuff1)
         CALL carvar(i8, cbuff1, i8, ctitle(1))
         CALL intchr(Dsn2, i8, i1, i, cbuff1)
         CALL carvar(i8, cbuff1, i8, ctitle(2))
      END IF
      !       put new titles to output strings
      i = 80
      CALL cvarar(i, ctitle(1), i, Ltitle(1, 1))
      CALL cvarar(i, ctitle(2), i, Ltitle(1, 2))
   END IF

END SUBROUTINE mktitl


SUBROUTINE asvrsn
   IMPLICIT NONE(TYPE, EXTERNAL)

   !     + + + PURPOSE + + +
   !     Dummy routine to include unix what version information for the
   !     awstat library.

   !     + + + LOCAL VARIABLES + + +
   CHARACTER(LEN=64) :: versn

   !     + + + END SPECIFICATIONS + + +

   INCLUDE 'FVERSN.INC'

END SUBROUTINE asvrsn


SUBROUTINE stclas(Nci, Bound, Iclass)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nci
   REAL, INTENT(IN), DIMENSION(2) :: Bound
   REAL, INTENT(INOUT), DIMENSION(Nci) :: Iclass
   !
   ! Local variable declarations
   !
   REAL :: c, clog, cr
   INTEGER :: i, l, n
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Calculated nci-1 class intervals logrithmically distributed
   !     between minimum and maximum limits found in BOUND.

   !     NOTE:  This subroutine is currently written to calculate
   !            35 classes, so NCI = 35 is required.  NCI has been
   !            included in the argument list so that this routine
   !            can be modified at a later date to calculate a
   !            variable number of classes.  Proposed modifications
   !            include (1) change 33.0 to nci-2 in calculation of cr,
   !            (2) change 32 to nci-3 in do 110.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NCI    - number of class intervals
   !     BOUND  - bounds for classes
   !              (1) - top of first class, must be > 0.0
   !              (2) - top of next to last class
   !     iCLASS  - class limits, beginning with 0.0, bound(1), ...,
   !              bound(2)

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + END SPECIFICATIONS + + +

   !     set up class intervals
   cr = (Bound(1) / Bound(2))**(1.0 / 33.0)
   Iclass(1) = 0.0
   Iclass(2) = Bound(1)
   Iclass(Nci) = Bound(2)
   DO n = 1, 32
      i = Nci - n
      Iclass(i) = Iclass(i + 1) * cr
   END DO

   !     round off class intervals
   DO i = 2, Nci
      c = Iclass(i)
      clog = alog10(c) + 0.001
      IF (clog < 0.0) clog = clog - 1
      l = int(clog)
      l = l - 1
      c = (c / (10.0**l)) + 0.5
      Iclass(i) = int(c) * (10.0**l)
   END DO

END SUBROUTINE stclas

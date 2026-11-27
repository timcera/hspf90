!

SUBROUTINE prwmtt(Messfl, Wdmsfl, Pthnam, Dsncnt, Dsnbuf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MXDSN = 300, NPARM = 27
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dsncnt
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   CHARACTER(8), INTENT(IN), DIMENSION(1) :: Pthnam
   INTEGER, INTENT(IN), DIMENSION(Dsncnt) :: Dsnbuf
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(NPARM), SAVE :: ardcml, arsdig, parmcd
   REAL, DIMENSION(MXDSN) :: bad
   CHARACTER(1), DIMENSION(1) :: blnk
   INTEGER, EXTERNAL :: daymon, timchk
   INTEGER, DIMENSION(MXDSN) :: deciml, dtran, flowfg, sigdig
   INTEGER, DIMENSION(6) :: edate, sdate
   INTEGER, DIMENSION(6, MXDSN) :: end, start
   INTEGER :: endmon, fout, i, i1, i6, ilen, init, lparm, n, nm, resp, retcod, saind, salen, sclu, &
         & sgrp, stmon, tsform, yrcnt
   REAL, DIMENSION(366) :: qm
   INTEGER, DIMENSION(6), SAVE :: tdate
   CHARACTER(1), DIMENSION(48, MXDSN) :: title
   EXTERNAL copyi, getdat, getfil, gettxt, prntxt, qresp, tbspec, tbstat, tbstim, wdbsgi, wdbsgr, &
         & wtdtbl, zipc, zipi, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Table information on timeseries from a WDM file.
   !     Only a table of daily values is implemented.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMSFL - Fortran unit number of WDM file
   !     PTHNAM - character string of path of options selected to get here
   !     DSNCNT - count of datasets to work with
   !     DSNBUF - array of dataset numbers

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA tdate/0, 0, 0, 24, 0, 0/
   DATA parmcd/1, 2, 3, 4, 5, 9, 10, 12, 13, 14, 20, 25, 30, 35, 36, 45, 50, 52, 54, 55, 60, 65, &
         & 70, 76, 80, 90, 95/
   DATA arsdig/6*4, 5*3, 4, 4, 3, 3, 4, 3, 3, 9*4/
   DATA ardcml/6*2, 5*1, 2, 2, 1, 1, 2, 1, 1, 9*2/

   !     + + + END SPECIFICATIONS + + +

   !     + + + HISTORY + + +
   !     The variable BAD was added to the PRM2 screen so the user could
   !     modify it to correct for the case when TSFILL is set to 0.0 but
   !     the user wants to see 0.0 in the table instead of "-".
   !     AML 7/15/94

   i1 = 1
   i6 = 6
   blnk(1) = " "
   fout = 0
   sclu = 41

   !     set defaults for table characteristics
   stmon = 10
   endmon = 9
   nm = 12
   i = 0
   CALL zipi(6 * MXDSN, i, start)
   CALL zipi(6 * MXDSN, i, end)
   DO i = 1, Dsncnt
      !       set defaults for selected data sets
      start(3, i) = 1
      end(4, i) = 24
      !       get parameter code to determine type of data
      saind = 56
      CALL wdbsgi(Wdmsfl, Dsnbuf(i), saind, i1, lparm, retcod)
      flowfg(i) = 0
      sgrp = 0
      IF (retcod == 0) THEN
         !         attribute value exists
         n = 0
         Loop_2_1: DO
            !           check through valid parameter codes for a match
            n = n + 1
            IF (lparm == parmcd(n)) THEN
               !             matching parameter codes, set defaults
               sgrp = 100 + n
               sigdig(i) = arsdig(n)
               deciml(i) = ardcml(n)
               !               flow data, include inches calculation
               IF (lparm == 60) flowfg(i) = 1
            END IF
            IF (sgrp/=0 .OR. n >= NPARM) EXIT Loop_2_1
         END DO Loop_2_1
      END IF
      ilen = 48
      IF (sgrp > 0) THEN
         !         get default title for type of data
         CALL gettxt(Messfl, sclu, sgrp, ilen, title(1, i))
      ELSE
         !         unknown data type, init title to blanks
         CALL zipc(ilen, blnk, title(1, i))
         !         init significant digits and decimal places to defaults
         sigdig(i) = 3
         deciml(i) = 1
      END IF
      !       get form of data
      saind = 84
      CALL wdbsgi(Wdmsfl, Dsnbuf(i), saind, i1, tsform, retcod)
      IF (retcod/=0) THEN
         !         no attribute value, set to default
         dtran(i) = 0
         !         attribute value exists
      ELSE IF (tsform == 1) THEN
         !           mean over time step
         dtran(i) = 0
      ELSE IF (tsform == 2) THEN
         !           total over time step
         dtran(i) = 1
      ELSE IF (tsform == 3) THEN
         !           instantaneous
         dtran(i) = 0
      ELSE IF (tsform == 4) THEN
         !           minimum over time step
         dtran(i) = 3
      ELSE IF (tsform == 5) THEN
         !           maximum over time step
         dtran(i) = 2
      END IF

      !       get number for bad data
      saind = 32
      salen = 1
      CALL wdbsgr(Wdmsfl, Dsnbuf(i), saind, salen, bad(i), retcod)
      !         could not get value for attribute, set to default value
      IF (retcod/=0) bad(i) = -999999.0
   END DO

   !       do main Table menu
   100 CALL zwnsop(i1, Pthnam)
   sgrp = 1
   CALL qresp(Messfl, sclu, sgrp, resp)

   SELECT CASE (resp)
   CASE (1)
   CASE (2)

      !         get time parameters for table
      CALL tbstim(Messfl, sclu, Pthnam, Wdmsfl, Dsncnt, Dsnbuf, stmon, endmon, nm, start, end, &
            & dtran)
      GOTO 200
   CASE (3)

      !         specify table characteristics
      CALL zwnsop(i1, Pthnam)
      CALL tbspec(Messfl, sclu, Dsncnt, Dsnbuf, sigdig, deciml, bad, title)
      GOTO 200
   CASE (4)

      !         output time-series tables
      IF (fout > 0) THEN
         !           output file opened, initialize data set counter
         n = 0
         !             loop through each data set in DSNBUF
         120 n = n + 1
         init = 0
         !             initialize year counter
         yrcnt = 1

         !             set actual beg./end dates for table
         CALL copyi(i6, start(1, n), sdate)
         sdate(2) = stmon
         CALL copyi(i6, end(1, n), edate)
         edate(2) = endmon
         edate(3) = daymon(edate(1), edate(2))
         !             write(99,*) 'get data for ',DSNBUF(N)
         !             write(99,*) '       START ',(START(I,N),I=1,6)
         !             write(99,*) '         END ',(END(I,N),I=1,6)
         !             write(99,*) '       SDATE ',SDATE
         !             write(99,*) '       EDATA ',EDATE

         !             begin the loop for each year
         tdate(1) = sdate(1)
         tdate(2) = sdate(2) + nm - 1
         IF (tdate(2) > 12) THEN
            tdate(2) = tdate(2) - 12
            tdate(1) = tdate(1) + 1
         END IF
         tdate(3) = daymon(tdate(1), tdate(2))
         Loop_1_2: DO
            !               print message:  tabling year &
            CALL zwnsop(i1, Pthnam)
            CALL tbstat(Messfl, sclu, Dsnbuf(n), tdate(1), nm, init)
            !               get the data
            CALL zwnsop(i1, Pthnam)
            !     write (99,*) '**** --> getdat:  tdate =', tdate
            !     write (99,*) '****              sdate =', sdate
            !     write (99,*) '****              edate =', edate
            CALL getdat(Messfl, sclu, Wdmsfl, Dsnbuf(n), yrcnt, start(1, n), end(1, n), nm, dtran(n&
                  ) &
                  & , sdate, edate, tdate, qm, retcod)
            WRITE(99, *) "**** <-- getdat: retdoc =", retcod
            !     write (99,*) '****              tdate =', tdate
            !     write (99,*) '****              sdate =', sdate
            !     write (99,*) '****              edate =', edate
            IF (retcod == 0) THEN
               !                 table the data
               CALL wtdtbl(Wdmsfl, fout, Messfl, sclu, Dsnbuf(n), sdate(1), sdate(2), nm, qm, &
                     & sigdig(n), deciml(n), title(1, n), flowfg(n), bad(n))
            ELSE
               !                 reset TBSTAT screen initialization variable--this
               !                 is necessary since error messages written in GETDAT
               init = 0
            END IF
            !               reset dates for tabling next year
            sdate(1) = sdate(1) + 1
            tdate(1) = tdate(1) + 1
            tdate(3) = daymon(tdate(1), tdate(2))
            !               increment year counter
            yrcnt = yrcnt + 1
            IF (timchk(tdate, edate) < 0) THEN
               IF (n >= Dsncnt) EXIT Loop_1_2
               GOTO 120
            END IF
         END DO Loop_1_2
      ELSE
         !           can't output time series, no file opened
         CALL zwnsop(i1, Pthnam)
         sgrp = 3
         CALL prntxt(Messfl, sclu, sgrp)
      END IF

      !         return to Timeseries menu
      GOTO 200
   CASE (5)
      GOTO 200
   END SELECT

   !         prompt user for name of output file for storing tables
   CALL getfil(Messfl, sclu, Pthnam, fout)

   200 IF (resp/=5) GOTO 100

END SUBROUTINE prwmtt


SUBROUTINE getfil(Messfl, Sclu, Pthnam, Fout)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(8), DIMENSION(1) :: Pthnam
   INTEGER, INTENT(INOUT) :: Fout
   !
   ! Local variable declarations
   !
   INTEGER :: cmdid, donfg, i, i0, i1, iret, plen, sgrp
   CHARACTER(1), DIMENSION(64) :: fnam1
   CHARACTER(64) :: fname
   INTEGER, EXTERNAL :: lenstr
   CHARACTER(8) :: pthstr
   CHARACTER(20) :: scname
   EXTERNAL carvar, ckname, q1edit, q1init, qfclos, qgtctf, qstctf, zstcma, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Get output file for storing tables; user not allowed to continue
   !     if no output file successfully opened.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - cluster number of message file
   !     PTHNAM - character string of path of options selected to get here
   !     FOUT   - Fortran unit number of output file

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCE + + +
   EQUIVALENCE(fname, fnam1)

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   !     set command id for 'Previous' command
   cmdid = 4

   !     close output file, if one already open
   IF (Fout/=0) THEN
      CALL qfclos(Fout, i0)
      Fout = 0
   END IF
   !     init file name
   fname = " "
   !     allow 'Previous' command
   CALL zstcma(cmdid, i1)
   sgrp = 10
   Loop_1_1: DO
      !       file name for output?
      CALL zwnsop(i1, Pthnam)
      CALL q1init(Messfl, Sclu, sgrp)
      i = 64
      CALL qstctf(i1, i, fnam1)
      !       interact with user
      CALL q1edit(iret)
      !       assume everythings ok
      donfg = 0
      IF (iret == 2) THEN
         !         user wants out
         donfg = 1
      ELSE
         !         get name of daily output file
         i = 64
         CALL qgtctf(i1, i, fnam1)
         !         try to open file, for write access
         i = 8
         plen = lenstr(i, Pthnam)
         CALL carvar(plen, Pthnam, i, pthstr)
         !         set screen name
         scname = "File (" // pthstr(1:plen) // "TF)"
         i = 2
         CALL ckname(scname, fname, i, Fout)
         !           problem with name
         IF (Fout == 0) donfg = 2
      END IF
      IF (donfg/=2) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE getfil


SUBROUTINE tbstim(Messfl, Sclu, Pthnam, Wdmsfl, Dsncnt, Dsnbuf, Stmon, Endmon, Totmon, Start, End, &
      & Dtran)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MXDSN = 300
   !
   ! Dummy argument declarations
   !
   INTEGER :: Dsncnt
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(8), DIMENSION(1) :: Pthnam
   INTEGER :: Wdmsfl
   INTEGER, DIMENSION(Dsncnt) :: Dsnbuf
   INTEGER, INTENT(INOUT) :: Stmon
   INTEGER, INTENT(INOUT) :: Endmon
   INTEGER, INTENT(INOUT) :: Totmon
   INTEGER, INTENT(INOUT), DIMENSION(6, Dsncnt) :: Start
   INTEGER, INTENT(INOUT), DIMENSION(6, Dsncnt) :: End
   INTEGER, INTENT(INOUT), DIMENSION(Dsncnt) :: Dtran
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(2) :: clen
   INTEGER :: cmdid, cnum, endflg, error, gpflg, i, i0, i1, inum, iret, j, onum, retcod, sgrp, &
         & stflg, tdsfrc, tstmon
   CHARACTER(1), DIMENSION(3, 12), SAVE :: cmon
   CHARACTER(1), DIMENSION(6) :: ctxt
   INTEGER, DIMENSION(3) :: cval
   INTEGER, DIMENSION(3, MXDSN) :: cval2, ival2
   INTEGER, EXTERNAL :: daymon, timchk
   REAL(KIND=REAL64), DIMENSION(1) :: dval
   INTEGER, DIMENSION(4) :: ival, otyp
   INTEGER, DIMENSION(6) :: ledat, lsdat
   INTEGER, SAVE :: period
   REAL, DIMENSION(1) :: rval
   EXTERNAL chrchr, pmxtxm, prntxt, q1edit, q1init, q2edit, q2geti, q2gtco, q2init, q2seti, &
         & q2stco, qgetco, qgeti, qsetco, qseti, wtdate, wtfndt, zipi, zmnsst, zstcma, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Prompt user for input on time parameters for table specifications.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - cluster number of message file
   !     PTHNAM - character string of path of options selected to get here
   !     WDMSFL - Fortran unit number of WDM file
   !     DSNCNT - count of data sets being tabled
   !     DSNBUF - array of data-set numbers
   !     STMON  - 1st (leftmost) month in table
   !     ENDMON - last (rightmost) month in table
   !     TOTMON - number of months included in table
   !     START  - array of starting dates for data sets being tabled
   !     END    - array of ending dates for data sets being tabled
   !     DTRAN  - array of data transformations for data sets being tabled

   !     + + + PARAMETERS + + +

   !     + + + SAVES + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA period/1/
   DATA cmon/"J", "A", "N", "F", "E", "B", "M", "A", "R", "A", "P", "R", "M", "A", "Y", "J", "U", &
         &"N", "J", "U", "L", "A", "U", "G", "S", "E", "P", "O", "C", "T", "N", "O", "V", "D", "E",&
         &"C"/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   !     set command id for 'Previous' command
   cmdid = 4
   !     turn on 'Previous' command
   CALL zstcma(cmdid, i1)
   Loop_1_4: DO

      !       back here on previous from 2nd screen
      !         back here on oops from 1st screen, initialize screen
      CALL zwnsop(i1, Pthnam)
      sgrp = 20
      CALL q1init(Messfl, Sclu, sgrp)
      !         set default values for table spec.s
      cnum = 3
      cval(1) = Stmon
      cval(2) = Endmon
      cval(3) = period
      CALL qsetco(cnum, cval)

      !         get input from user
      CALL q1edit(iret)

      !       if user chose 'Oops', redraw screen
      IF (iret/=-1) THEN

         IF (iret == 1) THEN
            !         user wants to continue; retrieve values from screen
            CALL qgetco(cnum, cval)
            Stmon = cval(1)
            Endmon = cval(2)
            !         calculate no. of months to be tabled
            IF (Stmon > Endmon) THEN
               Totmon = (12 - Stmon + 1) + (1 + Endmon - 1)
            ELSE
               Totmon = Endmon - Stmon + 1
            END IF
            period = cval(3)

            !         determine period of record to table for each data set
            gpflg = 1
            Loop_2_3: DO
               !           back here on problem with dates entered
               error = 0
               IF (period == 1 .OR. period == 2) THEN
                  !             user to specify common or constant period for all data sets
                  CALL wtdate(Wdmsfl, Dsncnt, Dsnbuf, period, lsdat, ledat, retcod)
                  Loop_3_1: DO
                     !               back here on 'oops', show period available
                     ival(1) = lsdat(1)
                     ival(2) = ledat(1)
                     clen(1) = 3
                     clen(2) = 3
                     CALL chrchr(clen(1), cmon(1, lsdat(2)), ctxt)
                     CALL chrchr(clen(2), cmon(1, ledat(2)), ctxt(clen(1) + 1))
                     onum = 4
                     otyp(1) = 1
                     otyp(2) = 4
                     otyp(3) = 1
                     otyp(4) = 4
                     sgrp = 20 + period
                     CALL pmxtxm(Messfl, Sclu, sgrp, i1, i1, onum, otyp, -i1, ival, rval, dval, &
                           & clen, ctxt)
                     !               save screen text
                     CALL zmnsst
                     CALL zwnsop(i1, Pthnam)
                     !               modify common/constant dates
                     sgrp = 22 + period
                     CALL q1init(Messfl, Sclu, sgrp)
                     !               set start/end dates
                     inum = 2
                     CALL qseti(inum, ival)
                     cnum = 2
                     cval(1) = lsdat(2)
                     cval(2) = ledat(2)
                     CALL qsetco(cnum, cval)
                     !               get user input
                     CALL q1edit(iret)
                     IF (iret/=-1) THEN

                        IF (iret == 1) THEN
                           !               user accepted values
                           CALL qgeti(inum, ival)
                           CALL qgetco(cnum, cval)
                           DO i = 1, Dsncnt
                              !                 copy common/constant dates to each data-set's dates
                              Start(1, i) = ival(1)
                              Start(2, i) = cval(1)
                              End(1, i) = ival(2)
                              End(2, i) = cval(2)
                           END DO
                           !               check validity of dates
                           IF (timchk(Start, End) <= 0) THEN
                              !                 ending date preceeds starting date
                              error = 1
                           ELSE IF (Totmon < 12) THEN
                              !                 check if start/end mo. specified falls w/in mo.s to
                              ! be tabled
                              stflg = 0
                              endflg = 0
                              DO i = 0, Totmon - 1
                                 IF (Stmon + i > 12) THEN
                                    tstmon = (Stmon + i) - 12
                                 ELSE
                                    tstmon = Stmon + i
                                 END IF
                                 IF (Start(2, 1) == tstmon) stflg = 1
                                 IF (End(2, 1) == tstmon) endflg = 1
                              END DO
                              IF (stflg/=1 .OR. endflg/=1) error = 3
                           END IF
                        END IF
                        EXIT Loop_3_1
                     END IF
                  END DO Loop_3_1
               ELSE IF (period == 3) THEN
                  !             use full period
                  DO i = 1, Dsncnt
                     !               determine full period for each data set
                     CALL wtfndt(Wdmsfl, Dsnbuf(i), gpflg, tdsfrc, Start(1, i), End(1, i), retcod)
                  END DO
               ELSE IF (period == 4) THEN
                  Loop_3_2: DO
                     !             user to specify unique period for each data set
                     !               back here on 'oops' command
                     DO i = 1, Dsncnt
                        !                 fill in defaults for data sets
                        CALL wtfndt(Wdmsfl, Dsnbuf(i), gpflg, tdsfrc, lsdat, ledat, retcod)
                        ival2(1, i) = i
                        ival2(2, i) = lsdat(1)
                        cval2(1, i) = lsdat(2)
                        ival2(3, i) = ledat(1)
                        cval2(2, i) = ledat(2)
                        cval2(3, i) = Dtran(i) + 1
                     END DO
                     !               let user specify period for data sets
                     CALL zwnsop(i1, Pthnam)
                     !               init screen parameters
                     sgrp = 25
                     CALL q2init(Messfl, Sclu, sgrp)
                     !               set integer field values
                     inum = 3
                     CALL q2seti(inum, Dsncnt, ival2)
                     !               set character fields
                     cnum = 3
                     CALL q2stco(cnum, Dsncnt, cval2)
                     !               perform editing of dates
                     CALL q2edit(Dsncnt, iret)
                     IF (iret/=-1) THEN

                        IF (iret == 1) THEN
                           !               user wants to continue, get edited values
                           CALL q2geti(inum, Dsncnt, ival2)
                           CALL q2gtco(cnum, Dsncnt, cval2)
                           DO i = 1, Dsncnt
                              !                 fill in edited values for each data set
                              CALL wtfndt(Wdmsfl, Dsnbuf(i), gpflg, tdsfrc, lsdat, ledat, retcod)
                              Start(1, i) = ival2(2, i)
                              Start(2, i) = cval2(1, i)
                              End(1, i) = ival2(3, i)
                              End(2, i) = cval2(2, i)
                              Dtran(i) = cval2(3, i) - 1
                              lsdat(3) = 1
                              ledat(3) = daymon(ledat(1), ledat(2))
                              ledat(4) = 24
                              j = 3
                              CALL zipi(j, i0, lsdat(4))
                              j = 2
                              CALL zipi(j, i0, ledat(5))
                              IF (timchk(Start(1, i), End(1, i)) <= 0) THEN
                                 !                   invalid period specified
                                 error = 1
                              ELSE IF (timchk(Start(1, i), lsdat) == 1 .OR. timchk(End(1, i), ledat&
                                       ) &
                                       & == -1) THEN
                                 !                   start or end date out of range of available
                                 ! data
                                 error = 2
                              ELSE IF (Totmon < 12) THEN
                                 !                   see if start/end mo. specified falls w/in mo.s
                                 ! to be tabled
                                 stflg = 0
                                 endflg = 0
                                 DO j = 0, Totmon - 1
                                    IF (Stmon + j > 12) THEN
                                       tstmon = (Stmon + j) - 12
                                    ELSE
                                       tstmon = Stmon + j
                                    END IF
                                    IF (Start(2, i) == tstmon) stflg = 1
                                    IF (End(2, i) == tstmon) endflg = 1
                                 END DO
                                 IF (stflg/=1 .OR. endflg/=1) error = 3
                              END IF
                           END DO
                        END IF
                        EXIT Loop_3_2
                     END IF
                  END DO Loop_3_2
               END IF
               DO i = 1, Dsncnt
                  !             force start date to beginning of month
                  Start(3, i) = 1
                  Start(4, i) = 0
                  Start(5, i) = 0
                  Start(6, i) = 0
                  !             force end date to end of month
                  End(3, i) = daymon(End(1, i), End(2, i))
                  End(4, i) = 24
                  End(5, i) = 0
                  End(6, i) = 0
               END DO
               IF (error/=0) THEN
                  !             error in user modification of start/end dates of data
                  CALL zwnsop(i1, Pthnam)
                  IF (error == 1) THEN
                     sgrp = 26
                  ELSE IF (error == 2) THEN
                     sgrp = 27
                  ELSE
                     sgrp = 28
                  END IF
                  CALL prntxt(Messfl, Sclu, sgrp)
               END IF
               IF (error == 0) EXIT Loop_2_3
            END DO Loop_2_3
         ELSE
            !         back to main Table menu
            iret = 1
         END IF
         IF (iret/=2) THEN

            !     turn off 'Previous'
            CALL zstcma(cmdid, i0)
            EXIT Loop_1_4
         END IF
      END IF
   END DO Loop_1_4

END SUBROUTINE tbstim


SUBROUTINE tbspec(Messfl, Sclu, Dsncnt, Dsnbuf, Sigdig, Deciml, Bad, Title)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MXDSN = 300
   !
   ! Dummy argument declarations
   !
   INTEGER :: Dsncnt
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER, INTENT(IN), DIMENSION(Dsncnt) :: Dsnbuf
   INTEGER, INTENT(INOUT), DIMENSION(Dsncnt) :: Sigdig
   INTEGER, INTENT(INOUT), DIMENSION(Dsncnt) :: Deciml
   REAL, DIMENSION(Dsncnt) :: Bad
   CHARACTER(1), DIMENSION(48, Dsncnt) :: Title
   !
   ! Local variable declarations
   !
   INTEGER :: cnum, i, i0, i1, ilen, inum, iret, rnum, sgrp
   INTEGER, DIMENSION(3, MXDSN) :: ival
   EXTERNAL q2edit, q2gctf, q2geti, q2getr, q2init, q2sctf, q2seti, q2setr, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Specify table characteristics such as data precision,
   !     transformation, and table titles.

   !     + + + DUMMY ARGUMENTS + + +
   !kmf  April 23, 1999
   !kmf $            DECIML(DSNCNT),BAD(DSNCNT),DSNBUF(DSNCNT)

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     DSNCNT - count of data sets being tabled
   !     DSNBUF - array of data set numbers
   !     SIGDIG - array of significant digits for data sets being tabled
   !     DECIML - array of decimal places for data sets being tabled
   !     BAD    - array of bad value codes for data sets being tabled
   !     TITLE  - array of table titles for data sets being tabled

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   !     allow previous command
   i = 4
   CALL zstcma(i, i1)
   Loop_1_1: DO

      !       back here on 'oops' command
      !       init screen parameters
      sgrp = 31
      CALL q2init(Messfl, Sclu, sgrp)

      !       set initial values
      DO i = 1, Dsncnt
         !         fill in default values
         ival(1, i) = Dsnbuf(i)
         ival(2, i) = Sigdig(i)
         ival(3, i) = Deciml(i)
      END DO
      !       set integer fields
      inum = 3
      CALL q2seti(inum, Dsncnt, ival)
      !       set real fields
      rnum = 1
      CALL q2setr(rnum, Dsncnt, Bad)
      !       set text field (titles)
      cnum = 1
      ilen = 48
      CALL q2sctf(cnum, ilen, Dsncnt, Title)

      !       let user make modifications
      CALL q2edit(Dsncnt, iret)
      IF (iret/=-1) THEN

         IF (iret == 1) THEN
            !       user wants to continue, get edited values
            CALL q2geti(inum, Dsncnt, ival)
            CALL q2getr(rnum, Dsncnt, Bad)
            DO i = 1, Dsncnt
               !         get edited values
               Sigdig(i) = ival(2, i)
               Deciml(i) = ival(3, i)
            END DO
            !       get title values
            CALL q2gctf(cnum, ilen, Dsncnt, Title)
         END IF

         !     turn off previous command
         i = 4
         CALL zstcma(i, i0)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE tbspec


SUBROUTINE tbstat(Messfl, Sclu, Datset, Endyr, Totmon, Init)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Datset
   INTEGER, INTENT(IN) :: Endyr
   INTEGER :: Totmon
   INTEGER, INTENT(INOUT) :: Init
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(5) :: chrdsn
   CHARACTER(1), DIMENSION(2) :: chrmon
   CHARACTER(5) :: dsnvar
   INTEGER, DIMENSION(2) :: ilen, ival
   INTEGER :: just, l2, l5, olen, sgrp
   INTEGER, EXTERNAL :: lenstr
   CHARACTER(48) :: wndnam
   EXTERNAL carvar, intchr, pmxupd, zwnset
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Give a status report on tabling.  A message is displayed to user
   !     indicating which portion of data is currently being tabled.  Screen
   !     window name indicates which data set is being tabled.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - cluster number of message file
   !     DATSET - number of current data set
   !     ENDYR  - year of last (rightmost) month in current table
   !     TOTMON - number of months included in table
   !     INIT   - flag sent to PMXUPD
   !              1 - initial screen write, draw complete screen
   !              2 - not initial screen write, therefore just update numbers

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l2 = 2
   l5 = 5

   !     convert dsn to string for use in screen window
   just = 1
   CALL intchr(Datset, l5, just, olen, chrdsn)
   CALL carvar(l5, chrdsn, l5, dsnvar)
   wndnam = "DAily (ODa) tabling data set " // dsnvar
   CALL zwnset(wndnam)

   ival(1) = Totmon
   ival(2) = Endyr
   just = 1
   CALL intchr(Totmon, l2, just, olen, chrmon)
   ilen(1) = lenstr(l2, chrmon)
   ilen(2) = 4
   IF (Init == 0) THEN
      !     initial screen write not just update
      Init = 1
   ELSE
      Init = 2
   END IF
   sgrp = 47
   CALL pmxupd(Messfl, Sclu, sgrp, Init, ilen, ival)

END SUBROUTINE tbstat


SUBROUTINE getdat(Messfl, Sclu, Wdmsfl, Datset, Yrcnt, Start, End, Nm, Dtran, Sdate, Edate, Tdate, &
      & Qm, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Wdmsfl
   INTEGER :: Datset
   INTEGER, INTENT(IN) :: Yrcnt
   INTEGER, DIMENSION(6) :: Start
   INTEGER, DIMENSION(6) :: End
   INTEGER, INTENT(IN) :: Nm
   INTEGER :: Dtran
   INTEGER, INTENT(INOUT), DIMENSION(6) :: Sdate
   INTEGER, INTENT(INOUT), DIMENSION(6) :: Edate
   INTEGER, INTENT(INOUT), DIMENSION(6) :: Tdate
   REAL, DIMENSION(366) :: Qm
   INTEGER :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: i5, inum, maxlin, moslft, nval, qflg, scinit, sgrp, ts, tu, wrtflg, xtravl
   INTEGER, DIMENSION(3) :: ival
   REAL :: null
   EXTERNAL pmxtxi, timdif, tsbget, tsbtim, tsbwds, zipr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Get data to be tabled.  Data is modified if start/end dates (months)
   !     of period of data don't correspond with start/end months of table.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - cluster number of message file
   !     WDMSFL - Fortran unit number of WDM file
   !     DATSET - number of current data set
   !     YRCNT  - counter of years being tabled for current data set
   !     START  - starting date of data to be tabled
   !     END    - ending date of data to be tabled
   !     NM     - number of months to be included in table
   !     DTRAN  - data transformation,
   !              0 - Rate       2 - Maximum
   !              1 - Total      3 - Minimum
   !     SDATE  - starting date of current year being tabled
   !     EDATE  - table ending date
   !     TDATE  - ending date of current year being tabled
   !     QM     - array of values to be tabled
   !     RETCOD - status code returned from time-series get,
   !              0 - all ok in data retrieval from WDM file
   !            <>0 - prob. in getting data from WDM file

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i5 = 5
   tu = 4
   ts = 1
   null = -999.0

   !     get number of values to be tabled
   CALL timdif(Sdate, Tdate, tu, ts, nval)
   IF (Yrcnt == 1) THEN
      !       1st year; check if need to modify data to be tabled
      IF (Start(2) < Sdate(2)) THEN
         !         need to include data B4 that of 1st month in table
         !         retrieve data for previous year
         Sdate(1) = Sdate(1) - 1
         Tdate(1) = Tdate(1) - 1
      END IF
      !         need to include data following that of last mo.
      !         in table; extend ending date by 1 year
      IF (End(2) > Edate(2)) Edate(1) = Edate(1) + 1
   END IF

   qflg = 30
   CALL tsbwds(Wdmsfl, Datset)
   CALL tsbtim(tu, ts, Dtran, qflg)
   CALL tsbget(Sdate, nval, Qm, Retcod)

   !     calculate months left to be tabled
   CALL timdif(Sdate, Edate, i5, ts, moslft)
   IF (Retcod/=0) THEN
      !       problem in getting data
      inum = 3
      ival(1) = Nm
      ival(2) = Tdate(1)
      ival(3) = Datset
      maxlin = 10
      scinit = 1
      wrtflg = 0
      sgrp = 46
      CALL pmxtxi(Messfl, Sclu, sgrp, maxlin, scinit, wrtflg, inum, ival)
   END IF

   !     some parts of table may need blanking out
   IF (Yrcnt == 1 .AND. Sdate(2)/=Start(2)) THEN
      !       "blank out" data in table which precedes START
      CALL timdif(Sdate, Start, tu, ts, xtravl)
      CALL zipr(xtravl, null, Qm)
   ELSE IF (moslft == Nm) THEN
      !       last table
      IF (Edate(2)/=End(2)) THEN
         !         "blank out" data in table following END
         CALL timdif(End, Edate, tu, ts, xtravl)
         CALL zipr(xtravl, null, Qm(nval - xtravl + 1))
      END IF
   END IF

END SUBROUTINE getdat


SUBROUTINE wtdtbl(Wdmfl, Fout, Messfl, Sclu, Dsn, Syr, Smo, Nm, Qm, Sigdig, Decpla, Title, Flowfg, &
      & Bad)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wdmfl
   INTEGER, INTENT(IN) :: Fout
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Dsn
   INTEGER, INTENT(IN) :: Syr
   INTEGER, INTENT(IN) :: Smo
   INTEGER :: Nm
   REAL, DIMENSION(366) :: Qm
   INTEGER :: Sigdig
   INTEGER :: Decpla
   CHARACTER(1), DIMENSION(48) :: Title
   INTEGER, INTENT(IN) :: Flowfg
   REAL, INTENT(IN) :: Bad
   !
   ! Local variable declarations
   !
   REAL :: area, badtol, sx, x
   CHARACTER(1), SAVE :: blnk
   CHARACTER(1), DIMENSION(4), SAVE :: cday
   INTEGER :: center, dcp, i, ilen, ipos, istn, iy, j, just, k, line, m, n, nsize, olen, retcod, &
         & saind, salen, sgrp, ts, tu, txtlen
   CHARACTER(1), DIMENSION(2) :: chrmon
   CHARACTER(1), DIMENSION(20) :: ctmp
   CHARACTER(1), DIMENSION(1), SAVE :: dash
   INTEGER, EXTERNAL :: daymon, strlnx
   CHARACTER(52) :: fultxt
   INTEGER, SAVE :: l1, l12, l132, l16, l2, l3, l4, l52, l80
   REAL, SAVE :: large, small, zero
   CHARACTER(1) :: monvr1
   CHARACTER(2) :: monvr2
   CHARACTER(1), DIMENSION(132) :: obuf
   INTEGER, DIMENSION(6), SAVE :: sdate, tdate
   REAL, DIMENSION(12) :: sday, smax, smin, sum
   CHARACTER(1), DIMENSION(80) :: tbuf
   CHARACTER(31) :: text1
   CHARACTER(32) :: text2
   EXTERNAL carvar, chrchr, cvarar, decchx, gettxt, intchr, lftstr, timdif, wdbsgc, wdbsgi, &
         & wdbsgr, zipc, zipr
   !
   ! End of declarations
   !
   !     + + + PURPOSE + + +
   !     Produce a table on the output file of daily values.
   !     The table has days for rows and months for columns.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITION + + +
   !     WDMFL  - Fortran unit number for WDM file
   !     FOUT   - Fortran unit number for print file
   !     MESSFL - Fortran unit number for main message file
   !     SCLU   - cluster number on message file
   !     DSN    - dataset number
   !     SYR    - starting year
   !     SMO    - starting month that defines type of year
   !     NM     - number of months to use
   !     QM     _ buffer of annual flow values
   !     SIGDIG - number of significant digits
   !     DECPLA - number of decimal places
   !     TITLE  - title indicating type of data being tabled
   !     FLOWFG - flag indicating if data type if flow,
   !              0 - something other than flow
   !              1 - data type is flow
   !     BAD    - bad value flag, uses "-" in table for value

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA cday/" ", "D", "a", "y"/
   DATA l1, l2, l3, l4, l12, l16, l52, l80, l132/1, 2, 3, 4, 12, 16, 52, 80, 132/
   DATA blnk/" "/, dash/"-"/, zero/0.0/
   DATA small/ -1.0E9/, large/1.0E9/
   DATA sdate/0, 0, 1, 0, 0, 0/, tdate/0, 0, 0, 24, 0, 0/

   !     + + + END SPECIFICATIONS + + +

   sdate(1) = Syr
   sdate(2) = Smo
   tu = 4
   ts = 1
   !     size of field
   nsize = 10
   center = (Nm * nsize + 10) / 2
   just = 1
   !     set tolerance for bad value code
   IF (abs(Bad) > 0.1) THEN
      badtol = 0.00001 * abs(Bad)
   ELSE
      badtol = 0.00001
   END IF

   !     get station number
   saind = 2
   salen = 16
   CALL wdbsgc(Wdmfl, Dsn, saind, salen, ctmp, retcod)
   olen = strlnx(l16, ctmp)
   IF (retcod/=0) THEN
      !       try other form
      salen = 1
      saind = 51
      CALL wdbsgi(Wdmfl, Dsn, saind, salen, istn, retcod)
      CALL intchr(istn, l16, just, olen, ctmp)
   END IF
   WRITE(Fout, 99001)

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT("1")
   WRITE(Fout, 99002)
   CALL zipc(l132, blnk, obuf)
   !     get STATION NUMBER
   ipos = center - (15 + olen) / 2
   IF (ipos < 2) ipos = 2
   olen = 15
   sgrp = 63
   CALL gettxt(Messfl, Sclu, sgrp, olen, obuf(ipos))
   ipos = ipos + olen + 1
   CALL chrchr(l16, ctmp, obuf(ipos))
   WRITE(Fout, 99003) obuf

   !     write title
   !     get ending month
   m = Smo + Nm - 1
   iy = Syr
   IF (m > 12) THEN
      m = m - 12
      iy = iy + 1
   END IF
   ipos = 1
   CALL zipc(l80, blnk, tbuf)
   CALL intchr(Nm, l2, just, olen, chrmon)
   IF (olen == 1) THEN
      CALL carvar(l1, chrmon, l1, monvr1)
      text1 = "Table of daily values for the " // monvr1
      fultxt = text1 // "-month period ending  "
   ELSE
      CALL carvar(l2, chrmon, l2, monvr2)
      text2 = "Table of daily values for the " // monvr2
      fultxt = text2 // "-month period ending  "
   END IF
   CALL cvarar(l52, fultxt, l52, tbuf)
   txtlen = strlnx(l52, tbuf)
   ipos = ipos + txtlen + 1
   olen = 9
   sgrp = 50 + m
   CALL gettxt(Messfl, Sclu, sgrp, olen, tbuf(ipos))
   ipos = ipos + olen + 1
   CALL intchr(iy, l4, just, olen, tbuf(ipos))
   olen = olen + ipos
   CALL zipc(l132, blnk, obuf)
   ipos = center - olen / 2
   IF (ipos < 2) ipos = 2
   CALL chrchr(olen, tbuf, obuf(ipos))
   WRITE(Fout, 99003) obuf

   !     output title describing type of data
   ilen = 48
   olen = strlnx(ilen, Title)
   ipos = center - olen / 2
   IF (ipos < 2) ipos = 2
   CALL zipc(l132, blnk, obuf)
   CALL chrchr(olen, Title, obuf(ipos))
   WRITE(Fout, 99003) obuf

   !     get station description
   CALL zipc(l80, blnk, tbuf)
   saind = 45
   salen = 48
   CALL wdbsgc(Wdmfl, Dsn, saind, salen, tbuf, retcod)
   IF (retcod/=0) THEN
      saind = 10
      salen = 80
      CALL wdbsgc(Wdmfl, Dsn, saind, salen, tbuf, retcod)
      !         couldn't get station description, init to blanks
      IF (retcod/=0) CALL zipc(l80, blnk, tbuf)
   END IF
   !     put station description
   CALL zipc(l132, blnk, obuf)
   CALL lftstr(l80, tbuf)
   ilen = strlnx(l80, tbuf)
   ipos = center - ilen / 2
   IF (ipos < 2) ipos = 2
   CALL chrchr(ilen, tbuf, obuf(ipos))
   WRITE(Fout, 99003) obuf

   !     get drainage area
   saind = 11
   salen = 1
   CALL wdbsgr(Wdmfl, Dsn, saind, salen, area, retcod)
   IF (retcod/=0) THEN
      saind = 43
      CALL wdbsgr(Wdmfl, Dsn, saind, salen, area, retcod)
      !         couldn't get area, set to undefined
      IF (retcod/=0) area = -999.0
   END IF
   IF (area > 0.0) THEN
      !       put drainage area
      CALL zipc(l132, blnk, obuf)
      CALL zipc(l80, blnk, tbuf)
      ipos = 1
      olen = 14
      sgrp = 67
      CALL gettxt(Messfl, Sclu, sgrp, olen, tbuf(ipos))
      ipos = ipos + olen + 1
      ilen = 14
      CALL decchx(area, ilen, Sigdig, Decpla, tbuf(ipos))
      CALL lftstr(ilen, tbuf(ipos))
      olen = strlnx(l80, tbuf)
      ipos = center - olen / 2
      IF (ipos < 2) ipos = 2
      CALL chrchr(olen, tbuf, obuf(ipos))
      WRITE(Fout, 99003) obuf
   END IF
   WRITE(Fout, 99002)

   !     put header for columns
   CALL zipc(l132, blnk, obuf)
   ipos = 4
   CALL chrchr(l4, cday, obuf(ipos))
   ipos = ipos + 8
   just = 0
   DO i = 1, Nm
      m = Smo + i - 1
      IF (m > 12) m = m - 12
      CALL zipc(nsize, blnk, ctmp)
      olen = 9
      sgrp = 50 + m
      CALL gettxt(Messfl, Sclu, sgrp, olen, ctmp)
      j = ipos + nsize - olen
      CALL chrchr(olen, ctmp, obuf(j))
      ipos = ipos + nsize
   END DO
   WRITE(Fout, 99003) obuf

   CALL zipc(l132, blnk, obuf)
   ipos = 5
   CALL zipc(l3, dash(1), obuf(ipos))
   ipos = ipos + 9
   n = nsize - 2
   DO i = 1, Nm
      CALL zipc(n, dash(1), obuf(ipos))
      ipos = ipos + nsize
   END DO
   WRITE(Fout, 99003) obuf

   !     write out table and compute sums
   CALL zipr(l12, zero, sday)
   CALL zipr(l12, zero, sum)
   CALL zipr(l12, small, smax)
   CALL zipr(l12, large, smin)
   DO k = 1, 31
      ipos = 4
      CALL zipc(l132, blnk, obuf)
      CALL intchr(k, l4, just, olen, obuf(ipos))
      ipos = ipos + 8
      tdate(1) = Syr
      DO n = 1, Nm
         m = Smo + n - 1
         IF (m > 12) THEN
            m = m - 12
            tdate(1) = Syr + 1
         END IF
         tdate(2) = m
         tdate(3) = k
         IF (k <= daymon(tdate(1), tdate(2))) THEN
            CALL timdif(sdate, tdate, tu, ts, i)
            !           not end of month yet
            IF (abs(Qm(i) - Bad) > badtol) THEN
               CALL decchx(Qm(i), nsize, Sigdig, Decpla, obuf(ipos))
               sum(n) = sum(n) + Qm(i)
               sday(n) = sday(n) + 1.0
               !               new max value
               IF (Qm(i) > smax(n)) smax(n) = Qm(i)
               !               new min value
               IF (Qm(i) < smin(n)) smin(n) = Qm(i)
            ELSE
               !             bad value, put dash
               j = ipos + nsize - 2
               CALL chrchr(l1, dash, obuf(j))
            END IF
         END IF
         ipos = ipos + nsize
      END DO
      WRITE(Fout, 99003) obuf
   END DO

   !     write summary information
   CALL zipc(l132, blnk, obuf)
   ipos = 12 + 2
   n = nsize - 2
   DO i = 1, Nm
      CALL zipc(n, dash(1), obuf(ipos))
      ipos = ipos + nsize
   END DO
   WRITE(Fout, 99003) obuf

   dcp = Decpla
   DO line = 1, 5
      IF (line <= 4 .OR. (line == 5 .AND. area > 0.0 .AND. Flowfg == 1)) THEN
         CALL zipc(l132, blnk, obuf)
         sgrp = 68
         ipos = 12
         DO i = 1, Nm
            IF (sday(i) > 0.01) THEN
               IF (line == 1) THEN
                  !               total
                  sgrp = 68
                  sx = sum(i)
               ELSE IF (line == 2) THEN
                  !               mean
                  sgrp = 69
                  sx = sum(i) / sday(i)
               ELSE IF (line == 3) THEN
                  !               minimum
                  sgrp = 70
                  sx = smin(i)
               ELSE IF (line == 4) THEN
                  !               maximum
                  sgrp = 71
                  sx = smax(i)
               ELSE IF (line == 5) THEN
                  !               inches
                  sgrp = 72
                  x = area * 26.889
                  dcp = Decpla + alog10(x) - 1
                  IF (dcp > 4) dcp = 4
                  sx = sum(i) / x
               END IF
               CALL decchx(sx, nsize, Sigdig, dcp, obuf(ipos))
            ELSE
               !             no good data in month
               j = ipos + nsize - 2
               CALL chrchr(l1, dash, obuf(j))
            END IF
            ipos = ipos + nsize
         END DO
         ipos = 3
         olen = 7
         CALL gettxt(Messfl, Sclu, sgrp, olen, obuf(ipos))
         WRITE(Fout, 99003) obuf
      END IF
   END DO
   99002 FORMAT(//)
   99003 FORMAT(132A1)

END SUBROUTINE wtdtbl

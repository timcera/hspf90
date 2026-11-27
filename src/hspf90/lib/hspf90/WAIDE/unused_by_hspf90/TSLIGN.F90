!

SUBROUTINE tslign(Messfl, Sclu, Pthnam, Wdmsfl, Numdsn, Dsn, Title, Numhdr, Headr)
   IMPLICIT NONE (TYPE, EXTERNAL)
   INCLUDE 'PBFMAX.INC'
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CTSLST.INC'
   INCLUDE 'CPLOTB.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Numdsn
   INTEGER, INTENT(IN) :: Numhdr
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   CHARACTER(8), INTENT(IN), DIMENSION(1) :: Pthnam
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN), DIMENSION(Numdsn) :: Dsn
   CHARACTER(1), INTENT(IN), DIMENSION(78) :: Title
   CHARACTER(1), INTENT(IN), DIMENSION(250, Numhdr) :: Headr
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(1) :: blnk, dash
   INTEGER :: count, first, flag, getnum, i, i0, i1, i6, id, ilen, init, inum, ipos, iret, iwrt, &
         & j, k, lenbuf, lret, npos, numb, nval, olen, pause, retcod, saind, sgrp, sumflg
   REAL, DIMENSION(MAXD) :: data, odata
   INTEGER, DIMENSION(6) :: date, tdate
   INTEGER, DIMENSION(MAXD) :: dtfg
   INTEGER, DIMENSION(2) :: ival
   INTEGER, EXTERNAL :: lenstr
   REAL :: rtmp, zero
   REAL, DIMENSION(LSUM) :: scnt, sum
   CHARACTER(1), DIMENSION(250) :: tbuff
   EXTERNAL copyi, copyr, gettxt, pmxtxi, prntxt, prtlin, prtlno, prtstr, prtsum, timadd, timcnv, &
         & timdif, tsbget, tsbtim, tsbwds, wdbsgr, wtegrp, zbldwr, zgtret, zipc, zipi, zipr, &
         & zstcma, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Generate time-series listing of specified datasets
   !     with listing parameters as set in common block CTSLST.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     SCLU   - cluster number on message file
   !     PTHNAM - character string of path of options selected to get here
   !     WDMSFL - Fortran unit number of WDM file
   !     NUMDSN - number of data sets in buffer
   !     DSN    - array of data-set numbers in buffer
   !     TITLE  - character array for title of listing
   !     NUMHDR - number of rows of headers
   !     HEADR  - character array of header info

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +
   !     SUM(49-60) = HOURLY SUMS FOR UP TO 6 DATASETS
   !     SUM(37-48) = DAILY SUMS FOR UP TO 6 DATASETS
   !     SUM(25-36) = MONTHLY SUMS FOR UP TO 6 DATASETS
   !     SUM(13-24) = ANNUAL SUMS FOR UP TO 6 DATASETS
   !     SUM( 1-12) = GRAND TOTAL FOR UP TO 6 DATASETS
   !     SCNT(49-60) = COUNT OF VALUES FOR HOURLY TOTAL
   !     SCNT(37-48) = COUNT OF VALUES FOR DAILY TOTAL
   !     SCNT(25-36) = COUNT OF VALUES FOR MONTHLY TOTAL
   !     SCNT(13-24) = COUNT OF VALUES FOR ANNUAL TOTAL
   !     SCNT( 1-12) = COUNT OF VALUES FOR GRAND TOTAL

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i6 = 6
   zero = 0.0
   CALL zipr(LSUM, zero, sum)
   CALL zipr(LSUM, zero, scnt)
   blnk(1) = ' '
   dash(1) = '-'
   sumflg = 0
   DO i = 1, SNum
      !       check for summaries in use
      !         at least one summary desired
      IF (TOtave(i) > 0) sumflg = 1
   END DO
   first = 0
   init = 1
   !     interrupt now allowed
   i = 16
   CALL zstcma(i, i1)
   !     but currently, previous is not
   i = 4
   CALL zstcma(i, i0)
   !     compute and print number of lines to expect
   CALL timdif(SDate, EDate, TUnits, TStep, nval)
   !     init current date to start date
   CALL copyi(i6, SDate, date)
   !     be sure no summaries ON less or equal to time units
   i = TUnits - 2
   j = 8 - TUnits
   !       init needed summaries to 0
   IF (i > 0 .AND. j > 0) CALL zipi(i, i0, TOtave(j))
   !     show number of values to be retrieved
   !PRH      IF (TORF.EQ.1) THEN
   !PRHC       don't show message until 1st screen of data displayed
   !PRH        IWRT= -1
   !PRH      ELSE
   !PRHC       going to file, put message to screen right away
   !PRH        IWRT= 1
   !PRH      END IF
   !     always display message right away
   iwrt = 1
   CALL zwnsop(i1, Pthnam)
   sgrp = 61
   ival(1) = nval
   CALL pmxtxi(Messfl, Sclu, sgrp, i1, init, iwrt, i1, ival)

   PAUSE = 0
   count = 0
   lenbuf = BUFMAX / Numdsn
   !     COUNT is cumulated num of values from WDM file
   !     GETNUM is num values got each time from WDM file

   !     print header lines
   IF (TOrf == 2) THEN
      !       put page start character to file
      WRITE(FUnit, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT('1')
      !       put blank line at top of file
      i = 1
      CALL prtstr(FUnit, i, blnk)
   END IF
   !     title of list
   i = 78
   IF (lenstr(i, Title) > 0) THEN
      IF (TOrf == 2) THEN
         CALL prtstr(FUnit, i, Title)
      ELSE
         CALL zbldwr(i, Title, init, -i1, j)
         init = 0
      END IF
      IF (TOrf == 2) THEN
         CALL prtstr(FUnit, i1, blnk)
      ELSE
         CALL zbldwr(i1, blnk, init, -i1, j)
         PAUSE = 2
      END IF
   END IF

   !     definition of - and *
   sgrp = 62
   i = 80
   CALL gettxt(Messfl, Sclu, sgrp, i, tbuff)
   IF (TOrf == 2) THEN
      CALL prtstr(FUnit, i, tbuff)
   ELSE
      CALL zbldwr(i, tbuff, init, -i1, j)
      init = 0
   END IF
   IF (TOrf == 2) THEN
      CALL prtstr(FUnit, i1, blnk)
   ELSE
      CALL zbldwr(i1, blnk, init, -i1, j)
   END IF

   !     determine how much of date string to list
   IF (TUnits <= 3) THEN
      !       eliminate sec only
      numb = 3
      npos = 19
   ELSE IF (TUnits == 4) THEN
      !       eliminate hour:...:sec
      numb = 8
      npos = 14
   ELSE IF (TUnits == 5) THEN
      !       eliminate day:...:sec
      numb = 11
      npos = 11
   ELSE
      !       eliminate all but year
      numb = 15
      npos = 7
   END IF

   !     output headers, start with dashed line
   CALL zipc(WIdth, dash, tbuff)
   tbuff(1) = blnk(1)
   IF (TOrf == 2) THEN
      CALL prtstr(FUnit, WIdth, tbuff)
   ELSE
      CALL zbldwr(WIdth, tbuff, init, -i1, j)
   END IF
   PAUSE = PAUSE + 3
   IF (Numhdr > 0) THEN
      !       headers exist to output
      DO i = 1, Numhdr
         IF (TOrf == 2) THEN
            CALL prtstr(FUnit, WIdth, Headr(1, i))
         ELSE
            CALL zbldwr(WIdth, Headr(1, i), init, -i1, j)
         END IF
      END DO
      !       finish header with another dashed line
      IF (TOrf == 2) THEN
         CALL prtstr(FUnit, WIdth, tbuff)
      ELSE
         CALL zbldwr(WIdth, tbuff, init, -i1, j)
      END IF
      PAUSE = PAUSE + Numhdr + 1
   END IF

   !       begin loop to find and dump data in buffer.
   !       get an optimal buffer size based on smallest group size
   100 CALL wtegrp(date, GRpmax, tdate)
   CALL timdif(date, tdate, TUnits, TStep, getnum)
   !kmf  write (99,*) 'DATE,TDATE,GETNUM',DATE,TDATE,GETNUM
   IF (getnum > lenbuf) THEN
      !         buffer size limited
      getnum = lenbuf
      !         reset end time
      CALL timadd(date, TUnits, TStep, getnum, tdate)
   ELSE IF (getnum < 1) THEN
      !         must be going over group boundary
      getnum = 1
      CALL timadd(date, TUnits, TStep, getnum, tdate)
   END IF
   !         last batch
   IF (count + getnum > nval) getnum = nval - count
   !kmf  write (99,*) 'GETNUM is',GETNUM

   !       fill buffer from WDM file
   ipos = 1
   iret = 1
   id = 0
   Loop_1_2: DO
      !         for each data set in buffer
      id = id + 1
      !         get when print timestep and dataset timestep are same
      CALL tsbwds(Wdmsfl, Dsn(id))
      CALL tsbtim(TUnits, TStep, TRans(id), QFlg)
      CALL tsbget(date, getnum, YX(ipos), retcod)
      IF (retcod/=0) THEN
         !           problem retrieving data for current data set
         !           init portion of buffer to undefined
         saind = 32
         CALL wdbsgr(Wdmsfl, Dsn(id), saind, i1, rtmp, lret)
         !             could not get value for attribute, set to default value
         IF (lret/=0) rtmp = -999999.
         CALL zipr(getnum, rtmp, YX(ipos))
         IF (count == 0) THEN
            !             tell user about problem 1st time through
            CALL zwnsop(i1, Pthnam)
            inum = 2
            ival(1) = Dsn(id)
            ival(2) = retcod
            sgrp = 67
            CALL pmxtxi(Messfl, Sclu, sgrp, i1, i1, i0, inum, ival)
            init = 1
            !             get user exit command value
            CALL zgtret(iret)
            IF (iret == 1) THEN
               !               redisplay headers
               PAUSE = 0
               !               title of list
               i = 78
               IF (lenstr(i, Title) > 0) THEN
                  CALL zbldwr(i, Title, init, -i1, j)
                  init = 0
                  CALL zbldwr(i1, blnk, init, -i1, j)
                  PAUSE = 2
               END IF
               !               definition of - and *
               sgrp = 62
               i = 80
               CALL gettxt(Messfl, Sclu, sgrp, i, tbuff)
               CALL zbldwr(i, tbuff, init, -i1, j)
               CALL zbldwr(i1, blnk, init, -i1, j)
               CALL zipc(WIdth, dash, tbuff)
               tbuff(1) = blnk(1)
               CALL zbldwr(WIdth, tbuff, init, -i1, j)
               PAUSE = PAUSE + 3
               IF (Numhdr > 0) THEN
                  !                 headers exist to output
                  DO i = 1, Numhdr
                     CALL zbldwr(WIdth, Headr(1, i), init, -i1, j)
                  END DO
                  CALL zbldwr(WIdth, tbuff, init, -i1, j)
                  PAUSE = PAUSE + Numhdr + 1
               END IF
            END IF
         END IF
      END IF
      ipos = ipos + getnum
      IF (id >= Numdsn .OR. iret/=1) THEN

         IF (iret == 1) THEN
            !         unload buffer to terminal or file
            inum = 1
            Loop_2_1: DO
               !           increment date with wdms convention
               CALL timadd(date, TUnits, TStep, i1, tdate)
               CALL copyi(i6, tdate, date)
               !           convert to date convention for printing
               CALL timcnv(date)

               IF (TOrf == 1 .AND. pause >= LInes) THEN
                  !             pause for terminal output
                  CALL zbldwr(i0, blnk, i0, i0, j)
                  !             get user exit command value
                  CALL zgtret(iret)
                  PAUSE = 0
                  !             need to initialize screen next time
                  init = 1
               END IF

               IF (iret == 1) THEN
                  flag = 0
                  DO id = 1, Numdsn
                     k = (id - 1) * getnum + inum
                     data(id) = YX(k)
                     !               check for value to be output
                     IF (LOrs == 1) THEN
                        !                 output data values within expected range
                        IF (data(id) > THrsh(1) .AND. data(id) < THrsh(2)) flag = 1
                     ELSE
                        !                 output data values outside expected range
                        dtfg(id) = 0
                        IF (data(id) < THrsh(1) .OR. data(id) > THrsh(2)) THEN
                           flag = 1
                           dtfg(id) = 1
                        END IF
                        IF (first == 0) THEN
                           !                   first time
                           CALL copyr(MAXD, data, odata)
                           first = 1
                        END IF
                        rtmp = odata(id)
                        IF (abs(rtmp) > 1.0E-30) THEN
                           !                   not going to divide by 0
                           IF ((data(id) - rtmp) / rtmp > THrsh(3)) THEN
                              flag = 1
                              dtfg(id) = 1
                           END IF
                           !                   can't divide by zero, so flag if values not identical
                        ELSE IF (abs(data(id) - odata(id)) > 1.0E-20) THEN
                           flag = 1
                           dtfg(id) = 1
                        END IF
                        IF (abs(data(id) - odata(id)) > THrsh(4)) THEN
                           flag = 1
                           dtfg(id) = 1
                        END IF
                     END IF
                     first = 1
                  END DO

                  CALL copyr(MAXD, data, odata)

                  IF (flag == 1) THEN
                     IF (LOrs == 1) THEN
                        !                 list 'good' data
                        CALL prtlin(date, Numdsn, data, WIdth, SGfd, DPla, THrsh, olen, tbuff)
                     ELSE
                        !                 list 'bad' data
                        CALL prtlno(date, Numdsn, data, WIdth, SGfd, DPla, dtfg, olen, tbuff)
                     END IF
                     CALL zipc(numb, blnk, tbuff(npos))
                     IF (TOrf == 2) THEN
                        CALL prtstr(FUnit, WIdth, tbuff)
                     ELSE
                        CALL zbldwr(WIdth, tbuff, init, -i1, j)
                        init = 0
                     END IF
                     PAUSE = PAUSE + 1

                     IF (sumflg == 1) THEN
                        !                 compute sums
                        DO k = 1, SNum
                           IF (TOtave(k) > 0) THEN
                              !                     computing this summary
                              DO id = 1, Numdsn
                                 j = (k - 1) * MAXD + id
                                 IF (data(id) <= THrsh(2) .AND. data(id) >= THrsh(1)) THEN
                                    sum(j) = sum(j) + data(id)
                                    !                           performing average, update count of
                                    ! values
                                    IF (TOtave(k) == 2) scnt(j) = scnt(j) + 1.0
                                 END IF
                              END DO
                           END IF
                        END DO
                     END IF
                  END IF

                  !             print sums if requested
                  !               some summary requested
                  IF (sumflg == 1) CALL prtsum(FUnit, Numdsn, ENdmo, WIdth, date, TOtave, SGfd, &
                        & DPla, THrsh, LSUM, sum, scnt, TOrf, LInes, pause, iret)

                  !PRH            ELSE IF (IRET.EQ.2) THEN
                  !PRHC             back up one screen of values
                  !PRH              CALL TIMADD (DATE,TUNITS,TSTEP,-(2*LINES+1),
                  !PRH                           TDATE)
                  !PRH              CALL COPYI (I6,TDATE,DATE)
                  !PRH              INUM= INUM- 2*LINES
                  !PRH              IRET= 1
                  !PRH              IF (INUM.LT.0) THEN
                  !PRHC               back up past start of this buffer of data
                  !PRH                IF (COUNT.EQ.0) THEN
                  !PRHC                 on first screen, prev same as interrupt
                  !PRH                  IRET= 7
                  !PRH                ELSE
                  !PRHC                 need to get previous buffer of data
                  !PRH                END IF
                  !PRH              END IF
               END IF

               inum = inum + 1
               !           return to regular date convention
               CALL copyi(i6, tdate, date)
               IF (inum > getnum .OR. iret/=1) THEN

                  !         set new date for next batch
                  CALL copyi(i6, tdate, date)

                  !         check for more data
                  count = count + getnum
                  getnum = nval - count
                  !           need to get more than buffer can handle
                  IF (getnum > lenbuf) getnum = lenbuf

                  IF (count >= nval .AND. TOrf == 1 .AND. TOtave(1) == 0 .AND. iret == 1) THEN
                     !           at end and no grand total coming, hold screen
                     CALL zbldwr(i0, blnk, init, i0, j)
                     !           get user exit command value
                     CALL zgtret(iret)
                  END IF
                  EXIT Loop_2_1
               END IF
            END DO Loop_2_1
         END IF

         IF (count < nval .AND. iret == 1) GOTO 100

         IF (TOtave(1) > 0 .AND. iret == 1) THEN
            !       print grand total
            IF (TOtave(1) == 2) THEN
               !         generating average
               DO i = 1, MAXD
                  IF (scnt(i) > 0.0) THEN
                     sum(i) = sum(i) / scnt(i)
                  ELSE
                     sum(i) = -1.0E20
                  END IF
               END DO
            END IF
            IF (TOrf == 2) THEN
               CALL prtstr(FUnit, i1, blnk)
            ELSE
               !         make sure theres room for grand total
               IF (pause + 3 > LInes) THEN
                  !           summary would go beyond page boundary, do on next screen
                  CALL zbldwr(i0, blnk, i0, i0, j)
                  !           get user exit command value
                  CALL zgtret(iret)
                  PAUSE = 0
                  !           need to initialize screen next time
                  init = 1
               END IF
               IF (iret == 1) THEN
                  !           user wants to continue
                  CALL zbldwr(i1, blnk, init, -i1, j)
                  init = 0
               END IF
            END IF
            i = 21
            CALL zipc(i, blnk, tbuff)
            i = WIdth - i
            CALL zipc(i, dash, tbuff(22))
            IF (TOrf == 2) THEN
               CALL prtstr(FUnit, WIdth, tbuff)
            ELSE
               CALL zbldwr(WIdth, tbuff, init, -i1, j)
            END IF
            CALL prtlin(date, Numdsn, sum, WIdth, SGfd, DPla, THrsh, ilen, tbuff)
            IF (TOtave(1) == 1) THEN
               !         total
               sgrp = 64
            ELSE
               !         average
               sgrp = 65
            END IF
            j = 22
            CALL gettxt(Messfl, Sclu, sgrp, j, tbuff)
            IF (TOrf == 2) THEN
               CALL prtstr(FUnit, WIdth, tbuff)
               CALL prtstr(FUnit, i1, blnk)
            ELSE
               CALL zbldwr(WIdth, tbuff, init, -i1, j)
               CALL zbldwr(i0, blnk, init, i0, j)
            END IF
         END IF

         iret = 1
         !     turn off interrupt
         i = 16
         CALL zstcma(i, i0)
         !     finished listing data
         CALL zwnsop(i1, Pthnam)
         sgrp = 66
         CALL prntxt(Messfl, Sclu, sgrp)
         EXIT Loop_1_2
      END IF
   END DO Loop_1_2

END SUBROUTINE tslign


SUBROUTINE prtsum(Funit, Numdsn, Endmo, Wdth, Date, Totave, Sgfd, Dpla, Thrsh, Lsum, Sum, Scnt, &
      & Torf, Lines, Pause, Iret)
   IMPLICIT NONE (TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Lsum
   INTEGER :: Funit
   INTEGER :: Numdsn
   INTEGER, INTENT(IN) :: Endmo
   INTEGER :: Wdth
   INTEGER, DIMENSION(6) :: Date
   INTEGER, INTENT(IN), DIMENSION(5) :: Totave
   INTEGER :: Sgfd
   INTEGER :: Dpla
   REAL, DIMENSION(2) :: Thrsh
   REAL, INTENT(INOUT), DIMENSION(Lsum) :: Sum
   REAL, INTENT(INOUT), DIMENSION(Lsum) :: Scnt
   INTEGER, INTENT(IN) :: Torf
   INTEGER, INTENT(IN) :: Lines
   INTEGER, INTENT(INOUT) :: Pause
   INTEGER, INTENT(INOUT) :: Iret
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(1), SAVE :: blnk, dash
   INTEGER, EXTERNAL :: daymon
   INTEGER :: dchk, i, i0, i1, ie, init, ipos, is, j, nds, olen
   CHARACTER(1), DIMENSION(250) :: tbuff
   EXTERNAL prtlin, prtstr, zbldwr, zgtret, zipc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Print a line of hourly, daily, annual or grand totals as requested.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     FUNIT  - Fortran unit number for output
   !     NUMDSN - number of datasets to output
   !     ENDMO  - end month for annual summary
   !              (9-water year, 12-calendar year)
   !     WDTH   - width of output
   !     DATE   - date/time (yr, mo, dy, hr, mn, sc)
   !     TOTAVE - array containing flags for requested summaries,
   !              0 - none, 1 - summed, 2 - averaged
   !              (2) - annual summary
   !              (3) - monthly summary
   !              (4) - daily summary
   !              (5) - hourly summary
   !     SGFD   - number of significant digits in output
   !     DPLA   - number of decimal places in output
   !     THRSH  - array containing the limits for the output
   !              (1) - minimum value to be output
   !              (2) - maximum value to be output
   !     LSUM   - size of SUM and SCNT arrays (5 times number of
   !              possible datasets)
   !     SUM    - hourly, daily, monthly, annual, grand sums for each
   !              dataset in reverse order
   !     SCNT   - hourly, daily, monthly, annual, grand counts for
   !              each dataset in reverse order to compute averages
   !     TORF   - output to Terminal (1) or File (2) flag
   !     LINES  - number of lines allowed per screen
   !     PAUSE  - counts the number of lines output
   !     IRET   - user exit command value from paused screen

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA dash/'-'/, blnk/' '/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   !     NDS is number of possible dataset used for offsets on do loops
   nds = Lsum / 5

   Iret = 1
   init = 0
   ie = Lsum
   is = ie + 1 - nds
   dchk = Date(5) + Date(6)
   IF (dchk == 0) THEN
      !       print hourly sums
      IF (Totave(5) > 0) THEN
         !         end of hour
         ipos = is
         IF (Totave(5) == 2) THEN
            !           average, not sum
            DO i = is, ie
               IF (Scnt(i) > 0) THEN
                  Sum(i) = Sum(i) / Scnt(i)
               ELSE
                  Sum(i) = -1.0E20
               END IF
            END DO
         END IF
         i = 21
         CALL zipc(i, blnk, tbuff)
         i = Wdth - i
         CALL zipc(i, dash, tbuff(22))
         IF (Torf == 2) THEN
            CALL prtstr(Funit, Wdth, tbuff)
         ELSE
            !           screen output
            IF (Pause + 3 > Lines) THEN
               !             summary would go beyond page boundary, do on next screen
               CALL zbldwr(i0, blnk, i0, i0, j)
               !             get user exit command value
               CALL zgtret(Iret)
               PAUSE = 0
               !             need to initialize screen next time
               init = 1
            END IF
            IF (Iret == 1) THEN
               !             user wants to continue
               CALL zbldwr(Wdth, tbuff, init, -i1, j)
               init = 0
            END IF
         END IF
         CALL prtlin(Date, Numdsn, Sum(ipos), Wdth, Sgfd, Dpla, Thrsh, olen, tbuff)
         i = 3
         CALL zipc(i, blnk, tbuff(19))
         IF (Torf == 2) THEN
            CALL prtstr(Funit, Wdth, tbuff)
            CALL prtstr(Funit, i1, blnk)
         ELSE IF (Iret == 1) THEN
            !           user continuing screen output
            CALL zbldwr(Wdth, tbuff, i0, -i1, j)
            CALL zbldwr(i1, blnk, i0, -i1, j)
         END IF
         PAUSE = PAUSE + 3
         DO i = 1, Numdsn
            j = ipos - 1 + i
            Sum(j) = 0.0
            Scnt(j) = 0.0
         END DO
      END IF

      is = is - nds
      ie = ie - nds
      IF (Date(4) == 24) THEN
         IF (Totave(4) > 0) THEN
            !           print daily sums at end of day
            ipos = is
            IF (Totave(4) == 2) THEN
               !             average, not sum
               DO i = is, ie
                  IF (Scnt(i) > 0) THEN
                     Sum(i) = Sum(i) / Scnt(i)
                  ELSE
                     Sum(i) = -1.0E20
                  END IF
               END DO
            END IF
            i = 21
            CALL zipc(i, blnk, tbuff)
            i = Wdth - i
            CALL zipc(i, dash, tbuff(22))
            IF (Torf == 2) THEN
               CALL prtstr(Funit, Wdth, tbuff)
            ELSE IF (Iret == 1) THEN
               !             user continuing with screen output
               IF (Pause + 3 > Lines) THEN
                  !               summary would go beyond page boundary, do on next screen
                  CALL zbldwr(i0, blnk, i0, i0, j)
                  !               get user exit command value
                  CALL zgtret(Iret)
                  PAUSE = 0
                  !               need to initialize screen next time
                  init = 1
               END IF
               IF (Iret == 1) THEN
                  !               user wants to continue
                  CALL zbldwr(Wdth, tbuff, init, -i1, j)
                  init = 0
               END IF
            END IF
            CALL prtlin(Date, Numdsn, Sum(ipos), Wdth, Sgfd, Dpla, Thrsh, olen, tbuff)
            i = 8
            CALL zipc(i, blnk, tbuff(14))
            IF (Torf == 2) THEN
               CALL prtstr(Funit, Wdth, tbuff)
               CALL prtstr(Funit, i1, blnk)
            ELSE IF (Iret == 1) THEN
               !             user continuing screen output
               CALL zbldwr(Wdth, tbuff, i0, -i1, j)
               CALL zbldwr(i1, blnk, i0, -i1, j)
            END IF
            PAUSE = PAUSE + 3
            DO i = 1, Numdsn
               j = ipos - 1 + i
               Sum(j) = 0.0
               Scnt(j) = 0.0
            END DO
         END IF

         is = is - nds
         ie = ie - nds
         IF (Date(3) == daymon(Date(1), Date(2))) THEN
            IF (Totave(3) > 0) THEN
               !             print monthly sum at end of month
               ipos = is
               IF (Totave(3) == 2) THEN
                  !               average, not sum
                  DO i = is, ie
                     IF (Scnt(i) > 0) THEN
                        Sum(i) = Sum(i) / Scnt(i)
                     ELSE
                        Sum(i) = -1.0E20
                     END IF
                  END DO
               END IF
               i = 21
               CALL zipc(i, blnk, tbuff)
               i = Wdth - i
               CALL zipc(i, dash, tbuff(22))
               IF (Torf == 2) THEN
                  CALL prtstr(Funit, Wdth, tbuff)
               ELSE IF (Iret == 1) THEN
                  !               user continuing with screen output
                  IF (Pause + 3 > Lines) THEN
                     !                 summary would go beyond page boundary, do on next screen
                     CALL zbldwr(i0, blnk, i0, i0, j)
                     !                 get user exit command value
                     CALL zgtret(Iret)
                     PAUSE = 0
                     !                 need to initialize screen next time
                     init = 1
                  END IF
                  IF (Iret == 1) THEN
                     !                 user wants to continue
                     CALL zbldwr(Wdth, tbuff, init, -i1, j)
                     init = 0
                  END IF
               END IF
               CALL prtlin(Date, Numdsn, Sum(ipos), Wdth, Sgfd, Dpla, Thrsh, olen, tbuff)
               i = 11
               CALL zipc(i, blnk, tbuff(11))
               IF (Torf == 2) THEN
                  CALL prtstr(Funit, Wdth, tbuff)
                  CALL prtstr(Funit, i1, blnk)
               ELSE IF (Iret == 1) THEN
                  !               user continuing screen output
                  CALL zbldwr(Wdth, tbuff, i0, -i1, j)
                  CALL zbldwr(i1, blnk, i0, -i1, j)
               END IF
               PAUSE = PAUSE + 3
               DO i = 1, Numdsn
                  j = ipos - 1 + i
                  Sum(j) = 0.0
                  Scnt(j) = 0.0
               END DO
            END IF

            is = is - nds
            ie = ie - nds
            IF (Date(2) == Endmo) THEN
               IF (Totave(2) > 0) THEN
                  !               print annual sum at end of year period
                  ipos = is
                  IF (Totave(2) == 2) THEN
                     !                 average, not sum
                     DO i = is, ie
                        IF (Scnt(i) > 0) THEN
                           Sum(i) = Sum(i) / Scnt(i)
                        ELSE
                           Sum(i) = -1.0E20
                        END IF
                     END DO
                  END IF
                  i = 21
                  CALL zipc(i, blnk, tbuff)
                  i = Wdth - i
                  CALL zipc(i, dash, tbuff(22))
                  IF (Torf == 2) THEN
                     CALL prtstr(Funit, Wdth, tbuff)
                  ELSE IF (Iret == 1) THEN
                     !                 user continuing with screen output
                     IF (Pause + 3 > Lines) THEN
                        !                   summary would go beyond page boundary, do on next screen
                        CALL zbldwr(i0, blnk, i0, i0, j)
                        !                   get user exit command value
                        CALL zgtret(Iret)
                        PAUSE = 0
                        !                   need to initialize screen next time
                        init = 1
                     END IF
                     IF (Iret == 1) THEN
                        !                   user wants to continue
                        CALL zbldwr(Wdth, tbuff, init, -i1, j)
                        init = 0
                     END IF
                  END IF
                  CALL prtlin(Date, Numdsn, Sum(ipos), Wdth, Sgfd, Dpla, Thrsh, olen, tbuff)
                  i = 15
                  CALL zipc(i, blnk, tbuff(7))
                  IF (Torf == 2) THEN
                     CALL prtstr(Funit, Wdth, tbuff)
                     CALL prtstr(Funit, i1, blnk)
                  ELSE IF (Iret == 1) THEN
                     !                 user continuing screen output
                     CALL zbldwr(Wdth, tbuff, i0, -i1, j)
                     CALL zbldwr(i1, blnk, i0, -i1, j)
                  END IF
                  PAUSE = PAUSE + 3
                  DO i = 1, Numdsn
                     j = ipos - 1 + i
                     Sum(j) = 0.0
                     Scnt(j) = 0.0
                  END DO
               END IF
            END IF
         END IF
      END IF
   END IF

END SUBROUTINE prtsum

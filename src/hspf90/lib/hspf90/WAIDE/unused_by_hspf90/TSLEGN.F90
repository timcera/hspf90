!

SUBROUTINE tslegn(Messfl, Sclu, Pthnam, Wdmsfl, Numdsn, Dsn, Tdsn, Title, Numhdr, Headr)
   IMPLICIT NONE(TYPE, EXTERNAL)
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
   INTEGER, INTENT(IN) :: Tdsn
   CHARACTER(1), INTENT(IN), DIMENSION(78) :: Title
   CHARACTER(1), INTENT(IN), DIMENSION(250, Numhdr) :: Headr
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(1) :: blnk, dash
   INTEGER :: count, drow, first, flag, getnum, i, i0, i1, i6, id, ilen, init, inum, ipos, iret, &
         & iwrt, j, k, lenbuf, lret, npos, numb, nval, olen, lpause, qualfg, retcod, saind, &
         & sgrp, sumflg, wrtflg
   REAL, DIMENSION(MAXD) :: data, odata
   INTEGER, DIMENSION(6) :: date, lsdat, tdate
   INTEGER, DIMENSION(300) :: dpos
   INTEGER, DIMENSION(MAXD) :: dtfg
   INTEGER, DIMENSION(2) :: ival
   INTEGER, EXTERNAL :: lenstr
   REAL :: rtmp, zero
   REAL, DIMENSION(LSUM) :: scnt, sum
   CHARACTER(1), DIMENSION(250) :: tbuff
   EXTERNAL copyi, copyr, gettxt, pmxtxi, prntxt, prsued, prtlin, prtlno, q2init, timadd, timcnv, &
         & timdif, tsbget, tsbtim, tsbwds, tsdrow, tsgdat, tslwrt, wdbsgr, wtegrp, zbldwr, &
         & zgtret, zipc, zipi, zipr, zmnsst, zstcma, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Generate time-series listing of specified datasets
   !     with listing parameters as set in common block CTSLST.
   !     Allow editing of time-series values in first column.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     SCLU   - cluster number on message file
   !     PTHNAM - character string of path of options selected to get here
   !     WDMSFL - Fortran unit number of WDM file
   !     NUMDSN - number of data sets in buffer
   !     DSN    - array of data-set numbers in buffer
   !     TDSN   - number of data set for temporarily storing edited data values
   !     TITLE  - character array for title of listing
   !     NUMHDR - number of rows of headers
   !     HEADR  - character array of header info

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     DPOS should be dimensioned by the max number of rows
   !          allowed on an AIDE data screen.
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
   qualfg = 30
   blnk(1) = ' '
   dash(1) = '-'
   wrtflg = 0
   sumflg = 0
   DO i = 1, SNum
      !       check for summaries in use
      !         at least one summary desired
      IF (TOtave(i) > 0) sumflg = 1
   END DO
   first = 0
   !     generate the listing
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
   !     always display message right away
   iwrt = 1
   CALL zwnsop(i1, Pthnam)
   sgrp = 61
   ival(1) = nval
   CALL pmxtxi(Messfl, Sclu, sgrp, i1, init, iwrt, i1, ival)

   lPAUSE = 0
   count = 0
   lenbuf = BUFMAX / Numdsn
   !     COUNT is cumulated num of values from WDM file
   !     GETNUM is num values got each time from WDM file

   !     title of listing
   i = 78
   IF (lenstr(i, Title) > 0) THEN
      CALL zbldwr(i, Title, i1, -i1, j)
      CALL zbldwr(i1, blnk, init, -i1, j)
      lPAUSE = 2
   END IF

   !     definition of - and *
   sgrp = 62
   i = 80
   CALL gettxt(Messfl, Sclu, sgrp, i, tbuff)
   CALL zbldwr(i, tbuff, init, -i1, j)
   init = 0
   i = 1
   CALL zbldwr(i, blnk, init, -i1, j)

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
   CALL zbldwr(WIdth, tbuff, init, -i1, j)
   lPAUSE = lPAUSE + 3
   IF (Numhdr > 0) THEN
      !       headers exist to output
      DO i = 1, Numhdr
         CALL zbldwr(WIdth, Headr(1, i), init, -i1, j)
      END DO
      !       finish header with another dashed line
      CALL zbldwr(WIdth, tbuff, init, -i1, j)
      lPAUSE = lPAUSE + Numhdr + 1
   END IF

   !     init for editing
   CALL zmnsst
   sgrp = 70 + Numdsn
   CALL q2init(Messfl, Sclu, sgrp)
   !     init data row position pointer for all available data rows
   CALL zipi(LInes, i0, dpos)
   drow = 0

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
      !         save start date for group retrieved
      CALL copyi(i6, date, lsdat)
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
               lPAUSE = 0
               !               start with title
               i = 78
               IF (lenstr(i, Title) > 0) THEN
                  CALL zbldwr(i, Title, init, -i1, j)
                  init = 0
                  CALL zbldwr(i1, blnk, init, -i1, j)
                  lPAUSE = 2
               END IF
               !               definition of - and *
               sgrp = 62
               i = 80
               CALL gettxt(Messfl, Sclu, sgrp, i, tbuff)
               CALL zbldwr(i, tbuff, init, -i1, j)
               init = 0
               CALL zbldwr(i1, blnk, init, -i1, j)
               CALL zipc(WIdth, dash, tbuff)
               tbuff(1) = blnk(1)
               CALL zbldwr(WIdth, tbuff, init, -i1, j)
               lPAUSE = lPAUSE + 3
               IF (Numhdr > 0) THEN
                  !                 headers exist to output
                  DO i = 1, Numhdr
                     CALL zbldwr(WIdth, Headr(1, i), init, -i1, j)
                  END DO
                  !                 finish header with another dashed line
                  CALL zbldwr(WIdth, tbuff, init, -i1, j)
                  lPAUSE = lPAUSE + Numhdr + 1
               END IF
               !               re-init for editing
               CALL zmnsst
               sgrp = 70 + Numdsn
               CALL q2init(Messfl, Sclu, sgrp)
            END IF
         END IF
      END IF
      ipos = ipos + getnum
      IF (id >= Numdsn .OR. iret/=1) THEN

         IF (iret == 1) THEN
            !         unload buffer to terminal
            inum = 1
            Loop_2_1: DO
               !           increment date with wdms convention
               CALL timadd(date, TUnits, TStep, i1, tdate)
               CALL copyi(i6, tdate, date)
               !           convert to date convention for printing
               CALL timcnv(date)

               IF (TOrf == 1 .AND. lpause >= LInes) THEN
                  !             allow user to edit 1st column of values
                  CALL tsgdat(drow, dpos, iret)
                  lPAUSE = 0
                  drow = 0
                  !             need to initialize screen next time
                  init = 1
                  !             re-init for next screen
                  sgrp = 70 + Numdsn
                  CALL q2init(Messfl, Sclu, sgrp)
                  !             init data row position pointer for all available data rows
                  CALL zipi(LInes, i0, dpos)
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
                     !               set data values for this row
                     IF (LOrs == 1) THEN
                        !                 list 'good' data
                        CALL prtlin(date, Numdsn, data, WIdth, SGfd, DPla, THrsh, olen, tbuff)
                     ELSE
                        !                 list 'bad' data
                        CALL prtlno(date, Numdsn, data, WIdth, SGfd, DPla, dtfg, olen, tbuff)
                     END IF
                     !               remove portion of date string not needed
                     CALL zipc(numb, blnk, tbuff(npos))
                     !               add another data row
                     drow = drow + 1
                     !               build edit buffer values for screen
                     CALL tsdrow(data(1), drow, Numdsn, olen, tbuff, WIdth, npos, SGfd, DPla, &
                           & LOrs, THrsh, dtfg(1))
                     !                 store offset in data-set array for this data value
                     IF (Tdsn > 0) dpos(drow) = inum
                     lPAUSE = lPAUSE + 1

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
                  IF (sumflg == 1) CALL prsued(Messfl, Sclu, Numdsn, ENdmo, WIdth, date, TOtave, &
                        & SGfd, DPla, THrsh, LSUM, sum, scnt, LInes, lpause, drow, dpos, iret)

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

                  count = count + getnum

                  IF (count < nval .AND. iret == 1) THEN
                     !           at end of data group in YX buffer and more to come
                     IF (drow > 0) THEN
                        !             allow user to edit 1st column of values
                        CALL tsgdat(drow, dpos, iret)
                        lPAUSE = 0
                        drow = 0
                        !             need to initialize screen next time
                        init = 1
                        !             re-init for next screen
                        sgrp = 70 + Numdsn
                        CALL q2init(Messfl, Sclu, sgrp)
                        !             init data row position pointer for all available data rows
                        CALL zipi(LInes, i0, dpos)
                     END IF

                     IF (Tdsn > 0) THEN
                        !             store edited data on temp data set
                        CALL tslwrt(Wdmsfl, Dsn(1), Tdsn, wrtflg, TUnits, TStep, qualfg, lsdat, &
                              & getnum, YX)
                        wrtflg = 1
                     END IF

                     !           check for more data
                     getnum = nval - count
                     !             need to get more than buffer can handle
                     IF (getnum > lenbuf) getnum = lenbuf
                  END IF
                  EXIT Loop_2_1
               END IF
            END DO Loop_2_1
         END IF

         IF (count < nval .AND. iret == 1) GOTO 100

         IF (iret == 1) THEN
            !       continue listing
            IF (TOtave(1) > 0) THEN
               !         print grand total
               IF (TOtave(1) == 2) THEN
                  !           generating average
                  DO i = 1, MAXD
                     IF (scnt(i) > 0.0) THEN
                        sum(i) = sum(i) / scnt(i)
                     ELSE
                        sum(i) = -1.0E20
                     END IF
                  END DO
               END IF
               !         make sure theres room for grand total
               IF (lpause >= LInes) THEN
                  !           summary line would go beyond page boundary, do on next screen
                  !           allow user to edit 1st column of values
                  CALL tsgdat(drow, dpos, iret)
                  !           need to initialize screen next time
                  init = 1
               END IF
               IF (iret == 1) THEN
                  !           user wants to continue
                  CALL prtlin(date, Numdsn, sum, WIdth, SGfd, DPla, THrsh, ilen, tbuff)
                  sgrp = 64
                  j = 22
                  CALL gettxt(Messfl, Sclu, sgrp, j, tbuff)
                  !           add another data row
                  drow = drow + 1
                  !           build edit buffer values for screen
                  CALL tsdrow(sum(1), drow, Numdsn, ilen, tbuff, WIdth, j + 1, SGfd, DPla, LOrs, &
                        & THrsh, dtfg(1))
                  !           allow user to edit 1st column of values
                  CALL tsgdat(drow, dpos, iret)
               END IF
            ELSE
               !         at end and no grand total coming
               !         allow user to edit 1st column of values
               CALL tsgdat(drow, dpos, iret)
            END IF
         END IF

         IF (Tdsn > 0) THEN
            !       store edited data on temp data set
            IF (wrtflg == 0) THEN
               !         no write to temp data set yet, set flag for 1st and only write
               wrtflg = -2
            ELSE
               !         final write to temp data set
               wrtflg = 2
            END IF
            CALL tslwrt(Wdmsfl, Dsn(1), Tdsn, wrtflg, TUnits, TStep, qualfg, lsdat, getnum, YX)
         END IF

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

END SUBROUTINE tslegn


SUBROUTINE tsdrow(Dval, Drow, Numdsn, Olen, Tbuff, Width, Npos, Sgfd, Dpla, Lors, Thrsh, Dtfg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Olen
   REAL, INTENT(IN) :: Dval
   INTEGER :: Drow
   INTEGER, INTENT(IN) :: Numdsn
   CHARACTER(1), DIMENSION(Olen) :: Tbuff
   INTEGER, INTENT(IN) :: Width
   INTEGER, INTENT(IN) :: Npos
   INTEGER :: Sgfd
   INTEGER :: Dpla
   INTEGER, INTENT(IN) :: Lors
   REAL, INTENT(IN), DIMENSION(2) :: Thrsh
   INTEGER, INTENT(IN) :: Dtfg
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(1) :: clen
   INTEGER :: i, i1, ilen, ipos
   REAL, DIMENSION(1) :: rval
   EXTERNAL decprc, q2sctx, q2srbr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Set 2-d parm screen field values for time-series listing
   !     with editing of the first field allowed.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DVAL   - data value for column being edited
   !     DROW   - data row number on 2-d screen
   !     NUMDSN - number of data sets being listed
   !     OLEN   - length of text buffer
   !     TBUFF  - text buffer containing date string and data values
   !     WIDTH  - width available for listing
   !     NPOS   - position in date string after which info is superfluous
   !     SGFD   - significant digits to display for data value
   !     DPLA   - decimal places to display for data value
   !     LORS   - List/Screen values flag
   !              1 - List, 2 - Screen
   !     THRSH  - threshhold values for valid data
   !     DTFG   - valid data value flag,
   !              0 - value ok, 1 - invalid value

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1

   !     do data check and build edit buffer values for screen
   IF ((Lors == 1 .AND. (Dval < Thrsh(1) .OR. Dval > Thrsh(2))) .OR. (Lors == 2 .AND. Dtfg == 0)) &
         THEN
      !       data out of range, set to 'none'
      rval(1) = -999.0
   ELSE
      !       good value
      rval(1) = Dval
   END IF
   !     set precision and decimal places
   CALL decprc(Sgfd, Dpla, rval(1))
   !     set date string for this data row
   clen(1) = Npos - 1
   CALL q2sctx(i1, clen, clen(1), i1, i1, Drow, Tbuff)
   !     set data values for this data row
   CALL q2srbr(i1, i1, i1, Drow, rval(1))
   IF (Numdsn > 1) THEN
      !       set remaining data fields as text strings
      ilen = (Width - 22) / Numdsn
      IF (ilen > 12) ilen = 12
      ipos = ilen + 23
      clen(1) = Olen - ipos + 1
      i = 2
      CALL q2sctx(i1, clen, clen(1), i, i1, Drow, Tbuff(ipos))
   END IF

END SUBROUTINE tsdrow


SUBROUTINE prsued(Messfl, Sclu, Numdsn, Endmo, Wdth, Date, Totave, Sgfd, Dpla, Thrsh, Lsum, Sum, &
      & Scnt, Lines, lPause, Drow, Dpos, Iret)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Lsum
   INTEGER :: Lines
   INTEGER :: Messfl
   INTEGER :: Sclu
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
   INTEGER, INTENT(INOUT) :: lPause
   INTEGER, INTENT(INOUT) :: Drow
   INTEGER, DIMENSION(Lines) :: Dpos
   INTEGER, INTENT(INOUT) :: Iret
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(1), SAVE :: blnk
   CHARACTER(1), DIMENSION(5), SAVE :: chtot
   INTEGER, EXTERNAL :: daymon
   INTEGER :: dchk, i, i0, i1, i5, ie, ipos, is, j, nds, npos, olen, sgrp
   CHARACTER(1), DIMENSION(250) :: tbuff
   EXTERNAL chrchr, prtlin, q2init, tsdrow, tsgdat, zipc, zipi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Print a line of hourly, daily, annual or grand totals as requested.
   !     Allow editing of the first column.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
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
   !     LINES  - number of lines allowed per screen
   !     lPAUSE  - counts the number of lines output
   !     DROW   - counts the number of data rows for the 2-d parm screen
   !     DPOS   - position in data-set being edited of values on 2-d screen
   !     IRET   - user exit command value from paused screen

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA blnk/' '/, chtot/'T', 'o', 't', 'a', 'l'/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i5 = 5
   !     NDS is number of possible dataset used for offsets on do loops
   nds = Lsum / 5

   Iret = 1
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
         !         screen output
         IF (lPause >= Lines) THEN
            !           summary would go beyond page boundary, do on next screen
            !           allow user to edit 1st column of values
            CALL tsgdat(Drow, Dpos, Iret)
            lPAUSE = 0
            Drow = 0
            !           re-init for next screen
            sgrp = 70 + Numdsn
            CALL q2init(Messfl, Sclu, sgrp)
            !           init data row position pointer for all available data rows
            CALL zipi(Lines, i0, Dpos)
         END IF
         IF (Iret == 1) THEN
            !           user wants to continue
            CALL prtlin(Date, Numdsn, Sum(ipos), Wdth, Sgfd, Dpla, Thrsh, olen, tbuff)
            i = 3
            CALL zipc(i, blnk, tbuff(19))
            !           put total label (or part of it) into date string
            CALL chrchr(i, chtot, tbuff(19))
            npos = 23
            !           build edit buffer values for screen
            Drow = Drow + 1
            CALL tsdrow(Sum(ipos), Drow, Numdsn, olen, tbuff, Wdth, npos, Sgfd, Dpla, i1, Thrsh, &
                  & i1)
            lPAUSE = lPAUSE + 1
            DO i = 1, Numdsn
               j = ipos - 1 + i
               Sum(j) = 0.0
               Scnt(j) = 0.0
            END DO
         END IF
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
            !           user continuing with screen output
            IF (lPause >= Lines) THEN
               !             summary would go beyond page boundary, do on next screen
               !             allow user to edit 1st column of values
               CALL tsgdat(Drow, Dpos, Iret)
               lPAUSE = 0
               Drow = 0
               !             re-init for next screen
               sgrp = 70 + Numdsn
               CALL q2init(Messfl, Sclu, sgrp)
               !             init data row position pointer for all available data rows
               CALL zipi(Lines, i0, Dpos)
            END IF
            IF (Iret == 1) THEN
               !             user wants to continue
               CALL prtlin(Date, Numdsn, Sum(ipos), Wdth, Sgfd, Dpla, Thrsh, olen, tbuff)
               i = 8
               CALL zipc(i, blnk, tbuff(14))
               !             put total label into date string
               CALL chrchr(i5, chtot, tbuff(15))
               npos = 21
               !             build edit buffer values for screen
               Drow = Drow + 1
               CALL tsdrow(Sum(ipos), Drow, Numdsn, olen, tbuff, Wdth, npos, Sgfd, Dpla, i1, &
                     & Thrsh, i1)
               lPAUSE = lPAUSE + 1
               DO i = 1, Numdsn
                  j = ipos - 1 + i
                  Sum(j) = 0.0
                  Scnt(j) = 0.0
               END DO
            END IF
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
               !             user continuing with screen output
               IF (lPause >= Lines) THEN
                  !               summary would go beyond page boundary, do on next screen
                  !               allow user to edit 1st column of values
                  CALL tsgdat(Drow, Dpos, Iret)
                  lPAUSE = 0
                  Drow = 0
                  !               re-init for next screen
                  sgrp = 70 + Numdsn
                  CALL q2init(Messfl, Sclu, sgrp)
                  !               init data row position pointer for all available data rows
                  CALL zipi(Lines, i0, Dpos)
               END IF
               IF (Iret == 1) THEN
                  !               user wants to continue
                  CALL prtlin(Date, Numdsn, Sum(ipos), Wdth, Sgfd, Dpla, Thrsh, olen, tbuff)
                  i = 11
                  CALL zipc(i, blnk, tbuff(11))
                  !               put total label into date string
                  CALL chrchr(i5, chtot, tbuff(12))
                  npos = 18
                  !               build edit buffer values for screen
                  Drow = Drow + 1
                  CALL tsdrow(Sum(ipos), Drow, Numdsn, olen, tbuff, Wdth, npos, Sgfd, Dpla, i1, &
                        & Thrsh, i1)
                  lPAUSE = lPAUSE + 1
                  DO i = 1, Numdsn
                     j = ipos - 1 + i
                     Sum(j) = 0.0
                     Scnt(j) = 0.0
                  END DO
               END IF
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
                  !               user continuing with screen output
                  IF (lPause >= Lines) THEN
                     !                 summary would go beyond page boundary, do on next screen
                     !                 allow user to edit 1st column of values
                     CALL tsgdat(Drow, Dpos, Iret)
                     lPAUSE = 0
                     Drow = 0
                     !                 re-init for next screen
                     sgrp = 70 + Numdsn
                     CALL q2init(Messfl, Sclu, sgrp)
                     !                 init data row position pointer for all available data rows
                     CALL zipi(Lines, i0, Dpos)
                  END IF
                  IF (Iret == 1) THEN
                     !                 user wants to continue
                     CALL prtlin(Date, Numdsn, Sum(ipos), Wdth, Sgfd, Dpla, Thrsh, olen, tbuff)
                     i = 15
                     CALL zipc(i, blnk, tbuff(7))
                     !                 put total label into date string
                     CALL chrchr(i5, chtot, tbuff(8))
                     npos = 14
                     !                 build edit buffer values for screen
                     Drow = Drow + 1
                     CALL tsdrow(Sum(ipos), Drow, Numdsn, olen, tbuff, Wdth, npos, Sgfd, Dpla, i1,&
                           & Thrsh, i1)
                     lPAUSE = lPAUSE + 1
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
   END IF

END SUBROUTINE prsued


SUBROUTINE dsntmp(Messfl, Sclu, Wdmsfl, Sdsn, Tdsn, Iret)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Wdmsfl
   INTEGER :: Sdsn
   INTEGER, INTENT(OUT) :: Tdsn
   INTEGER, INTENT(INOUT) :: Iret
   !
   ! Local variable declarations
   !
   INTEGER :: drec, exist, i, i0, i1, ldsn, retcod, sgrp
   INTEGER, EXTERNAL :: wdckdt
   EXTERNAL prntxt, qrespi, wddsck, wddscl, zgtret, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Find and create a temporary data set for storing edited
   !     values for a time-series listing which allows editing.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     WDMSFL - Fortran unit number for WDM file
   !     SDSN   - data-set number to begin searching for free data set
   !     TDSN   - temporary data-set number
   !     IRET   - user exit command value
   !              -1 - user wants back to main List menu

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   !     allow previous command
   i = 4
   CALL zstcma(i, i1)

   !     find first available data set after data set being edited
   ldsn = Sdsn
   Loop_1_1: DO
      ldsn = ldsn + 1
      exist = wdckdt(Wdmsfl, ldsn)
      IF (exist == 0) THEN
         DO

            !       get temporary data set for storing edited values
            sgrp = 70
            CALL qrespi(Messfl, Sclu, sgrp, ldsn)
            !       get user exit command value
            CALL zgtret(Iret)
            IF (Iret == 1 .AND. ldsn > 0) THEN
               !         user wants to continue, make sure data set doesn't exist
               CALL wddsck(Wdmsfl, ldsn, drec, retcod)
               IF (retcod == -81) THEN
                  !           data set doesn't exist, ok to use
                  !           copy label of source to target
                  CALL wddscl(Wdmsfl, Sdsn, Wdmsfl, ldsn, i0, retcod)
               ELSE IF (retcod == 0) THEN
                  !           data set exists, let user know to specify another data set
                  sgrp = 78
                  CALL prntxt(Messfl, Sclu, sgrp)
                  ldsn = 0
                  !           get user exit command value
                  CALL zgtret(Iret)
               END IF
               IF (retcod/=0) THEN
                  !           problem with temp data set specified, try again
                  sgrp = 79
                  CALL prntxt(Messfl, Sclu, sgrp)
                  !           get user exit command value
                  CALL zgtret(Iret)
               END IF
            ELSE IF (Iret == 2) THEN
               !         user wants back to main menu
               Iret = -1
               ldsn = 0
            END IF
            IF (Iret/=2) THEN

               IF (retcod == 0 .AND. ldsn > 0) THEN
                  !       temp data set found and created ok
                  Tdsn = ldsn
               ELSE
                  !       will not be storing edit data on temp data set
                  ldsn = 0
               END IF

               !     turn off previous command
               i = 4
               CALL zstcma(i, i0)
               EXIT Loop_1_1
            END IF
         END DO
      END IF
   END DO Loop_1_1

END SUBROUTINE dsntmp


SUBROUTINE tsgdat(Drow, Dpos, Iret)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PBFMAX.INC'
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOTB.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Drow
   INTEGER, INTENT(IN), DIMENSION(Drow) :: Dpos
   INTEGER :: Iret
   !
   ! Local variable declarations
   !
   INTEGER :: i, i1
   REAL, DIMENSION(1) :: rval
   EXTERNAL q2edit, q2grbr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Allow user to edits 1st column of listed time-series data.
   !     Get edited values from 2-d parm screen containing time-series
   !     data listing.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DROW   - number of data rows on 2-d screen
   !     DPOS   - position in data-set being edited of values on 2-d screen
   !     IRET   - user exit command value from 2-d screen

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1

   !     allow user to edit 1st column of values
   CALL q2edit(Drow, Iret)

   IF (Iret == 1) THEN
      !       user wants to continue
      DO i = 1, Drow
         !         get data values for this data row
         CALL q2grbr(i1, i1, i1, i, rval)
         !           editable value, update value in data-set array
         IF (Dpos(i) > 0) YX(Dpos(i)) = rval(1)
      END DO
   END IF

END SUBROUTINE tsgdat


SUBROUTINE tsdscp(Messfl, Sclu, Wdmsfl, Tdsn, Dsn, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Wdmsfl
   INTEGER :: Tdsn
   INTEGER :: Dsn
   INTEGER, INTENT(INOUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: cnum, iret, sgrp
   INTEGER, DIMENSION(2) :: cval
   EXTERNAL q1edit, q1init, qgetco, qsetco, wddsdl, wddsrn
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Allow user to copy edited data stored on data-set number
   !     TDSN back to the original data-set number DSN.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     WDMSFL - Fortran unit number for WDM file
   !     TDSN   - temporary data-set number for storing edited data
   !     DSN    - original data-set number

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   Retcod = 0
   cval(1) = 2
   cval(2) = 2
   Loop_1_1: DO

      !       init screen info
      sgrp = 80
      CALL q1init(Messfl, Sclu, sgrp)
      !       set character option values
      cnum = 2
      CALL qsetco(cnum, cval)
      !       allow user to specify copy or not
      CALL q1edit(iret)
      IF (iret == 1) THEN
         !         get edited values
         CALL qgetco(cnum, cval)
         IF (cval(1) == 1) THEN
            !           user wants to overwrite old data w/new
            !           first, delete old data set
            CALL wddsdl(Wdmsfl, Dsn, Retcod)
            !             now renumber the new data set to the old
            IF (Retcod == 0) CALL wddsrn(Wdmsfl, Tdsn, Dsn, Retcod)
            !           don't copy back to old data set
         ELSE IF (cval(2) == 2) THEN
            !             don't save edited data
            CALL wddsdl(Wdmsfl, Tdsn, Retcod)
         END IF
      END IF
      IF (iret/=-1) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE tsdscp


SUBROUTINE tslwrt(Wdmsfl, Sdsn, Tdsn, Wrtflg, Tunits, Tstep, Qualfg, Bsdat, Getnum, Yx)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: NRVAL = 1000
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wdmsfl
   INTEGER :: Sdsn
   INTEGER :: Tdsn
   INTEGER, INTENT(IN) :: Wrtflg
   INTEGER :: Tunits
   INTEGER :: Tstep
   INTEGER :: Qualfg
   INTEGER, DIMENSION(6) :: Bsdat
   INTEGER :: Getnum
   REAL, DIMENSION(*) :: Yx
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(6) :: edat, lsdat, sdat
   INTEGER :: i0, i1, nvals, retcod, tdsfrc
   INTEGER, DIMENSION(6), SAVE :: ledat
   REAL, DIMENSION(NRVAL) :: rval
   EXTERNAL timadd, timdif, wdatcp, wdtput, wtdscu, wtfndt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Write edited time-series data values to new data set.
   !     Copy any data from original data set to new data set to
   !     make a complete copy/update of the original.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMSFL - Fortran unit number for WDM file
   !     SDSN   - number of original data set
   !     TDSN   - number of new data set containing edited values
   !     WRTFLG - first, intermediate, or last write to new data set
   !             -2 - first and last write (only one call)
   !             -1 - intermediate write,
   !                  update from last write to start of this one
   !              0 - first write, update from start of source dsn
   !              1 - intermediate write, update from buffer only
   !              2 - last write, update to end of source dsn
   !     TUNITS - time units
   !     TSTEP  - time step
   !     QUALFG - quality code for new data
   !     BSDAT  - starting date of buffer of edited data
   !     GETNUM - number of data values in edited data buffer
   !     YX     - array of edited time-series values

   !     + + + PARAMETERS + + +

   !     + + + SAVES + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   !     get start/end date of original data set
   CALL wtfndt(Wdmsfl, Sdsn, i1, tdsfrc, sdat, edat, retcod)

   IF (Wrtflg <= 0) THEN
      !       write with updates from source dsn
      IF (Wrtflg == -1 .AND. ledat(1) > 0) THEN
         !         update from end of last update
         CALL wdatcp(ledat, lsdat)
      ELSE
         !         update from start of original data set
         CALL wdatcp(sdat, lsdat)
      END IF
      !       determine number of intervals between start of update
      !       and start of edited data being put on new data set
      CALL timdif(lsdat, Bsdat, Tunits, Tstep, nvals)
      IF (nvals > 0) THEN
         !         copy data from original up to start of edited data
         CALL timadd(lsdat, Tunits, Tstep, nvals, ledat)
         CALL wtdscu(Wdmsfl, Sdsn, Wdmsfl, Tdsn, i0, lsdat, ledat, NRVAL, rval, retcod)
      END IF
   END IF

   IF (Getnum > 0) THEN
      !       put edited values on new data set
      CALL wdtput(Wdmsfl, Tdsn, Tstep, Bsdat, Getnum, i1, Qualfg, Tunits, Yx, retcod)
      !       save ending date
      CALL timadd(Bsdat, Tunits, Tstep, Getnum, ledat)
   END IF

   IF (abs(Wrtflg) == 2) THEN
      !       last write, update to end of source data set
      !       determine end date of edited values
      CALL timadd(Bsdat, Tunits, Tstep, Getnum, lsdat)
      !       determine number of intervals between end of edited data
      !       being put on new data set and end of original data-set
      CALL timdif(lsdat, edat, Tunits, Tstep, nvals)
      !         copy data from end of edited data to the
      !         end of original data to the new data set
      IF (nvals > 0) CALL wtdscu(Wdmsfl, Sdsn, Wdmsfl, Tdsn, i0, lsdat, edat, NRVAL, rval, retcod)
   END IF

END SUBROUTINE tslwrt

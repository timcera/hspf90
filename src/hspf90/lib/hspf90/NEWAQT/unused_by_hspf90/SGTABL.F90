!

SUBROUTINE sgwmtt(Messfl, Wdmsfl, Pthnam, Dsncnt, Dsnbuf, Cscenm, Clocnm, Cconnm)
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
   CHARACTER(8), INTENT(IN), DIMENSION(Dsncnt) :: Cscenm
   CHARACTER(8), INTENT(IN), DIMENSION(Dsncnt) :: Clocnm
   CHARACTER(8), INTENT(IN), DIMENSION(Dsncnt) :: Cconnm
   !
   ! Local variable declarations
   !
   INTEGER :: act, dtran, endmon, fout, i, i1, i6, ilen, init, lparm, n, nm, resp, retcod, saind, &
         & sclu, sgrp, stmon, ts, tu, yrcnt
   INTEGER, DIMENSION(NPARM), SAVE :: ardcml, arsdig, parmcd
   CHARACTER(1), DIMENSION(1) :: blnk
   CHARACTER(8) :: cdsid
   INTEGER, EXTERNAL :: daymon, timchk
   INTEGER, DIMENSION(MXDSN) :: deciml, flowfg, sigdig
   INTEGER, DIMENSION(6) :: edate, enddt, sdate, start
   REAL, DIMENSION(366) :: qm
   INTEGER, DIMENSION(2) :: sedate, ssdate
   INTEGER, DIMENSION(6), SAVE :: tdate
   CHARACTER(1), DIMENSION(48, MXDSN) :: title
   CHARACTER(8), DIMENSION(1) :: tpthnm
   EXTERNAL copyi, dtact, dtget, getdat, getfil, gettxt, prntxt, qresp, sgdate, sgspec, sgwtbl, &
         & tbstat, wdbsgi, zipc, zwnsop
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
   !     CSCENM - Scenario name assoc with data in dataset
   !     CLOCNM - Location name assoc with data in dataset
   !     CCONNM - Constituent name assoc with data in dataset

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
   DO i = 1, Dsncnt
      !       set defaults for selected data sets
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
   END DO

   !       do main Table menu
   100 CALL zwnsop(i1, Pthnam)
   sgrp = 1
   CALL qresp(Messfl, sclu, sgrp, resp)

   SELECT CASE (resp)
   CASE (1)
   CASE (2)

      !         specify dates to use
      sclu = 64
      tpthnm(1) = "AOL"
      CALL sgdate(Messfl, sclu, tpthnm)
      sclu = 41
      GOTO 200
   CASE (3)

      !         specify table characteristics
      CALL zwnsop(i1, Pthnam)
      CALL sgspec(Messfl, sclu, Dsncnt, Dsnbuf, sigdig, deciml, title)
      GOTO 200
   CASE (4)

      !         output time-series tables

      !         get dates for current active date set
      CALL dtact(i)
      CALL dtget(i, act, cdsid, start, enddt, ssdate, sedate, tu, ts, dtran)
      stmon = ssdate(1)
      endmon = sedate(1)
      !         match starting and ending months to table start and end months
      start(2) = ssdate(1)
      enddt(2) = sedate(1)
      IF (stmon <= endmon) THEN
         !           number of months is simple to calc
         nm = endmon - stmon + 1
      ELSE
         !           overlaps a year boundary
         nm = 12 - (stmon - endmon) + 1
      END IF

      IF (fout > 0) THEN
         !           output file opened, initialize data set counter
         n = 0
         !             loop through each data set in DSNBUF
         120 n = n + 1
         init = 0
         !             initialize year counter
         yrcnt = 1

         !             set actual beg./end dates for table
         CALL copyi(i6, start(1), sdate)
         sdate(2) = stmon
         CALL copyi(i6, enddt(1), edate)
         edate(2) = endmon
         edate(3) = daymon(edate(1), edate(2))
         WRITE(99, *) "get data for ", Dsnbuf(n)
         WRITE(99, *) "       START ", (start(i), i = 1, 6)
         WRITE(99, *) "         END ", (enddt(i), i = 1, 6)
         WRITE(99, *) "       SDATE ", sdate
         WRITE(99, *) "       EDATA ", edate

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
            CALL getdat(Messfl, sclu, Wdmsfl, Dsnbuf(n), yrcnt, start(1), enddt(1), nm, dtran, &
                  & sdate, edate, tdate, qm, retcod)
            WRITE(99, *) "return code from GETDAT:", retcod
            IF (retcod == 0) THEN
               !                 table the data
               CALL sgwtbl(Wdmsfl, fout, Messfl, sclu, Dsnbuf(n), sdate(1), sdate(2), nm, qm, &
                     & sigdig(n), deciml(n), title(1, n), flowfg(n), Cscenm(n), Clocnm(n), &
                     & Cconnm(n), dtran)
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

END SUBROUTINE sgwmtt


SUBROUTINE sgspec(Messfl, Sclu, Dsncnt, Dsnbuf, Sigdig, Deciml, Title)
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
   CHARACTER(1), DIMENSION(48, Dsncnt) :: Title
   !
   ! Local variable declarations
   !
   INTEGER :: cnum, i, i0, i1, ilen, inum, iret, sgrp
   INTEGER, DIMENSION(3, MXDSN) :: ival
   EXTERNAL q2edit, q2gctf, q2geti, q2init, q2sctf, q2seti, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Specify table characteristics such as data precision
   !     and table titles.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     DSNCNT - count of data sets being tabled
   !     DSNBUF - array of data set numbers
   !     SIGDIG - array of significant digits for data sets being tabled
   !     DECIML - array of decimal places for data sets being tabled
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

END SUBROUTINE sgspec


SUBROUTINE sgwtbl(Wdmfl, Fout, Messfl, Sclu, Dsn, Syr, Smo, Nm, Qm, Sigdig, Decpla, Title, Flowfg, &
      & Cscenm, Clocnm, Cconnm, Dtran)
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
   CHARACTER(8), INTENT(IN) :: Cscenm
   CHARACTER(8), INTENT(IN) :: Clocnm
   CHARACTER(8), INTENT(IN) :: Cconnm
   INTEGER, INTENT(IN) :: Dtran
   !
   ! Local variable declarations
   !
   REAL :: area, bad, sx, x
   CHARACTER(1), SAVE :: blnk
   CHARACTER(1), DIMENSION(4), SAVE :: cday
   INTEGER :: center, dcp, i, ilen, ipos, iy, j, just, k, line, m, n, nsize, olen, retcod, saind, &
         & salen, sgrp, ts, tu, txtlen
   CHARACTER(1), DIMENSION(2) :: chrmon
   CHARACTER(1), DIMENSION(20) :: ctmp
   CHARACTER(8) :: ctran
   CHARACTER(1), DIMENSION(1), SAVE :: dash
   INTEGER, EXTERNAL :: daymon, strlnx
   CHARACTER(52) :: fultxt
   INTEGER, SAVE :: l1, l12, l132, l2, l3, l4, l52, l80
   REAL, SAVE :: large, small, zero
   CHARACTER(1) :: monvr1
   CHARACTER(2) :: monvr2
   CHARACTER(1), DIMENSION(132) :: obuf, obuftm
   CHARACTER(80) :: obuf80
   INTEGER, DIMENSION(6), SAVE :: sdate, tdate
   REAL, DIMENSION(12) :: sday, smax, smin, sum
   CHARACTER(1), DIMENSION(80) :: tbuf
   CHARACTER(31) :: text1
   CHARACTER(32) :: text2
   EXTERNAL carvar, chrchr, cvarar, decchx, gettxt, intchr, lftstr, timdif, wdbsgc, wdbsgr, zipc, &
         & zipr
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
   !     CSCENM - Scenario name assoc with data in dataset
   !     CLOCNM - Location name assoc with data in dataset
   !     CCONNM - Constituent name assoc with data in dataset
   !     DTRAN  - transformation function

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA cday/" ", "D", "a", "y"/
   DATA l1, l2, l3, l4, l12, l52, l80, l132/1, 2, 3, 4, 12, 52, 80, 132/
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

   !     get number for bad data
   saind = 32
   salen = 1
   CALL wdbsgr(Wdmfl, Dsn, saind, salen, bad, retcod)
   !       could not get value for attribute, set to default value
   IF (retcod/=0) bad = -999999.0

   !     get scenario, location, constituent
   IF (Dtran == 0) THEN
      ctran = "AVERAGE"
   ELSE IF (Dtran == 1) THEN
      ctran = "SUMMED "
   ELSE IF (Dtran == 2) THEN
      ctran = "MAXIMUM"
   ELSE IF (Dtran == 3) THEN
      ctran = "MINIMUM"
   END IF
   WRITE(Fout, 99001)

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT("1")
   WRITE(Fout, 99002)
   obuf80 = ctran // " " // Cscenm // " " // Cconnm // " AT " // Clocnm
   CALL cvarar(l80, obuf80, l80, obuftm)
   olen = strlnx(l80, obuftm)
   !     write scenario, location, constituent
   CALL zipc(l132, blnk, obuf)
   ipos = center - (olen) / 2
   IF (ipos < 2) ipos = 2
   ipos = ipos + 1
   CALL chrchr(l80, obuftm, obuf(ipos))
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
            IF (abs(Qm(i) - bad) > 1.0E-9) THEN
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
                  x = area * 53.3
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

END SUBROUTINE sgwtbl

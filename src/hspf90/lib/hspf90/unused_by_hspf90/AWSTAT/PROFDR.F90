!

SUBROUTINE profdr(Messfl, Wdmfl, Igr, Dsncnt, Dsnbmx, Dsnbuf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dsnbmx
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmfl
   INTEGER, INTENT(IN) :: Igr
   INTEGER, INTENT(INOUT) :: Dsncnt
   INTEGER, INTENT(INOUT), DIMENSION(Dsnbmx) :: Dsnbuf
   !
   ! Local variable declarations
   !
   REAL, DIMENSION(2) :: bound
   CHARACTER(1), DIMENSION(80, 35) :: buff
   REAL :: c, clog, cr
   REAL, DIMENSION(35) :: class
   INTEGER, DIMENSION(5, 3) :: cval
   INTEGER :: delfg, fout, i, inum, iplot, iret, iret2, iscn, l, n, nci, precfg, resp, resp2, &
         & rnum, sclu, sgrp, tstufg, wout
   CHARACTER(64) :: flname
   INTEGER, SAVE :: i0, i1, i2, i23, i35
   INTEGER, DIMENSION(35) :: ival
   CHARACTER(8) :: pthnam
   INTEGER, DIMENSION(23) :: wnoy
   INTEGER, DIMENSION(23), SAVE :: wnoyd
   EXTERNAL copyi, fdioop, flodur, getfun, prntxt, prwmse, q1edit, q1init, qfclos, qgetco, qgetr, &
         & qrescn, qresp, qrespi, qsetco, qsetr, zgtret, zipi, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Control the calculation of flow-duration statistics,
   !     flow-duration tables and flow-duration plots.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMFL  - Fortran unit number of users WDM file
   !     IGR    - graphics available flag
   !              1 - graphics available, 2 - graphics not available
   !     DSNCNT - number of data sets in the buffer
   !     DSNBMX - size of data set buffer
   !     DSNBUF - array of data set numbers to be processed

   !     + + + LOCAL VARIABLES   + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA i0, i1, i2, i23, i35/0, 1, 2, 23, 35/
   !            by default, calculate the 7 basin characteristics percents
   DATA wnoyd/1, 1, 2, 2, 1, 1, 2, 2, 1, 1, 1, 2, 1, 1, 1, 1, 2, 1, 1, 2, 1, 1, 1/

   !     + + + END SPECIFICATIONS + + +

   CALL zipi(i35, i0, ival)
   CALL copyi(i23, wnoyd, wnoy)

   !     message file cluster used
   sclu = 152

   !     init output options
   IF (Igr == 1) THEN
      !       init to output graphics
      iplot = 1
   ELSE
      !       graphics not available
      iplot = 0
   END IF
   wout = 1
   iscn = 1
   fout = 0
   flname = "duranl.out"
   !     init period of record and time step/units flags
   precfg = 1
   tstufg = 1
   !     init to default number of intervals
   nci = 35
   bound(1) = 1.0
   bound(2) = 10000.0
   !     set up default class intervals
   cr = (bound(1) / bound(2))**(1.0 / 33.0)
   class(1) = 0.0
   class(2) = bound(1)
   class(nci) = bound(2)
   DO n = 1, 32
      i = nci - n
      class(i) = class(i + 1) * cr
   END DO
   !     WRITE(*,*) 'CLASS',CLASS

   !     round off class intervals
   DO i = 2, nci
      c = class(i)
      clog = alog10(c) + 0.001
      IF (clog < 0.0) clog = clog - 1
      l = int(clog)
      l = l - 1
      c = (c / (10.0**l)) + 0.5
      class(i) = int(c) * (10.0**l)
   END DO

   resp = 1
   !       options:  1-Select, 2-Define, 3-Modify, 4-Analyze, 5-Return
   100 sgrp = 1
   CALL qresp(Messfl, sclu, sgrp, resp)

   !       allow previous
   i = 4
   CALL zstcma(i, i1)

   SELECT CASE (resp)
   CASE (1)
   CASE (2)

      !         modify output options
      CALL fdioop(Messfl, sclu, precfg, tstufg, iplot, iscn, wout, flname, fout)
      IF (iplot >= 1 .AND. Igr == 2) THEN
         !           user wants graphics, but it is not available
         sgrp = 25
         CALL prntxt(Messfl, sclu, sgrp)
         iplot = 0
      END IF
      resp = resp + 1
      GOTO 300
   CASE (3)

      !         class intervals and percents
      resp2 = 1
      GOTO 200
   CASE (4)

      !         do analysis
      IF (Dsncnt > 0) THEN
         !           data sets to analyze
         IF (fout == 0) THEN
            !             no output file open, open default
            CALL getfun(i1, fout)
            flname = "duranl.out"
            OPEN(UNIT = fout, FILE=flname, STATUS="UNKNOWN")
         END IF
         CALL flodur(Messfl, sclu, Wdmfl, Dsncnt, Dsnbuf, iplot, iscn, nci, class, precfg, tstufg, &
               & fout, wout, wnoy)
      ELSE
         !           nothing to analyze
         sgrp = 19
         CALL prntxt(Messfl, sclu, sgrp)
      END IF
      !         turn off previous command
      i = 4
      CALL zstcma(i, i0)
      resp = 1

      !         all done
      GOTO 300
   CASE (5)
      GOTO 300
   END SELECT

   !         select data sets to analyze
   pthnam = "SD      "
   CALL prwmse(Messfl, Wdmfl, Dsnbmx, pthnam, Dsnbuf, Dsncnt)
   !         turn off previous command
   i = 4
   CALL zstcma(i, i0)
   resp = resp + 1
   GOTO 300
   !           options:  1-Standard, 2-User, 3-Percents, 4-Return
   200 sgrp = 6
   CALL qresp(Messfl, sclu, sgrp, resp2)
   IF (resp2 == 2) THEN
      Loop_1_1: DO
         !             User defined number of class intervals
         !               back here on Prev from interval values screen
         iret2 = 0
         sgrp = 8
         CALL qrespi(Messfl, sclu, sgrp, nci)
         !               get user exit command value
         CALL zgtret(iret)
         IF (iret == 1) THEN
            !                 user wants to continue, enter class intervals
            inum = 1
            rnum = 1
            DO i = 1, nci
               ival(i) = i
            END DO
            sgrp = 9
            CALL qrescn(Messfl, sclu, sgrp, inum, rnum, i1, nci, i1, ival, class, cval, buff)
            !                 get user exit command value
            CALL zgtret(iret2)
         END IF
         !               back to # of intervals if Prev
         IF (iret2/=2) EXIT Loop_1_1
      END DO Loop_1_1
   ELSE IF (resp2 == 1) THEN
      Loop_1_2: DO
         !             Standard clas intervals, get bounds
         sgrp = 7
         CALL q1init(Messfl, sclu, sgrp)
         CALL qsetr(i2, bound)
         CALL q1edit(iret)
         IF (iret == 1) THEN
            !                 user wants to continue, enter class intervals
            CALL qgetr(i2, bound)
            !                 set standard number of intervals
            nci = 35
            !                 set up class intervals
            cr = (bound(1) / bound(2))**(1.0 / 33.0)
            class(1) = 0.0
            class(2) = bound(1)
            class(nci) = bound(2)
            DO n = 1, 32
               i = nci - n
               class(i) = class(i + 1) * cr
            END DO
            !                 round off class intervals
            DO i = 2, nci
               c = class(i)
               clog = alog10(c) + 0.001
               IF (clog < 0.0) clog = clog - 1
               l = int(clog)
               l = l - 1
               c = (c / (10.0**l)) + 0.5
               class(i) = int(c) * (10.0**l)
            END DO
         END IF
         !               try again if oops
         IF (iret/=-1) EXIT Loop_1_2
      END DO Loop_1_2
   ELSE IF (resp2 == 3) THEN
      Loop_1_3: DO
         !             Percents WNOY: 1-no, 2-yes
         sgrp = 5
         CALL q1init(Messfl, sclu, sgrp)
         CALL qsetco(i23, wnoy)
         CALL q1edit(iret)
         !                 user wants to continue
         IF (iret == 1) CALL qgetco(i23, wnoy)
         IF (iret/=-1) THEN
            IF (wout == 1) THEN
               !               may be conflict between wout and wnoy(1-23)
               n = 0
               DO i = 1, i23
                  IF (wnoy(i) > 1) n = n + 1
               END DO
               IF (n > 0) THEN
                  !                 wout off, but selected some wnoy, so what...
                  sgrp = 41
                  CALL qresp(Messfl, sclu, sgrp, wout)
               END IF
            END IF
            EXIT Loop_1_3
         END IF
      END DO Loop_1_3
   END IF
   !           back to Modify screen if not Return
   IF (resp2/=4) GOTO 200
   !         turn off previous command
   i = 4
   CALL zstcma(i, i0)
   resp = resp + 1

   !       turn off previous
   300 i = 4
   CALL zstcma(i, i0)

   IF (resp/=5) GOTO 100

   !     close files
   delfg = 0
   CALL qfclos(fout, delfg)

END SUBROUTINE profdr


SUBROUTINE flodur(Messfl, Sclu, Wdmfl, Dsncnt, Dsn, Iplot, Iscn, Nci, Class, Precfg, Tstufg, Fout, &
      & Wout, Wnoy)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: BUFMAX = 3660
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
   INTEGER :: Iscn
   REAL, DIMENSION(Nci) :: Class
   INTEGER, INTENT(INOUT) :: Precfg
   INTEGER, INTENT(IN) :: Tstufg
   INTEGER :: Fout
   INTEGER :: Wout
   INTEGER, DIMENSION(23) :: Wnoy
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: blnk
   INTEGER :: cmptyp, cnum, corm, dtran, errflg, grpflg, i, i0, i1, i24, i50, i6, i60, i80, iclos, &
         & icol, ilen, inum, iret, iwait, ixtyp, j, ldevcd, ldevty, len, lines, n, nmis, npts, &
         & qflg, resp, retcod, rtcmnd, saind, salen, sclux, sgrp, tnum, tstep, tunits, wndflg, &
         & wsid, xtyp
   INTEGER, DIMENSION(35) :: cnuma, numa
   REAL, DIMENSION(35) :: cpcta, pcta, suma
   CHARACTER(1), DIMENSION(24), SAVE :: ctitl
   INTEGER, DIMENSION(2, 3) :: cval
   CHARACTER(1), DIMENSION(80) :: cxlab, ltitle, tbuff
   INTEGER, DIMENSION(6) :: edatim, sdatim
   REAL, DIMENSION(BUFMAX) :: flow
   INTEGER, DIMENSION(7), SAVE :: ichk
   INTEGER, DIMENSION(13) :: ival
   INTEGER, EXTERNAL :: lenstr
   REAL, DIMENSION(6) :: rval
   INTEGER, DIMENSION(12) :: temp
   REAL :: tsuma
   CHARACTER(8), DIMENSION(2), SAVE :: wndnam
   EXTERNAL anprgt, chrchr, ckdate, copyi, ctrstr, dsinfo, fdpctl, gettxt, ggatxb, gplbxb, grfdit, &
         & grfdur, pdnplt, pltone, pmxcnw, pmxtft, pmxtxi, prntxi, prntxt, proplt, pstupw, &
         & q2edit, q2init, q2stib, q2strb, qresp, qrespm, timadd, timdif, wdbsgi, wdtget, wtdate, &
         & wtfndt, zgtret, zipc, zmnsst, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine calculates flow-duration statistics and prints
   !     the flow-duration table and calls routine to plot the flow-
   !     duration data.

   !     + + + HISTORY + + +
   !     kmf 02/01/31  changed to optionally output class values < 0.01

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     SCLU   - cluster number on message file
   !     WDMFL  - Fortran unit number for input direct access file
   !     DSNCNT - count of data sets
   !     DSN    - array of data-set numbers for analysis
   !     IPLOT  - plotting flag, 0- dont plot, 1- log-normal,
   !              2- arith-normal, 3- log-arith, 4- arith-log
   !     ISCN   - results to screen flag, 0-don't, 1-do
   !     NCI    - number of class intervals
   !     CLASS  - array of class interval values
   !     PRECFG - indicates how to determine period of record
   !              1 - use full period of record
   !              2 - use common period of record
   !              3 - user will specify period for each data set
   !     TSTUFG - indicates how to determine time step/units
   !              1 - use data set values
   !              2 - allow user to specify time step/units
   !     FOUT   - Fortran unit number of output file
   !     WOUT   - flag to write percentiles as attributes on wdm file
   !              1 - no, 2- yes
   !     WNOY   - flag for specific percents to be written to wdm file
   !              set of 23 different percents
   !              1 - don't save in wdm file
   !              2 - do save in wdm file

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES   + + +

   !     + + + INTRINSICS + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS   + + +
   DATA ctitl/"F", "l", "o", "w", " ", "d", "u", "r", "a", "t", "i", "o", "n", " ", "c", "u", "r", &
         &"v", "e", " ", " ", " ", " ", " "/
   DATA wndnam/"Modify", "SDAM"/
   DATA ichk/1, 2, 1, 1, 1, 1, 1/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i6 = 6
   i24 = 24
   i50 = 50
   i60 = 60
   i80 = 80
   blnk = " "
   dtran = 1
   errflg = 0
   retcod = 0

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

      DO n = 1, Dsncnt
         !         do analysis for each data set
         !           had problems on last data set, but ok to try the next one
         IF (retcod < 0) retcod = 0
         IF (retcod == 0) THEN
            !           always continue unless user 'Interrupts' analysis
            !           get title from attributes
            CALL zipc(i80, blnk, ltitle)
            CALL dsinfo(Wdmfl, Dsn(n), i60, ltitle)

            DO i = 1, Nci
               numa(i) = 0
               suma(i) = 0.0
            END DO
            nmis = 0

            IF (Precfg/=2) THEN
               !             get start/end dates from data set
               CALL wtfndt(Wdmfl, Dsn(n), i1, j, sdatim, edatim, retcod)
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
            !           get time step/units of data set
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
               !             ok so far
               CALL copyi(i6, edatim, temp(7))
               Loop_2_4: DO
                  !               determine number of values
                  CALL copyi(i6, sdatim, temp)
                  CALL timdif(sdatim, temp(7), tunits, tstep, npts)
                  !                 can only get BUFMAX at a time
                  IF (npts > BUFMAX) npts = BUFMAX

                  !               file being read
                  sgrp = 23
                  CALL pmxcnw(Messfl, Sclu, sgrp, i1, i1, i1, j)
                  !               begin to fill plot array
                  qflg = 30
                  CALL wdtget(Wdmfl, Dsn(n), tstep, sdatim, npts, dtran, qflg, tunits, flow(1), &
                        & retcod)
                  IF (retcod/=0) THEN
                     !                 error reading file, error code &
                     sgrp = 24
                     CALL prntxi(Messfl, Sclu, sgrp, retcod)
                  ELSE
                     !                 begin loop to fill class intervals.
                     DO j = 1, npts
                        IF (flow(j) >= 0.0) THEN
                           i = Nci + 1
                           Loop_4_3: DO
                              i = i - 1
                              IF (flow(j) >= Class(i) .OR. i <= 1) THEN

                                 numa(i) = numa(i) + 1
                                 suma(i) = suma(i) + flow(j)
                                 EXIT Loop_4_3
                              END IF
                           END DO Loop_4_3
                        ELSE
                           !                     count missing values
                           nmis = nmis + 1
                        END IF
                     END DO
                     !                 check adjusted start date with end date
                     CALL timadd(temp, tunits, tstep, npts, sdatim)
                     CALL copyi(i6, temp(7), edatim(1))
                     CALL ckdate(sdatim, edatim, errflg)
                     !                 -1 =sdatim<edatim,  0=they are equal,  1=sdatim>edatim
                     !                 go back to get more data.
                  END IF
                  IF (errflg >= 0 .OR. retcod/=0) EXIT Loop_2_4
               END DO Loop_2_4
            END IF
            IF (retcod == 0) THEN
               !             still ok
               tsuma = 0.0
               tnum = 0
               !             write heading
               ilen = lenstr(i80, ltitle)
               IF (ilen < 50) CALL ctrstr(i50, ltitle(1))
               WRITE(Fout, 99001) ltitle

               !     + + + OUTPUT FORMATS   + + +
               99001 FORMAT("1", /, "                Flow duration curve", /, 1X, 80A1, /)
               sgrp = 20
               CALL pmxtft(Messfl, Fout, Sclu, sgrp)
               DO i = 1, Nci
                  tnum = tnum + numa(i)
                  tsuma = tsuma + suma(i)
               END DO
               cnuma(1) = tnum
               pcta(1) = 0.0
               DO i = 1, Nci
                  pcta(i) = 100.0 * real(numa(i)) / real(tnum)
                  IF (i > 1) cnuma(i) = cnuma(i - 1) - numa(i - 1)
                  cpcta(i) = 100.0 * real(cnuma(i)) / real(tnum)
                  !kmf            revised to optionally print small classes
                  IF (abs(Class(i)) > 0.01 .OR. abs(Class(i)) < 0.0000001) THEN
                     !                 use 2 decimal places
                     WRITE(Fout, 99002) Class(i), numa(i), pcta(i), cnuma(i), cpcta(i)
                     99002 FORMAT(1X, f9.2, i10, f10.2, i10, f10.2)
                  ELSE
                     !                 use 6 decimal places
                     WRITE(Fout, 99003) Class(i), numa(i), pcta(i), cnuma(i), cpcta(i)
                     99003 FORMAT(1X, f9.6, i10, f10.2, i10, f10.2)
                  END IF
               END DO
               IF (nmis > 0) THEN
                  !               add missing values to output file
                  WRITE(Fout, 99004) nmis
                  99004 FORMAT(/, i7, " values were tagged missing and excluded ", &
                        "from analysis.")
               END IF
               IF (Iscn >= 1) THEN
                  !               output results to screen
                  sgrp = 45
                  CALL q2init(Messfl, Sclu, sgrp)
                  icol = 1
                  CALL q2strb(i1, icol, Nci, Class)
                  CALL q2stib(i1, icol, Nci, numa)
                  icol = 2
                  CALL q2strb(i1, icol, Nci, pcta)
                  CALL q2stib(i1, icol, Nci, cnuma)
                  icol = 3
                  CALL q2strb(i1, icol, Nci, cpcta)
                  CALL q2edit(Nci, rtcmnd)
               END IF
               !             compute and output percentiles
               CALL fdpctl(Messfl, Sclu, Nci, Class, cpcta, Fout, Wout, Wdmfl, Dsn(n), Iscn, Wnoy)
               lines = 1
               IF (Iplot >= 1) THEN
                  !               do plotting, set defaults
                  CALL grfdur(Messfl, Sclu, Class, cpcta, ltitle, lines, Nci, Iplot)
                  wsid = 1
                  Loop_2_5: DO
                     !                 do plotting menu
                     sgrp = 18
                     CALL qresp(Messfl, Sclu, sgrp, resp)
                     IF (resp == 1) THEN
                        !                   modify stuff
                        wndnam(1) = "Modify"
                        wndnam(2) = "SDAM"
                        CALL ggatxb(ixtyp)
                        CALL proplt(Messfl, ichk, wndnam, wndflg)
                        CALL ggatxb(xtyp)
                        IF (ixtyp/=xtyp) THEN
                           !                     user changed x axis type so change label
                           len = 80
                           sclux = 153
                           sgrp = 40 + xtyp
                           CALL gettxt(Messfl, sclux, sgrp, len, cxlab)
                           CALL gplbxb(cxlab)
                        END IF
                        IF (wndflg == 1) THEN
                           !                     user changed device
                           IF (cmptyp/=1) THEN
                              !                       not pc, so close old workstation
                              iwait = 0
                              iclos = 1
                              CALL pdnplt(wsid, iclos, iwait)
                           END IF
                        END IF
                     ELSE IF (resp == 2) THEN
                        !                   generate the plot
                        iwait = 0
                        CALL pstupw(wsid, retcod)
                        CALL pltone
                        IF (cmptyp == 1) THEN
                           !                     pc, always close workstation after plot
                           iclos = 1
                        ELSE
                           !                     for other types, just deactivate workstation
                           iclos = 0
                        END IF
                        CALL pdnplt(wsid, iclos, iwait)
                     END IF
                     IF (resp == 3) EXIT Loop_2_5
                  END DO Loop_2_5
               END IF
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

END SUBROUTINE flodur


SUBROUTINE grfdur(Messfl, Sclu, Class, Cpcta, Ltitle, Ncrv, Nci, Iplot)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   REAL, INTENT(IN), DIMENSION(35) :: Class
   REAL, DIMENSION(35) :: Cpcta
   CHARACTER(1), DIMENSION(80) :: Ltitle
   INTEGER :: Ncrv
   INTEGER :: Nci
   INTEGER, INTENT(IN) :: Iplot
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(80), SAVE :: alab
   REAL :: alen
   CHARACTER(1), SAVE :: blnk
   INTEGER, DIMENSION(4) :: bvalfg, tics
   CHARACTER(1), DIMENSION(20), SAVE :: cinvl, cprob
   INTEGER, SAVE :: color, lntyp, patrn, symbl
   INTEGER :: ctype, i, i1, i20, i240, i80, ilen, ix, iy, ncim1, nvar, retcod, sgrp, xtype
   REAL, EXTERNAL :: gausex
   CHARACTER(1), DIMENSION(20, 2) :: lbv
   REAL, DIMENSION(4) :: plmn, plmx
   CHARACTER(1), DIMENSION(240) :: titl
   INTEGER, DIMENSION(2) :: transf, which, ytype
   REAL, DIMENSION(35) :: x, y
   CHARACTER(1), DIMENSION(80) :: ylabl, yxlabl
   REAL, DIMENSION(2) :: ymax, ymin
   EXTERNAL chrchr, gettxt, gpcurv, gpdatr, gplabl, gplbxb, gpncrv, gpscle, gpvar, gpwcxy, lftstr, &
         & scalit, zipc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine fills the common block CPLOT to plot a flow duration
   !     curve.

   !     + + + DUMMY VARIABLES + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - cluster number on message file
   !     CLASS  - top of class interval
   !     CPCTA  - probabilities for first time series
   !     LTITLE - title generated from data set station id or ts type
   !     NCRV   - number of time series to plot
   !     NCI    - number of class intervals
   !     IPLOT  - plotting flag, 0- dont plot, 1- log-normal,
   !              2- arith-normal, 3- log-arith, 4- arith-arith

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA cinvl/"C", "l", "a", "s", "s", " ", "i", "n", "t", "e", "r", "v", "a", "l", " ", " ", " ", &
         &" ", " ", " "/
   DATA cprob/"N", "o", "r", "m", "a", "l", " ", "d", "e", "v", "i", "a", "t", "e", "s", " ", " ", &
         &" ", " ", " "/
   DATA lntyp, symbl, color, patrn/1, 0, 1, 0/
   DATA alab/80*" "/, blnk/" "/

   !     + + + END SPECIFICATIONS + + +

   i1 = 1
   i20 = 20
   i80 = 80
   i240 = 240

   !     variable 1 = percents for flow A
   !     variable 2 = flow class intervals
   nvar = Ncrv + 1
   CALL gpncrv(Ncrv, nvar)

   ilen = 80
   sgrp = 21
   CALL gettxt(Messfl, Sclu, sgrp, ilen, ylabl)
   ilen = 80
   sgrp = 22
   CALL gettxt(Messfl, Sclu, sgrp, ilen, yxlabl)
   !     set up plot title
   CALL zipc(i240, blnk, titl)
   CALL chrchr(i80, Ltitle, titl)
   CALL lftstr(i80, titl(1))

   IF (Iplot <= 2) THEN
      xtype = 6
      transf(2) = 1
   ELSE
      xtype = 1
      transf(2) = 1
   END IF
   IF (Iplot == 1 .OR. Iplot == 3) THEN
      ytype(1) = 2
      transf(1) = 2
   ELSE
      ytype(1) = 1
      transf(1) = 1
   END IF
   ytype(2) = 0
   ctype = 6
   alen = 0.0
   !     set variable labels
   CALL gplabl(xtype, ytype, alen, ylabl, yxlabl, alab, titl)
   CALL gplbxb(yxlabl)

   ncim1 = Nci - 1
   DO i = 1, ncim1
      y(i) = Class(i + 1)
      IF (xtype == 6) THEN
         x(i) = -gausex(0.01 * Cpcta(i + 1))
      ELSE
         x(i) = Cpcta(i + 1)
      END IF
   END DO
   iy = 1
   CALL gpdatr(iy, i1, ncim1, y, retcod)
   !      CALL GPDATR (NCRV,IY,I1,NCIM1,Y,RETCOD)
   ix = 2
   CALL gpdatr(ix, Nci, ncim1, x, retcod)
   !      CALL GPDATR (NCRV,IX,NCI,NCIM1,X,RETCOD)

   CALL gpwcxy(Ncrv, iy, ix)
   which(1) = 1
   which(2) = 4
   ymin(1) = Class(2)
   ymax(1) = Class(Nci)
   ymax(2) = x(1)
   ymin(2) = x(ncim1)
   CALL chrchr(i20, cprob, lbv(1, 2))
   CALL chrchr(i20, cinvl, lbv(1, 1))

   !     set curve type
   CALL gpcurv(ctype, lntyp, symbl, color, patrn, lbv)
   CALL gpvar(ymin, ymax, which, transf, lbv)

   !     generate axis mins and maxs
   IF (xtype == 1) THEN
      CALL scalit(xtype, ymin(2), ymax(2), plmn(4), plmx(4))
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

END SUBROUTINE grfdur


SUBROUTINE grfdit(Ldevty)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ldevty
   !
   ! Local variable declarations
   !
   INTEGER :: devcod, devtyp, ind
   EXTERNAL anprgt, gpdevc, gpinit
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine initializes the graphics buffer for
   !     flow-duration plots.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITION + + +
   !     LDEVTY - graphics device type 1-screen, 2-printer, 3-plotter
   !              4,5-meta files

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     initialize plot common block
   CALL gpinit

   !     set device type
   devtyp = Ldevty
   ind = 39 + Ldevty
   CALL anprgt(ind, devcod)
   CALL gpdevc(devtyp, devcod)

END SUBROUTINE grfdit


SUBROUTINE fdpctl(Messfl, Sclu, Nci, Class, Cpct, Fout, Wout, Wdmsfl, Dsn, Iscn, Wnoy)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nci
   INTEGER :: Messfl
   INTEGER :: Sclu
   REAL, INTENT(IN), DIMENSION(Nci) :: Class
   REAL, INTENT(IN), DIMENSION(Nci) :: Cpct
   INTEGER :: Fout
   INTEGER, INTENT(IN) :: Wout
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER, INTENT(IN) :: Iscn
   INTEGER, INTENT(IN), DIMENSION(23) :: Wnoy
   !
   ! Local variable declarations
   !
   REAL :: diff, fract
   REAL, DIMENSION(23) :: flow, flw
   CHARACTER(13), DIMENSION(23) :: flwtxt
   INTEGER :: i, iret, n, scluio, sgrp
   INTEGER, DIMENSION(23), SAVE :: indx
   CHARACTER(6), DIMENSION(23) :: nam
   CHARACTER(6), DIMENSION(23), SAVE :: name
   INTEGER, DIMENSION(23) :: ndx
   INTEGER, SAVE :: npct, off, prev
   REAL, DIMENSION(23), SAVE :: ptile
   EXTERNAL q1edit, q1init, qsetr, svatrm, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine computes percentile of flow and outputs results
   !     to screen, file or as wdm attributes. Uses linear interpolation
   !     from table of values.

   !     + + + HISTORY + + +
   !     kmf 00/05/09  attribute QEX55P, 55 pctile, was being
   !                   overwritten by the 40 pctile value, indx
   !                   for 40 has been changed from 433 to 435.
   !     kmf 02/01/31  changed to optionally output G format.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - cluster in message file
   !     NCI    - number of class intervals
   !     CLASS  - array of class intervals
   !     CPCT   - array of
   !     FOUT   - Fortran unit number of printed output
   !     WOUT   - flag for saving flows to wdm attributes
   !              1 - don't save
   !              2 - do save
   !     WDMSFL - Fortran unit number of message file
   !     DSN    - data set number
   !     ISCN   - flag for writing results to screen
   !               0 - no screen output
   !              >0 - screen output ok
   !     WNOY   - flag for specific percents to be written to wdm
   !              set of 23 different percents
   !              1 - don't write to wdm file
   !              2 - save in wdm file

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     ERRSUM - array containing counts and retcod for attribute writes
   !              (1) - number of attributes writes attempted
   !              (2) - number of unsuccessfull writes to wdm
   !              (3) - last bad return code from attribute write

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA npct, prev, off/23, 4, 0/
   DATA ptile/99.0, 98.0, 95.0, 90.0, 85.0, 80.0, 75.0, 70.0, 65.0, 60.0, 55.0, 50.0, 45.0, 40.0, &
         & 35.0, 30.0, 25.0, 20.0, 15.0, 10.0, 5.0, 2.0, 1.0/
   DATA indx/427, 428, 211, 212, 429, 430, 213, 214, 431, 432, 433, 215, 434, 435, 436, 437, 216, &
         & 438, 439, 217, 440, 441, 442/
   DATA name/"QEX99P", "QEX98P", "QEX95P", "QEX90P", "QEX85P", "QEX80P", "QEX75P", "QEX70P", &
         &"QEX65P", "QEX60P", "QEX55P", "QEX50P", "QEX45P", "QEX40P", "QEX35P", "QEX30P", "QEX25P",&
         &"QEX20P", "QEX15P", "QEX10P", "QEX05P", "QEX02P", "QEX01P"/

   !     + + + END SPECIFICATIONS + + +

   !     turn off Prev
   CALL zstcma(prev, off)
   !     compute percentiles
   DO n = 1, npct
      !       find location in array for percentile
      i = 0
      Loop_2_1: DO
         i = i + 1
         IF (Cpct(i) <= ptile(n) .OR. i >= Nci) THEN

            !       linearly interpolate
            diff = Class(i) - Class(i - 1)
            fract = (Cpct(i) - ptile(n)) / (Cpct(i) - Cpct(i - 1))
            flow(n) = Class(i) - fract * diff
            EXIT Loop_2_1
         END IF
      END DO Loop_2_1
   END DO

   !     output table to file
   !kmf  revised so very small numbers can be printed, Jan 30, 2002
   !kmf  WRITE (FOUT,2001) (FLOW(N), PTILE(N), N = 1, 17, 8),
   !kmf $                  (FLOW(N), PTILE(N), N = 2, 18, 8),
   !kmf $                  (FLOW(N), PTILE(N), N = 3, 19, 8),
   !kmf $                  (FLOW(N), PTILE(N), N = 4, 20, 8),
   !kmf $                  (FLOW(N), PTILE(N), N = 5, 21, 8),
   !kmf $                  (FLOW(N), PTILE(N), N = 6, 22, 8),
   !kmf $                  (FLOW(N), PTILE(N), N = 7, 23, 8),
   !kmf $                  (FLOW(N), PTILE(N), N = 8, 16, 8)
   DO n = 1, 23
      IF (abs(flow(n)) > 0.01) THEN
         !         two decimal places
         WRITE(flwtxt(n), 99002) flow(n)
         99002 FORMAT(f13.2)
      ELSE
         !         use G format
         WRITE(flwtxt(n), 99003) flow(n)
         99003 FORMAT(g13.6)
      END IF
   END DO
   WRITE(Fout, 99001)(flwtxt(n), ptile(n), n = 1, 17, 8), (flwtxt(n), ptile(n), n = 2, 18, 8), &
         & (flwtxt(n), ptile(n), n = 3, 19, 8), (flwtxt(n), ptile(n), n = 4, 20, 8), &
         & (flwtxt(n), ptile(n), n = 5, 21, 8), (flwtxt(n), ptile(n), n = 6, 22, 8), &
         & (flwtxt(n), ptile(n), n = 7, 23, 8), (flwtxt(n), ptile(n), n = 8, 16, 8)

   !     + + + FORMATS + + +
   !2001 FORMAT (//, 11X, 'Percent time value was exceeded',
   !kmf $        //,  3( '       Flow    % ' ),
   !kmf $         /,  3( '   ---------- ---' ),
   !kmf $         /,( 3(        F13.2,  f4.0 ) ) )
   99001 FORMAT(//, 11X, "Percent time value was exceeded", //, 3("       Flow    % "), /, &
         &3("   ---------- ---"), /, (3(a13, f4.0)))
   !kmf  end change Jan 30, 2002

   IF (Iscn >= 1) THEN
      !       send results to the screen
      sgrp = 38
      CALL q1init(Messfl, Sclu, sgrp)
      CALL qsetr(npct, flow)
      CALL q1edit(iret)
   END IF

   IF (Wout == 2) THEN
      !       check for selected percentiles
      i = 0
      DO n = 1, npct
         IF (Wnoy(n) == 2) THEN
            !           save this flow
            i = i + 1
            nam(i) = name(n)
            ndx(i) = indx(n)
            flw(i) = flow(n)
         END IF
      END DO
      IF (i > 0) THEN
         !         found some selected
         IF (Iscn > 0) THEN
            !           ok to send error messages to screen
            scluio = Sclu
         ELSE
            scluio = 0
         END IF
         sgrp = 39
         CALL svatrm(Messfl, scluio, sgrp, Wdmsfl, Fout, i, Dsn, ndx, nam, flw, iret)
      END IF
   END IF

END SUBROUTINE fdpctl


SUBROUTINE fdioop(Messfl, Sclu, Precfg, Tstufg, Iplot, Iscn, Wout, Filnam, Fout)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER, INTENT(INOUT) :: Precfg
   INTEGER, INTENT(INOUT) :: Tstufg
   INTEGER, INTENT(INOUT) :: Iplot
   INTEGER, INTENT(INOUT) :: Iscn
   INTEGER, INTENT(INOUT) :: Wout
   CHARACTER(64) :: Filnam
   INTEGER :: Fout
   !
   ! Local variable declarations
   !
   INTEGER :: again, retc, rtcmnd, sgrp
   INTEGER, DIMENSION(5) :: ival
   INTEGER, SAVE :: l5, l6, l64, off, prev
   EXTERNAL q1edit, q1init, qgetco, qgtctf, qsetco, qstctf, stflop, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Modify input and output options for flow duration analysis

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - cluster number on message file
   !     PRECFG - period of record option flag
   !              1 - DEFAULT to full availabale period for each dsn
   !              2 - specify a COMMON period to use for all dsn
   !              3 - SPECIFY time period for each dsn
   !     TSTUFG - time step option flag
   !              1 - DEFAULT to time step for each data set
   !              2 - SPECIFY time step to be used for each dsn
   !     IPLOT  - type of graphics output
   !              0 - NONE
   !              1 - LP - logrithmic Y, probability X
   !              2 - AP - arithmetic Y, probability X
   !              3 - LA - logrithmic Y, arithmetic X
   !              4 - AA - arithmetic Y, arithmetic X
   !     ISCN   - screen output option
   !              0 - no statistics information output to screen
   !              1 - output statistics to sscreen
   !     WOUT   - wdm output option
   !              1 - no statistics attributes written
   !              2 - flows written for selected exceedance percents
   !     FILNAM - name for output file
   !     FOUT   - Fortran unit number of output print file,
   !              if not open, this will be 0

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA l5, l6, l64, prev, off/5, 6, 64, 4, 0/

   !     + + + END SPECIFICATIONS + + +

   ival(1) = Precfg
   ival(2) = Tstufg
   ival(3) = Iplot + 1
   ival(4) = Iscn + 1
   ival(5) = Wout
   Loop_1_1: DO

      !       modify output options
      sgrp = 2
      CALL q1init(Messfl, Sclu, sgrp)
      CALL qsetco(l5, ival)
      CALL qstctf(l6, l64, Filnam)
      CALL q1edit(rtcmnd)
      IF (rtcmnd == 1) THEN
         !         user wants to continue, get options
         CALL qgetco(l5, ival)
         Precfg = ival(1)
         Tstufg = ival(2)
         Iplot = ival(3) - 1
         Iscn = ival(4) - 1
         Wout = ival(5)
         !         get file for output
         CALL qgtctf(l6, l64, Filnam)
         again = 0
      ELSE IF (rtcmnd == -1) THEN
         !         oops, try again
         again = 1
      ELSE
         !         assume Prev, leave output options unchanged
         again = 0
      END IF
      IF (again/=1) THEN

         !     turn off Prev
         CALL zstcma(prev, off)

         !     open file for output (ignore return code, for now)
         sgrp = 3
         CALL stflop(Messfl, Sclu, sgrp, Fout, Filnam, retc)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE fdioop

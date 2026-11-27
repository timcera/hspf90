!

SUBROUTINE agener(Messfl, Wdmsfl, Mxndsn, Pthnam, Dsncnt, Dsnbuf)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This routine and the routines it calls are used to perform time
   !     shift and math transformations on time series data.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Mxndsn
   CHARACTER(8), INTENT(IN), DIMENSION(1) :: Pthnam
   INTEGER, INTENT(OUT) :: Dsncnt
   INTEGER, INTENT(INOUT), DIMENSION(Mxndsn) :: Dsnbuf

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMSFL - Fortran unit number of WDM file
   !     MXNDSN - max number of data sets that can be added in one gener session
   !     DSNCNT - count of data sets added in this gener session
   !     DSNBUF - buffer of data set numbers added
   !     PTHNAM - name of path chosen to get here

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: blnk
   INTEGER :: cnum, dsns, dsnt, i, i0, i1, i10, i3, i4, i6, i80, inum, j, newdsn, opcnt, oplen, &
         & option, qualcd, resp, retflg, rnum, sclu, sgrp, srcdsn, status, tardsn, transf, &
         & tstep, tunit, useint
   CHARACTER(1), DIMENSION(80) :: cstr1
   CHARACTER(1), DIMENSION(4) :: ctxt
   INTEGER, DIMENSION(5) :: cval
   INTEGER, DIMENSION(6) :: edate, ssdate, tsdate
   INTEGER, DIMENSION(22) :: ival
   INTEGER, DIMENSION(2) :: mnsel, opval
   REAL, DIMENSION(1) :: rval
   REAL :: value
   CHARACTER(4) :: wdids, wdidt

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL carvar, copyi, cvarar, gnattr, gnmanu, gnmath, gntime, intchr, q1edit, q1init, qgetco,&
         & qgeti, qgetop, qgetr, qgtctf, qsetcb, qsetco, qseti, qsetop, qsetr, qstctf, wid2ua, &
         & wua2id, zcbsst, zipc, zipi, zstcma, zwnsop

   !     + + + KEYWORDS + + +
   !     WDM file, message file

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i3 = 3
   i4 = 4
   i6 = 6
   i10 = 10
   i80 = 80
   blnk = " "
   !     initialize count and buffer of data sets added
   Dsncnt = 0
   CALL zipi(Mxndsn, i0, Dsnbuf)

   !     initialize values for screen
   tardsn = 0
   CALL zipi(i6, i0, tsdate)
   CALL zipi(i6, i0, ssdate)
   CALL zipi(i6, i0, edate)
   qualcd = 0
   tstep = 0
   srcdsn = 0
   option = 4
   useint = 0
   value = 0.0
   tunit = 0
   status = 0
   transf = 0

   sclu = 42
   CALL zwnsop(i1, Pthnam)
   Loop_1_1: DO

      retflg = 0
      !       do 'generate' screen
      !       make previous available
      i = 4
      CALL zstcma(i, i1)
      sgrp = 1
      CALL q1init(Messfl, sclu, sgrp)
      !       set field call back
      CALL qsetcb(i0, i1, i0)
      !       set initial integer values
      !       translate dsn as an id to a wdm file and data set number
      CALL wid2ua(i0, tardsn, j, dsnt, wdidt)
      ival(1) = dsnt
      CALL copyi(i6, tsdate, ival(2))
      CALL copyi(i6, ssdate, ival(8))
      CALL copyi(i6, edate, ival(14))
      ival(20) = tstep
      ival(21) = qualcd
      !       translate dsn as an id to a wdm file and data set number
      CALL wid2ua(i0, srcdsn, j, dsns, wdids)
      ival(22) = dsns
      inum = 22
      CALL qseti(inum, ival)
      !       set option field initial values
      opcnt = 2
      oplen = 2
      mnsel(1) = 1
      mnsel(2) = 1
      opval(1) = option
      opval(2) = useint
      CALL qsetop(opcnt, oplen, mnsel, mnsel, opval)
      !       set initial real values
      rval(1) = value
      rnum = 1
      CALL qsetr(rnum, rval)
      !       set initial character values
      cval(1) = 0
      cval(2) = tunit
      cval(3) = 0
      cval(4) = status
      cval(5) = transf
      cnum = 5
      CALL qsetco(cnum, cval)
      CALL cvarar(i4, wdidt, i4, ctxt(1))
      CALL qstctf(i1, i4, ctxt)
      CALL cvarar(i4, wdids, i4, ctxt(1))
      CALL qstctf(i3, i4, ctxt)
      !       put wdm file unit number into common for call back
      CALL zipc(i80, blnk, cstr1)
      CALL intchr(Wdmsfl, i10, i0, i80, cstr1)
      CALL zcbsst(cstr1)
      !       now edit 'generate' screen
      CALL q1edit(resp)
      IF (resp == 1) THEN
         !         user wants to continue
         retflg = 1
         !         get integer values
         CALL qgeti(inum, ival)
         dsnt = ival(1)
         CALL copyi(i6, ival(2), tsdate)
         CALL copyi(i6, ival(8), ssdate)
         CALL copyi(i6, ival(14), edate)
         tstep = ival(20)
         qualcd = ival(21)
         dsns = ival(22)
         !         get option values
         CALL qgetop(oplen, opval)
         option = opval(1)
         useint = opval(2)
         !         get real values
         CALL qgetr(rnum, rval)
         value = rval(1)
         !         get character values
         CALL qgetco(cnum, cval)
         CALL qgtctf(i1, i4, ctxt)
         CALL carvar(i4, ctxt, i4, wdidt)
         !         translate dsn and wdm file id to a dsnid
         j = 0
         CALL wua2id(j, dsnt, wdidt, tardsn)
         CALL qgtctf(i3, i4, ctxt)
         CALL carvar(i4, ctxt, i4, wdids)
         !         translate dsn and wdm file id to a dsnid
         j = 0
         CALL wua2id(j, dsns, wdids, srcdsn)
         tunit = cval(2)
         status = cval(4)
         transf = cval(5)
         newdsn = 0
         IF (option == 1) THEN
            !           compute math functions
            CALL gnmath(Messfl, sclu, Wdmsfl, tardsn, tsdate, edate, newdsn)
         ELSE IF (option == 2) THEN
            !           transform time step and/or shift in time
            CALL gntime(Messfl, sclu, Wdmsfl, tardsn, srcdsn, status, tsdate, edate, ssdate, &
                  & transf, tstep, tunit, newdsn)
         ELSE IF (option == 3) THEN
            !           manually manipulate data
            CALL gnmanu(Messfl, sclu, Wdmsfl, tardsn, tstep, tunit, tsdate, edate, useint, value, &
                  & newdsn)
         ELSE IF (option == 4) THEN
            !           user wants to return one level up
            retflg = 0
         END IF
         IF (newdsn/=0) THEN
            !           created a new data set, let user modify attributes
            CALL gnattr(Messfl, sclu, Wdmsfl, newdsn)
            IF (Dsncnt < Mxndsn) THEN
               !             return buffer of newly created data set numbers
               Dsncnt = Dsncnt + 1
               Dsnbuf(Dsncnt) = newdsn
            END IF
         END IF
      END IF
      IF (retflg/=1) THEN

         !     make previous unavailable
         i = 4
         CALL zstcma(i, i0)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE agener


SUBROUTINE gnmath(Messfl, Sclu, Wdmsfl, Tardsn, Tsdate, Edate, Newdsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   ! PARAMETER definitions
   INTEGER, PARAMETER :: KSIZ = 100

   !  + + + PURPOSE + + +
   !     Create a new time series from an existing time series by
   !     transforming the time series by mathematical functions.
   !     The user is asked to specify input and output data sets, the
   !     time period to be transformed, and the type of transformation.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Tardsn
   INTEGER, INTENT(IN), DIMENSION(6) :: Tsdate
   INTEGER, INTENT(IN), DIMENSION(6) :: Edate
   INTEGER, INTENT(OUT) :: Newdsn

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     SCLU   - screen cluster number
   !     WDMSFL - Fortran unit number of WDM file
   !     TARDSN - target data set number
   !     TSDATE - target starting date
   !     EDATE  - target ending date
   !     NEWDSN - flag indicating if we have added a data set

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, DIMENSION(24), SAVE :: ndsn

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: blnk
   REAL, DIMENSION(KSIZ) :: c1, c2
   INTEGER, DIMENSION(5) :: clen
   INTEGER :: cnum, drec, dsn2, errflg, fctn, flag, fltabl, i, i0, i1, i10, i2, i4, i5, i64, i80, &
         & in, init, inum, iwrt, j, jlen, k1, kount, ldsn, len, lwdmfl, nin, opcnt, oplen, &
         & resp, retc, rnum, sgrp, sigfig, srcds1, srcds2, tblsiz, tlen, wdmfl2
   REAL :: const1, const2, sum
   CHARACTER(1), DIMENSION(80) :: cstr1
   CHARACTER(1), DIMENSION(126) :: ctxt
   CHARACTER(1), DIMENSION(1) :: dec
   INTEGER, DIMENSION(3) :: dsn, tstep, tunit
   CHARACTER(64) :: fname
   INTEGER, DIMENSION(4) :: ival
   INTEGER, DIMENSION(1) :: mnsel, opval
   REAL, DIMENSION(2) :: rval
   INTEGER, DIMENSION(6, 3) :: start, stop
   CHARACTER(4) :: wdid1, wdid2
   CHARACTER(23) :: wndnam

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: chrdec
   INTEGER, EXTERNAL :: chrint, lenstr, strfnd

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA ndsn/0, 2, 2, 3, 3, 3, 3, 3, 3, 2, 2, 3, 2, 2, 2, 2, 2, 2, 3, 3, 2, 2, 2, 2/

   !  + + + EXTERNALS + + +
   EXTERNAL carvar, getfun, gettxt, gnmexe, intchr, pmxcnw, pmxtxi, pmxtxr, prntxt, prterr, &
         & q1edit, q1init, qfclos, qgetct, qgeti, qgetop, qgetr, qsetcb, qsetct, qseti, qsetop, &
         & qsetr, wdbsgi, wddsck, wddscl, wid2ud, wtfndt, wua2id, zcbsst, zipc, zstcma

   !     + + + KEYWORDS + + +
   !     WDM file, message file

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   i4 = 4
   i5 = 5
   i10 = 10
   i64 = 64
   i80 = 80
   fctn = 1
   srcds1 = 0
   srcds2 = 0
   sigfig = 0
   const1 = 0.0
   const2 = 0.0
   blnk = " "

   !     allow Previous command
   i = 4
   j = 1
   CALL zstcma(i, j)

   !     do second screen for compute
   sgrp = 2
   CALL q1init(Messfl, Sclu, sgrp)
   !     set character call back
   CALL qsetcb(i1, i0, i0)

   !     set option field initial values for math function
   opcnt = 1
   oplen = 1
   mnsel(1) = 1
   opval(1) = fctn
   CALL qsetop(opcnt, oplen, mnsel, mnsel, opval)
   !     set initial integer values
   ival(1) = srcds1
   ival(2) = srcds2
   ival(3) = sigfig
   inum = 3
   CALL qseti(inum, ival)
   !     set initial real values
   rval(1) = const1
   rval(2) = const2
   rnum = 2
   CALL qsetr(rnum, rval)
   !     set initial character values
   cnum = 5
   clen(1) = 64
   clen(2) = 4
   clen(3) = 4
   clen(4) = 5
   clen(5) = 49
   tlen = 126
   CALL zipc(tlen, blnk, ctxt)
   sgrp = 51 + fctn
   CALL gettxt(Messfl, Sclu, sgrp, clen(1), ctxt(1))
   clen(1) = 64
   CALL qsetct(cnum, clen, tlen, ctxt)
   !     put message file unit number, cluster number for call back
   CALL zipc(i80, blnk, cstr1)
   CALL intchr(Messfl, i10, i0, jlen, cstr1(1))
   CALL intchr(Sclu, i10, i0, jlen, cstr1(11))
   CALL zcbsst(cstr1)

   !     now edit second screen
   CALL q1edit(resp)

   !     turn off Previous command
   i = 4
   j = 0
   CALL zstcma(i, j)

   IF (resp == 1) THEN
      !       user wants to continue, get values from screen
      CALL qgetop(oplen, opval)
      fctn = opval(1)
      IF (fctn/=1) THEN
         !         not 'NONE', get integer values
         CALL qgeti(inum, ival)
         srcds1 = ival(1)
         srcds2 = ival(2)
         sigfig = ival(3)
         !         get real values
         CALL qgetr(rnum, rval)
         const1 = rval(1)
         const2 = rval(2)
         !         get character values
         clen(1) = 64
         clen(2) = 4
         clen(3) = 4
         clen(4) = 5
         clen(5) = 49
         tlen = 126
         CALL zipc(tlen, blnk, ctxt)
         CALL qgetct(cnum, clen, tlen, ctxt)
         dsn(1) = Tardsn
         CALL carvar(i4, ctxt(65), i4, wdid1)
         !         translate dsn and wdm file id to a dsnid
         j = 0
         CALL wua2id(j, srcds1, wdid1, ldsn)
         dsn(2) = ldsn
         CALL carvar(i4, ctxt(69), i4, wdid2)
         !         translate dsn and wdm file id to a dsnid
         j = 0
         CALL wua2id(j, srcds2, wdid2, ldsn)
         dsn(3) = ldsn
         nin = ndsn(fctn) - 1
         in = nin + 1
         flag = 0
         DO i = 1, in
            !           check if dsn exists
            CALL wid2ud(i0, dsn(i), lwdmfl, ldsn)
            CALL wddsck(lwdmfl, ldsn, drec, retc)
            IF (retc < 0 .AND. i == 1) THEN
               !             output data set does not exist, copy input attrib
               CALL wid2ud(i0, dsn(2), wdmfl2, dsn2)
               CALL wddscl(wdmfl2, dsn2, lwdmfl, ldsn, i0, retc)
               IF (retc/=0) THEN
                  !               attributes not successfully copied
                  flag = flag + 1
               ELSE
                  !               create and copy ok, let user know
                  ival(1) = dsn(1)
                  ival(2) = dsn(2)
                  sgrp = 90
                  inum = 2
                  CALL pmxtxi(Messfl, Sclu, sgrp, i1, i1, i0, inum, ival)
                  Newdsn = dsn(1)
               END IF
            ELSE IF (retc < 0) THEN
               !             input data set does not exist
               flag = flag + 1
               sgrp = 83
               CALL pmxtxi(Messfl, Sclu, sgrp, i4, i1, i0, i1, dsn(i))
            END IF
            IF (retc == 0) THEN
               !             data set exists, get details
               CALL wdbsgi(lwdmfl, ldsn, 33, i1, tstep(i), retc)
               CALL wdbsgi(lwdmfl, ldsn, 17, i1, tunit(i), retc)
               CALL wtfndt(lwdmfl, ldsn, i1, drec, start(1, i), stop(1, i), retc)
            END IF
         END DO
         IF (flag == 0) THEN
            !           check for compatible time steps
            DO i = 2, ndsn(fctn)
               IF (tunit(1)/=tunit(i) .OR. tstep(1)/=tstep(i)) THEN
                  !               time units/steps not the same
                  flag = flag + 1
                  sgrp = 84
                  ival(1) = tunit(1)
                  ival(2) = tstep(1)
                  ival(3) = tunit(i)
                  ival(4) = tstep(i)
                  CALL pmxtxi(Messfl, Sclu, sgrp, i4, i1, i0, i4, ival)
               END IF
            END DO
         END IF

         IF (flag == 0) THEN
            !           set coefficients
            k1 = dsn(3)
            c1(1) = const1
            c2(1) = const2
            IF (fctn == 2) c2(1) = c1(1)
            IF (fctn == 10) THEN
               !             time series raised to a power, check for decimal
               len = lenstr(i5, ctxt(73))
               dec(1) = "."
               i = strfnd(len, ctxt(73), i1, dec)
               IF (i == 0) THEN
                  !               an integer constant
                  k1 = chrint(len, ctxt(73))
               ELSE
                  !               a real constant
                  c1(1) = chrdec(len, ctxt(73))
                  k1 = 0
               END IF
            END IF
            !             sig figs
            IF (fctn == 22) k1 = sigfig
            IF (flag == 0 .AND. fctn == 24) THEN
               !             File for table?
               CALL getfun(i1, fltabl)
               CALL carvar(clen(3), ctxt(78), i64, fname)
               OPEN(UNIT = fltabl, FILE=fname, ERR=5, STATUS="OLD")
               GOTO 10
               !             flag error in file opening
               5 flag = 1
               10 i = 0
               Loop_1_1: DO
                  i = i + 1
                  READ(fltabl, *, END=15, ERR=15) c1(i), c2(i)
                  IF (i > 1) THEN
                     !                 C1 must be increasing function
                     !                   problem with C1 values
                     IF (c1(i) <= c1(i - 1)) flag = 1
                  END IF
                  IF (i >= KSIZ) THEN
                     i = i + 1
                     EXIT Loop_1_1
                  END IF
               END DO Loop_1_1
               15 tblsiz = i - 1
               !               not enough values read
               IF (tblsiz <= 1) flag = 1
               IF (flag/=0) THEN
                  !               had problem with table file
                  sgrp = 89
                  CALL prntxt(Messfl, Sclu, sgrp)
               END IF
               !             close table file
               i = 0
               CALL qfclos(fltabl, i)
            ELSE IF (flag == 0) THEN
               !             table size is 1 for all other options
               tblsiz = 1
            END IF

            IF (flag == 0) THEN
               !             everything okay, perform computation
               CALL gnmexe(Wdmsfl, dsn, fctn, nin, tstep, tunit, Tsdate, Edate, tblsiz, c1, c2, &
                     & k1, errflg, sum, kount)

               IF (errflg/=0) THEN
                  !               problem with generate
                  wndnam = "Execute (DTGCE) Problem"
                  CALL prterr(Messfl, wndnam, errflg)
               ELSE
                  !               generate performed successfully
                  init = 1
                  iwrt = -1
                  i = 1
                  IF (fctn == 21) THEN
                     !                 output sum of timeseries
                     sgrp = 85
                     rval(1) = sum
                     CALL pmxtxr(Messfl, Sclu, sgrp, i, init, iwrt, i, rval)
                     init = -1
                  END IF
                  IF (kount > 0) THEN
                     !                 some values out of range
                     sgrp = 86
                     ival(1) = kount
                     CALL pmxtxi(Messfl, Sclu, sgrp, i, init, iwrt, i, ival)
                     init = -1
                  END IF
                  !               generate complete
                  sgrp = 87
                  iwrt = 0
                  CALL pmxcnw(Messfl, Sclu, sgrp, i, init, iwrt, j)
               END IF
            END IF
         END IF
      END IF
   END IF

END SUBROUTINE gnmath


SUBROUTINE gntime(Messfl, Sclu, Wdmsfl, Tardsn, Srcdsn, Naoro, Tsdate, Edate, Ssdate, Trnidx, &
      & Tstep, Tunit, Newdsn)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Create a new time series from an existing time series by shifting
   !     the time series in time and/or aggregating or disaggregating the
   !     time series over time.  The user is asked to specify the time
   !     period to be transformed, the shifted start date, time step and
   !     units for the new time series, the number of the output data set,
   !     and the current status of the output data set.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Tardsn
   INTEGER, INTENT(IN) :: Srcdsn
   INTEGER, INTENT(IN) :: Naoro
   INTEGER, INTENT(IN), DIMENSION(6) :: Tsdate
   INTEGER, INTENT(IN), DIMENSION(6) :: Edate
   INTEGER, INTENT(IN), DIMENSION(6) :: Ssdate
   INTEGER, INTENT(IN) :: Trnidx
   INTEGER, INTENT(IN) :: Tstep
   INTEGER, INTENT(IN) :: Tunit
   INTEGER, INTENT(OUT) :: Newdsn

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMSFL - Fortran unit number of WDM file
   !     SCLU   - screen cluster number
   !     TARDSN - data-set number of target
   !     SRCDSN - data-set number of source
   !     NAORO  - status of target; new, append, or overwrite
   !     TSDATE - target starting date
   !     SSDATE - source starting date
   !     EDATE  - source ending date
   !     TRNIDX - transformation function index
   !     TSTEP  - time step of the data set
   !     TUNIT  - time units of the data set
   !     NEWDSN - flag indicating if we have added a data set

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, DIMENSION(6), SAVE :: dtrval

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(2) :: atribi, dsn, indxi
   REAL, DIMENSION(1) :: atribr
   INTEGER :: cmpflg, crtflg, dtran, flag1, flag2, flgts, flgtu, i, i6, init, iwrt, l, lret, maxl,&
         & numi, numr, prtflg, retcod, sgrp
   INTEGER, DIMENSION(6, 3) :: dates
   INTEGER, DIMENSION(6, 2) :: dumdat
   INTEGER, DIMENSION(1) :: indxr
   INTEGER, DIMENSION(6) :: itmp
   INTEGER, DIMENSION(3) :: ival
   CHARACTER(23) :: wndnam

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   !                  ave, sum, max, min, sam, div
   DATA dtrval/0, 1, 2, 3, 0, 1/

   !  + + + EXTERNALS + + +
   EXTERNAL ckbdry, cmptim, copyi, gnttrn, pmxcnw, pmxtxi, prterr, wdainf

   !     + + + KEYWORDS + + +
   !     WDM file, message file

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i6 = 6
   maxl = 10
   init = 0
   iwrt = 0

   dsn(1) = Srcdsn
   dsn(2) = Tardsn
   CALL copyi(i6, Ssdate, dates(1, 1))
   CALL copyi(i6, Edate, dates(1, 2))
   CALL copyi(i6, Tsdate, dates(1, 3))
   dtran = dtrval(Trnidx)

   !     do some more checking before executing
   numi = 2
   indxi(1) = 33
   indxi(2) = 17
   numr = 1
   indxr(1) = 32
   prtflg = 0
   CALL wdainf(Wdmsfl, Srcdsn, numi, numr, indxi, indxr, dumdat, atribi, atribr, lret)
   IF (lret/=0 .AND. lret/=-107) THEN
      !       problem with source data set
      IF (lret == -6) THEN
         !         no data present in data set
         sgrp = 21
         prtflg = 1
      ELSE IF (lret == -81) THEN
         !         data set does not exist
         sgrp = 22
         prtflg = 1
      ELSE IF (lret == -82) THEN
         !         data set exists, but wrong data type
         sgrp = 23
         prtflg = 1
      ELSE
         !         unknown problem
         sgrp = 24
         prtflg = 1
      END IF
   END IF
   IF (prtflg == 1) THEN
      !       need to write error message
      CALL pmxcnw(Messfl, Sclu, sgrp, maxl, init, iwrt, l)
   ELSE
      !       need to check target data set
      CALL wdainf(Wdmsfl, Tardsn, numi, numr, indxi, indxr, dumdat, atribi, atribr, lret)
      IF (Naoro == 1) THEN
         !         expect output data set to not exist
         IF (lret/=-81) THEN
            !           problem because it should not exist
            IF (lret == 0 .OR. lret == -1 .OR. lret == -107) THEN
               !             does exist, but shouldn't
               sgrp = 28
               prtflg = 1
            ELSE IF (lret == -82) THEN
               !             does exist but not time series, shouldn't exist
               sgrp = 26
               prtflg = 1
            ELSE
               !             unknown problem
               sgrp = 27
               prtflg = 1
            END IF
         END IF
         !         expect output data set to exist
      ELSE IF (lret == 0 .OR. lret == -6 .OR. lret == -107) THEN
         !           data set exists, are time steps compatible?
         CALL cmptim(Tunit, Tstep, atribi(2), atribi(1), flgts, flgtu)
         IF (flgts == 1 .OR. flgtu == -1) THEN
            !             time steps are not compatible
            sgrp = 25
            prtflg = 1
         END IF
      ELSE IF (lret == -81) THEN
         !           data set does not exist, but should
         sgrp = 32
         prtflg = 1
      ELSE IF (lret == -82) THEN
         !           dsn exists, but is wrong type, not a time series
         sgrp = 26
         prtflg = 1
      ELSE
         !           unknown problem
         sgrp = 27
         prtflg = 1
      END IF
      IF (prtflg == 0) THEN
         !         are dates compatible with time step
         flag1 = 0
         DO i = 1, 3
            CALL copyi(i6, dates(1, i), itmp)
            CALL ckbdry(itmp, Tstep, Tunit, flag2)
            !             date is not compatible with time step
            IF (flag2/=0) flag1 = 1
         END DO
         IF (flag1 == 1) THEN
            !           date(s) not compatible with time step
            sgrp = 36
            CALL pmxcnw(Messfl, Sclu, sgrp, maxl, init, iwrt, l)
         END IF
      END IF
      IF (prtflg == 1) THEN
         !         need to write error message
         CALL pmxcnw(Messfl, Sclu, sgrp, maxl, init, iwrt, l)
      ELSE IF (flag1 == 0) THEN
         !         input and output defined, ok to transform
         CALL gnttrn(Messfl, Wdmsfl, dsn, Naoro, dates, dtran, Tstep, Tunit, crtflg, cmpflg, &
               & retcod)
         !         display messages upon return from execution
         iwrt = 1
         IF (crtflg == 1) THEN
            !           successfully created new data set
            sgrp = 15
            l = 2
            ival(1) = dsn(1)
            ival(2) = dsn(2)
            CALL pmxtxi(Messfl, Sclu, sgrp, maxl, init, iwrt, l, ival)
            Newdsn = dsn(2)
         ELSE IF (crtflg == 2) THEN
            !           problem creating new data set
            sgrp = 16
            l = 3
            ival(1) = dsn(1)
            ival(2) = dsn(2)
            ival(3) = retcod
            CALL pmxtxi(Messfl, Sclu, sgrp, maxl, init, iwrt, l, ival)
         ELSE IF (crtflg == 3) THEN
            !           problem with tgroup for existing data set
            sgrp = 17
            l = 1
            ival(1) = dsn(2)
            CALL pmxtxi(Messfl, Sclu, sgrp, maxl, init, iwrt, l, ival)
         END IF
         init = 0
         iwrt = 0
         IF (cmpflg == 1) THEN
            !           all data successfully transformed
            sgrp = 14
         ELSE IF (cmpflg == 2) THEN
            !           at least some data not transformed, error in get/put
            wndnam = "Execute (DTGTE) Problem"
            CALL prterr(Messfl, wndnam, retcod)
            sgrp = 18
         ELSE IF (cmpflg == 3) THEN
            !           none of the data transformed
            sgrp = 19
         END IF
         CALL pmxcnw(Messfl, Sclu, sgrp, maxl, init, iwrt, l)
      END IF
   END IF

END SUBROUTINE gntime


SUBROUTINE gnmanu(Messfl, Sclu, Wdmsfl, Tardsn, Tstep, Tunit, Tsdate, Edate, Useint, Value, &
      & Newdsn)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Create a new time series from scratch.
   !     The user is asked to specify data set, the time
   !     period to be manipulated, and the fill value.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Tardsn
   INTEGER, INTENT(IN) :: Tstep
   INTEGER, INTENT(IN) :: Tunit
   INTEGER, INTENT(IN), DIMENSION(6) :: Tsdate
   INTEGER, INTENT(IN), DIMENSION(6) :: Edate
   INTEGER, INTENT(IN) :: Useint
   REAL, INTENT(IN) :: Value
   INTEGER, INTENT(OUT) :: Newdsn

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - unit number of message file with attributes
   !     SCLU   - screen cluster number
   !     WDMSFL - Fortran unit number of WDM file
   !     TARDSN - data-set number of data set to manipulate
   !     TSTEP  - time step of the data set
   !     TUNIT  - time units of the data set
   !     TSDATE - requested start date and time
   !     EDATE  - requested stop date and time
   !     USEINT - interpolate(2) or use value(1) flag
   !     VALUE  - real coefficient to use as fill value or interpolate to
   !     NEWDSN - flag indicating if we have added a data set

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: crecod, errcod, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL gmanex, prntxt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     execute computation
   CALL gmanex(Messfl, Wdmsfl, Tardsn, Tstep, Tunit, Tsdate, Edate, Useint, Value, errcod, crecod)
   IF (crecod == 1) THEN
      !       new data set created successfully
      sgrp = 141
      CALL prntxt(Messfl, Sclu, sgrp)
      Newdsn = Tardsn
   ELSE IF (crecod == 2) THEN
      !       some problem creating new data set
      sgrp = 142
      CALL prntxt(Messfl, Sclu, sgrp)
   END IF
   IF (errcod == 0) THEN
      !       manipulation performed successfully
      sgrp = 143
      CALL prntxt(Messfl, Sclu, sgrp)
   ELSE IF (errcod == 1) THEN
      !       problem getting previous value to interpolate
      sgrp = 144
      CALL prntxt(Messfl, Sclu, sgrp)
   ELSE IF (errcod == 2) THEN
      !       problem writing to data set
      sgrp = 145
      CALL prntxt(Messfl, Sclu, sgrp)
   ELSE IF (errcod == 3) THEN
      !       no data set to get previous value to interpolate
      sgrp = 146
      CALL prntxt(Messfl, Sclu, sgrp)
   END IF

END SUBROUTINE gnmanu


SUBROUTINE zcbfl1(Cfld, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Call back routine to set dates based on data set returned.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cfld
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !     CFLD   - field number to call back
   !     RETCOD - call back return code

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(2) :: atribi, indxi, opval
   REAL, DIMENSION(1) :: atribr
   INTEGER :: cnum, dsn, i0, i1, i2, i3, i4, i6, i80, ilen, inum, lret, lwdmfl, numi, numr, oplen,&
         & srcdsn, status, transf, tstep, tunit, wdmsfl
   CHARACTER(1), DIMENSION(80) :: cstr1
   CHARACTER(1), DIMENSION(4) :: ctxt
   INTEGER, DIMENSION(5) :: cval
   INTEGER, DIMENSION(6, 2) :: dates
   INTEGER, DIMENSION(6) :: edate, sdate
   INTEGER, DIMENSION(1) :: indxr
   INTEGER, DIMENSION(22) :: ival
   CHARACTER(4) :: wdids, wdidt

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chrint, lenstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL carvar, copyi, cvarar, qgetco, qgeti, qgetop, qgtctf, qsetco, qseti, qstctf, timadd, &
         & wch2ud, wdainf, zcbgst, zipi, zrfrsh

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Cfld <= 5 .OR. Cfld == 29 .OR. Cfld == 30) THEN
      !       this is the field we need to check, go ahead
      inum = 22
      tstep = 0
      tunit = 0
      i0 = 0
      i1 = 1
      i2 = 2
      i3 = 3
      i4 = 4
      i6 = 6
      i80 = 80
      CALL zipi(i6, i0, sdate)
      CALL zipi(i6, i0, edate)
      !       get integer values
      CALL qgeti(inum, ival)
      dsn = ival(1)
      srcdsn = ival(22)
      !       get character values
      cnum = 5
      CALL qgetco(cnum, cval)
      tunit = cval(2)
      status = cval(4)
      transf = cval(5)
      CALL qgtctf(i1, i4, ctxt)
      CALL carvar(i4, ctxt, i4, wdidt)
      CALL qgtctf(i3, i4, ctxt)
      CALL carvar(i4, ctxt, i4, wdids)
      !       get option values
      oplen = 2
      CALL qgetop(oplen, opval)
      IF (wdidt/="none" .AND. wdids/="none") THEN
         !         find default values for dates, tstep
         numi = 2
         indxi(1) = 33
         indxi(2) = 17
         numr = 1
         indxr(1) = 32
         !         get wdm file unit number from common
         CALL zcbgst(cstr1)
         ilen = lenstr(i80, cstr1)
         wdmsfl = chrint(ilen, cstr1)
         IF (opval(1)/=2) THEN
            !           for compute or manual options set dates based on tardsn
            CALL wch2ud(wdidt, lwdmfl)
            CALL wdainf(lwdmfl, dsn, numi, numr, indxi, indxr, dates, atribi, atribr, lret)
         ELSE
            !           for transformation options set dates based on srcdsn
            CALL wch2ud(wdids, lwdmfl)
            CALL wdainf(lwdmfl, srcdsn, numi, numr, indxi, indxr, dates, atribi, atribr, lret)
         END IF
         IF (lret == 0 .OR. lret == -107) THEN
            !           data available, some attributes may be missing
            !             tstep attribute exists
            IF (atribi(1)/=-999) tstep = atribi(1)
            !             tunit attribute exists
            IF (atribi(2)/=-999) tunit = atribi(2)
            IF (opval(1) == 3) THEN
               !             doing manual manipulation, start should be end of avail
               CALL copyi(i6, dates(1, 2), sdate(1))
               IF (dates(1, 2) == 0) THEN
                  !               no starting date, make ending date zero too
                  CALL copyi(i6, dates(1, 2), edate(1))
               ELSE
                  !               starting date exists, calculate ending date
                  CALL timadd(dates(1, 2), tunit, tstep, i1, edate)
               END IF
            ELSE
               !             doing transformation or compute, show complete range
               CALL copyi(i6, dates(1, 1), sdate(1))
               CALL copyi(i6, dates(1, 2), edate(1))
            END IF
            IF (opval(1)/=2) THEN
               !             looking at target data set
               !               must change status, its not new
               IF (status == 1) status = 2
            END IF
         ELSE IF (lret == -81) THEN
            !           no data set, status must be new
            !             looking at target data set
            IF (opval(1)/=2) status = 1
         END IF
         IF (opval(1) == 2) THEN
            !           still need to look at target data set
            CALL wch2ud(wdidt, lwdmfl)
            CALL wdainf(lwdmfl, dsn, numi, numr, indxi, indxr, dates, atribi, atribr, lret)
            IF (lret == 0 .OR. lret == -107) THEN
               !             looking at target data set
               !               must change status, its not new
               IF (status == 1) status = 2
            ELSE IF (lret == -81) THEN
               !             no data set, status must be new
               !             looking at target data set
               status = 1
            END IF
         END IF
         inum = 22
         ival(1) = dsn
         CALL copyi(i6, sdate(1), ival(2))
         CALL copyi(i6, sdate(1), ival(8))
         CALL copyi(i6, edate(1), ival(14))
         ival(20) = 0
         ival(21) = tstep
         ival(22) = srcdsn
         CALL qseti(inum, ival)
         !         set character values
         cval(1) = 0
         cval(2) = tunit
         cval(3) = 0
         cval(4) = status
         cval(5) = transf
         cnum = 5
         CALL qsetco(cnum, cval)
         CALL cvarar(i4, wdidt, i4, ctxt(1))
         CALL qstctf(i1, i4, ctxt)
         CALL cvarar(i4, wdids, i4, ctxt(1))
         CALL qstctf(i3, i4, ctxt)
         CALL zrfrsh(i1)
      END IF
   END IF

END SUBROUTINE zcbfl1


SUBROUTINE zcbch1(Cfld, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Call back routine to set function based on math option selected.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cfld
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !     CFLD   - field number to call back
   !     RETCOD - call back return code

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: blnk
   INTEGER :: clen, i1, i10, i64, messfl, oplen, sclu, sgrp
   CHARACTER(1), DIMENSION(80) :: cstr1
   CHARACTER(1), DIMENSION(64) :: ctxt
   INTEGER, DIMENSION(1) :: opval

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chrint

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL gettxt, qgetop, qstctf, zcbgst, zipc, zrfrsh

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Cfld <= 24) THEN
      !       this is the field we need to check, go ahead
      i1 = 1
      i10 = 10
      i64 = 64
      oplen = 1
      CALL qgetop(oplen, opval)
      IF (opval(1) >= 1) THEN
         !         an option selected, so ahead
         !         set initial character values
         blnk = " "
         CALL zipc(i64, blnk, ctxt)
         !         get message file unit number, cluster number from common
         CALL zcbgst(cstr1)
         messfl = chrint(i10, cstr1(1))
         sclu = chrint(i10, cstr1(11))
         !         get function from message file, put on screen
         sgrp = 51 + opval(1)
         clen = 64
         CALL gettxt(messfl, sclu, sgrp, clen, ctxt(1))
         CALL qstctf(i1, i64, ctxt)
         CALL zrfrsh(i1)
      END IF
   END IF

END SUBROUTINE zcbch1


SUBROUTINE gnattr(Messfl, Sclu, Wdmsfl, Dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     allow user to edit basic attributes on newly created data set

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     SCLU   - screen cluster number
   !     WDMSFL - Fortran unit number of WDM file
   !     DSN    - target data set number

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: blnk
   INTEGER, DIMENSION(7) :: clen
   INTEGER :: cnum, i0, inum, istaid, j, ldsn, resp, retcod, saind, salen, sgrp, tcode, tlen, &
         & tsstep
   CHARACTER(1), DIMENSION(120) :: ctxt
   CHARACTER(1), DIMENSION(8) :: idcons, idlocn, idscen
   INTEGER, DIMENSION(4) :: ival
   CHARACTER(1), DIMENSION(16) :: staid
   CHARACTER(1), DIMENSION(48) :: stanam
   CHARACTER(1), DIMENSION(4) :: tstype
   CHARACTER(4) :: wdid

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, cvarar, q1edit, q1init, qgetct, qgeti, qsetct, qseti, wdbsac, wdbsai, wdbsgc, &
         & wdbsgi, wid2ua, zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   blnk = " "
   !     get attributes for this data set
   !     get attribute for integer station id
   saind = 51
   salen = 1
   CALL wdbsgi(Wdmsfl, Dsn, saind, salen, istaid, retcod)
   !       this attribute does not exist
   IF (retcod < 0) istaid = -999
   !     get attribute for tcode
   saind = 17
   salen = 1
   CALL wdbsgi(Wdmsfl, Dsn, saind, salen, tcode, retcod)
   !       this attribute does not exist
   IF (retcod < 0) tcode = -999
   !     get attribute for tsstep
   saind = 33
   salen = 1
   CALL wdbsgi(Wdmsfl, Dsn, saind, salen, tsstep, retcod)
   !       this attribute does not exist
   IF (retcod < 0) tsstep = -999
   !     get attribute for station id
   saind = 2
   salen = 16
   CALL wdbsgc(Wdmsfl, Dsn, saind, salen, staid, retcod)
   !       this attribute does not exist
   IF (retcod < 0) CALL zipc(salen, blnk, staid)
   !     get attribute for tstype
   saind = 1
   salen = 4
   CALL wdbsgc(Wdmsfl, Dsn, saind, salen, tstype, retcod)
   !       this attribute does not exist
   IF (retcod < 0) CALL zipc(salen, blnk, tstype)
   !     get attribute for station name
   saind = 45
   salen = 48
   CALL wdbsgc(Wdmsfl, Dsn, saind, salen, stanam, retcod)
   !       this attribute does not exist
   IF (retcod < 0) CALL zipc(salen, blnk, stanam)
   !     get attribute for scenario name
   saind = 288
   salen = 8
   CALL wdbsgc(Wdmsfl, Dsn, saind, salen, idscen, retcod)
   !       this attribute does not exist
   IF (retcod < 0) CALL zipc(salen, blnk, idscen)
   !     get attribute for constituent name
   saind = 289
   salen = 8
   CALL wdbsgc(Wdmsfl, Dsn, saind, salen, idcons, retcod)
   !       this attribute does not exist
   IF (retcod < 0) CALL zipc(salen, blnk, idcons)
   !     get attribute for location name
   saind = 290
   salen = 8
   CALL wdbsgc(Wdmsfl, Dsn, saind, salen, idlocn, retcod)
   !       this attribute does not exist
   IF (retcod < 0) CALL zipc(salen, blnk, idlocn)

   sgrp = 10
   CALL q1init(Messfl, Sclu, sgrp)
   !     translate dsn as an id to a wdm file and data set number
   CALL wid2ua(i0, Dsn, j, ldsn, wdid)
   !     set initial integer values
   ival(1) = ldsn
   ival(2) = istaid
   ival(3) = tcode
   ival(4) = tsstep
   inum = 4
   CALL qseti(inum, ival)
   !     set initial character values
   cnum = 7
   clen(1) = 4
   CALL cvarar(clen(1), wdid, clen(1), ctxt(1))
   clen(2) = 16
   CALL chrchr(clen(2), staid, ctxt(5))
   clen(3) = 4
   CALL chrchr(clen(3), tstype, ctxt(21))
   clen(4) = 48
   CALL chrchr(clen(4), stanam, ctxt(25))
   clen(5) = 8
   CALL chrchr(clen(5), idscen, ctxt(73))
   clen(6) = 8
   CALL chrchr(clen(6), idlocn, ctxt(81))
   clen(7) = 8
   CALL chrchr(clen(7), idcons, ctxt(89))
   tlen = 96
   CALL qsetct(cnum, clen, tlen, ctxt)
   !     now edit screen
   CALL q1edit(resp)
   IF (resp == 1) THEN
      !       user wants to continue
      !       get integer values
      CALL qgeti(inum, ival)
      ldsn = ival(1)
      istaid = ival(2)
      tcode = ival(3)
      tsstep = ival(4)
      !       get character values
      CALL qgetct(cnum, clen, tlen, ctxt)
      CALL chrchr(clen(2), ctxt(5), staid)
      CALL chrchr(clen(3), ctxt(21), tstype)
      CALL chrchr(clen(4), ctxt(25), stanam)
      CALL chrchr(clen(5), ctxt(73), idscen)
      CALL chrchr(clen(6), ctxt(81), idlocn)
      CALL chrchr(clen(7), ctxt(89), idcons)
      !       put edited values back to wdm data set
      !       put attribute for integer station id
      saind = 51
      salen = 1
      CALL wdbsai(Wdmsfl, Dsn, Messfl, saind, salen, istaid, retcod)
      !       put attribute for tcode
      saind = 17
      salen = 1
      CALL wdbsai(Wdmsfl, Dsn, Messfl, saind, salen, tcode, retcod)
      !       put attribute for tsstep
      saind = 33
      salen = 1
      CALL wdbsai(Wdmsfl, Dsn, Messfl, saind, salen, tsstep, retcod)
      !       put attribute for station id
      saind = 2
      salen = 16
      CALL wdbsac(Wdmsfl, Dsn, Messfl, saind, salen, staid, retcod)
      !       put attribute for tstype
      saind = 1
      salen = 4
      CALL wdbsac(Wdmsfl, Dsn, Messfl, saind, salen, tstype, retcod)
      !       put attribute for station name
      saind = 45
      salen = 48
      CALL wdbsac(Wdmsfl, Dsn, Messfl, saind, salen, stanam, retcod)
      !       put attribute for scenario name
      saind = 288
      salen = 8
      CALL wdbsac(Wdmsfl, Dsn, Messfl, saind, salen, idscen, retcod)
      !       put attribute for constituent name
      saind = 289
      salen = 8
      CALL wdbsac(Wdmsfl, Dsn, Messfl, saind, salen, idcons, retcod)
      !       put attribute for location name
      saind = 290
      salen = 8
      CALL wdbsac(Wdmsfl, Dsn, Messfl, saind, salen, idlocn, retcod)
   END IF

END SUBROUTINE gnattr


SUBROUTINE ogener(Messfl, Wdmsfl, Mxdsn, Pthnam, Dsncnt, Dsnbuf)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This routine and the routines it calls are used to perform time
   !     shift and math transformations on time series data.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Mxdsn
   CHARACTER(8), INTENT(IN), DIMENSION(1) :: Pthnam
   INTEGER, INTENT(OUT) :: Dsncnt
   INTEGER, INTENT(INOUT), DIMENSION(Mxdsn) :: Dsnbuf

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     WDMSFL - Fortran unit number of WDM file
   !     MXNDSN - max number of data sets that can be added in one gener session
   !     DSNCNT - count of data sets added in this gener session
   !     DSNBUF - buffer of data set numbers added
   !     PTHNAM - name of path chosen to get here

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: i0, i1, sclu

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: option, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA sclu, i0, i1/42, 0, 1/

   !  + + + EXTERNALS + + +
   EXTERNAL gnmato, gntimo, qresp, zipi, zwnsop

   !     + + + KEYWORDS + + +
   !     WDM file, message file

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     let user know how we got here
   CALL zwnsop(i1, Pthnam)

   !     initialize count and buffer for new data sets
   Dsncnt = 0
   CALL zipi(Mxdsn, i0, Dsnbuf)
   Loop_1_1: DO

      !       generate option: 1-return, 2-compute math, 3-transform,
      sgrp = 101
      CALL qresp(Messfl, sclu, sgrp, option)
      IF (option == 2) THEN
         !         compute math functions
         CALL gnmato(Messfl, sclu, Wdmsfl)
      ELSE IF (option == 3) THEN
         !         transform time step and/or shift in time
         CALL gntimo(Messfl, sclu, Wdmsfl)
      END IF
      IF (option == 1) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE ogener


SUBROUTINE gnmato(Messfl, Sclu, Wdmsfl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   ! PARAMETER definitions
   INTEGER, PARAMETER :: KSIZ = 100

   !  + + + PURPOSE + + +
   !     Create a new time series from an existing time series by
   !     transforming the time series by mathematical functions.
   !     The user is asked to specify input and output data sets, the
   !     time period to be transformed, and the type of transformation.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Wdmsfl

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - screen cluster number
   !     WDMSFL - Fortran unit number of WDM file

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL, DIMENSION(KSIZ) :: c1, c2
   INTEGER :: cfct, datafg, errflg, fctn, fctnfg, i, init, iret, iwrt, j, k1, kount, nin, nval, &
         & perfg, resp, retcod, sgrp, tblsiz
   INTEGER, DIMENSION(3) :: dsn, tstep, tunit
   INTEGER, DIMENSION(6) :: edate, sdate
   INTEGER, DIMENSION(1) :: ival
   REAL, DIMENSION(1) :: rval
   REAL :: sum
   CHARACTER(1), DIMENSION(80) :: tbuff
   CHARACTER(29) :: wndnam

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL dates, gnmdsc, gnmexe, pmxcnw, pmxtxi, pmxtxr, prntxt, prterr, qresp, zgtret, zstcma

   !     + + + KEYWORDS + + +
   !     WDM file, message file

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   fctn = 0
   fctnfg = 0
   datafg = 0
   perfg = 0
   resp = 2
   Loop_1_1: DO

      !       Compute optns: 1-Return,2-Function,3-Datasets,4-Period,5-Execute
      sgrp = 108
      CALL qresp(Messfl, Sclu, sgrp, resp)

      !       allow Previous command
      i = 4
      j = 1
      CALL zstcma(i, j)

      IF (resp == 2) THEN
         !         select math function
         cfct = fctn - 1
         sgrp = 109
         CALL qresp(Messfl, Sclu, sgrp, cfct)
         !         get user exit command value
         CALL zgtret(iret)
         IF (iret == 1) THEN
            !           user Accepted, save function selected
            fctnfg = 1
            cfct = cfct + 1
            IF (fctn/=cfct) THEN
               !             new function selected, datasets and period need defining
               datafg = 0
               perfg = 0
            END IF
            fctn = cfct
            !           set default option to define dataset next
            resp = 3
         END IF
      ELSE IF (resp == 3) THEN
         !         define datasets and constants needed for computation
         IF (fctnfg == 1) THEN
            !           function defined, ok to specify data sets
            CALL gnmdsc(Messfl, Sclu, Wdmsfl, fctn, KSIZ, dsn, nin, tstep, tunit, sdate, edate, &
                  & tblsiz, c1, c2, k1, retcod)
            IF (retcod == 0) THEN
               !             data sets defined
               datafg = 1
               !             need to define period for data sets
               perfg = 0
               !             set default option to define period of record next
               resp = 4
            END IF
         ELSE
            !           math function not selected yet, can't define data sets
            sgrp = 41
            CALL prntxt(Messfl, Sclu, sgrp)
            resp = 2
         END IF
      ELSE IF (resp == 4) THEN
         !         define period of record
         IF (fctnfg == 1 .AND. datafg == 1) THEN
            !           function and data defined, ok to specify period
            i = 3
            j = 6
            CALL dates(tstep, i, j, sdate, edate, nval, tbuff)
            perfg = 1
            !           set default option to execute computation
            resp = 5
         ELSE
            !           function and/or datasets not defined, can't specify period yet
            sgrp = 42
            CALL prntxt(Messfl, Sclu, sgrp)
            resp = 2
         END IF
      ELSE IF (resp == 5) THEN
         !         execute computation
         IF (fctnfg == 1 .AND. datafg == 1 .AND. perfg == 1) THEN
            !           everything defined properly, perform computation
            CALL gnmexe(Wdmsfl, dsn, fctn, nin, tstep, tunit, sdate, edate, tblsiz, c1, c2, k1, &
                  & errflg, sum, kount)
            IF (errflg/=0) THEN
               !             problem with generate
               wndnam = "Execute (DTGCE) Problem"
               CALL prterr(Messfl, wndnam, errflg)
            ELSE
               !             generate performed successfully
               init = 1
               iwrt = -1
               i = 1
               IF (fctn == 21) THEN
                  !               output sum of timeseries
                  sgrp = 85
                  rval(1) = sum
                  CALL pmxtxr(Messfl, Sclu, sgrp, i, init, iwrt, i, rval)
                  init = -1
               END IF
               IF (kount > 0) THEN
                  !               some values out of range
                  sgrp = 86
                  ival(1) = kount
                  CALL pmxtxi(Messfl, Sclu, sgrp, i, init, iwrt, i, ival)
                  init = -1
               END IF
               !             generate complete
               sgrp = 87
               iwrt = 0
               CALL pmxcnw(Messfl, Sclu, sgrp, i, init, iwrt, j)
            END IF
         ELSE
            !           everything not defined, let 'em know
            sgrp = 43
            CALL prntxt(Messfl, Sclu, sgrp)
            resp = 2
         END IF
      END IF

      !       turn off Previous command
      i = 4
      j = 0
      CALL zstcma(i, j)

      IF (resp == 1) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE gnmato


SUBROUTINE gnmdsc(Messfl, Sclu, Wdmsfl, Opt, Ksiz, Dsn, Nin, Tsstep, Tunit, Strt, Stpp, Tblsiz, &
      & C1, C2, K1, Retc)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Gets the data-set numbers and constants required for
   !     math compuations in Timeseries Generate.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Opt
   INTEGER, INTENT(IN) :: Ksiz
   INTEGER, INTENT(OUT), DIMENSION(3) :: Dsn
   INTEGER, INTENT(OUT) :: Nin
   INTEGER, INTENT(OUT), DIMENSION(3) :: Tsstep
   INTEGER, INTENT(OUT), DIMENSION(3) :: Tunit
   INTEGER, INTENT(OUT), DIMENSION(6) :: Strt
   INTEGER, INTENT(OUT), DIMENSION(6) :: Stpp
   INTEGER, INTENT(OUT) :: Tblsiz
   REAL, INTENT(OUT), DIMENSION(Ksiz) :: C1
   REAL, INTENT(OUT), DIMENSION(Ksiz) :: C2
   INTEGER, INTENT(OUT) :: K1
   INTEGER, INTENT(OUT) :: Retc

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - cluster number on message file
   !     WDMSFL - Fortran unit number of WDM file
   !     OPT    - algebra option
   !               1 - DONE    2 - +C      3 - *C
   !               4 - ADD     5 - SUB     6 - MULT
   !               7 - DIV     8 - MEAN    9 - WGHT
   !              10 - **C    11 - C**    12 - POW
   !              13 - LGE    14 - LG10   15 - LGE
   !              16 - ABS    17 - Z-     18 - Z+
   !              19 - MIN    20 - MAX    21 - SUM
   !              22 - SIGF   23 - LINE   24 - TABLE
   !     KSIZ   - array size for table of coefficents
   !     DSN    - data-set numbers
   !              (1) - output data set
   !              (2) - input data set, T1
   !              (3) - optional second input data set, T2
   !     NIN    - count of input data sets
   !     TSSTEP - time step of the data sets
   !     TUNIT  - time units of the data sets
   !     STRT   - requested start date and time
   !     STPP   - requested stop date and time
   !     TBLSIZ - array size of real coefficients
   !     C1     - real coefficient, required for
   !              OPT = 2, 3, 9, 11, 17, 18 and 23,
   !              optional for OPT = 10
   !     C2     - real coefficient, required for
   !              OPT = 17, 18, and 23
   !     K1     - integer coefficient, required for
   !              OPT = 21, optional for OPT = 10
   !     RETC   - return code

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), SAVE :: dec
   INTEGER, SAVE :: flag0, gpflg, i1, i10, i4, lines
   INTEGER, DIMENSION(24), SAVE :: inm, ndsn, qnm, rnm

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cnum, drec, flag, fltabl, i, in, inum, iret, len, retcod, rnum, sgrp
   REAL, DIMENSION(2) :: const
   INTEGER, DIMENSION(3) :: cval
   INTEGER, DIMENSION(4) :: ival
   INTEGER, DIMENSION(6, 3) :: start, stop
   CHARACTER(1), DIMENSION(80) :: tbuff

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: chrdec
   INTEGER, EXTERNAL :: chrint, lenstr, strfnd

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i1, i4, i10, gpflg, flag0, lines, dec/1, 4, 10, 1, 0, 4, "."/
   DATA inm/0, 2, 2, 3, 3, 3, 3, 3, 3, 2, 2, 3, 2, 2, 2, 2, 2, 2, 3, 3, 2, 3, 2, 2/, &
         rnm/0, 1, 1, 1, 1, 1, 1, 1, 2, 1, 1, 1, 1, 1, 1, 1, 2, 2, 1, 1, 1, 1, 2, 1/, &
         qnm/0, 2, 2, 1, 1, 1, 1, 1, 6, 4, 2, 1, 0, 0, 0, 0, 5, 5, 1, 1, 0, 3, 5, 0/, &
         ndsn/0, 2, 2, 3, 3, 3, 3, 3, 3, 2, 2, 3, 2, 2, 2, 2, 2, 2, 3, 3, 2, 2, 2, 2/

   !  + + + EXTERNALS + + +
   EXTERNAL dlimit, pmxcnw, pmxtxi, prntxt, qfclos, qfopen, qrespm, wdbsgi, wddsck, wddscl, &
         & wtfndt, zgtret, zmnsst

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   const(1) = -999.0
   const(2) = -999.0
   Dsn(1) = -999
   Dsn(2) = -999
   Dsn(3) = -999
   Nin = ndsn(Opt) - 1
   inum = inm(Opt)
   rnum = rnm(Opt)
   cnum = 1
   !     you are using the following equation:
   sgrp = 51
   CALL pmxcnw(Messfl, Sclu, sgrp, i1, i1, -i1, i)
   sgrp = sgrp + Opt
   CALL pmxcnw(Messfl, Sclu, sgrp, i1, -i1, -i1, i)
   !     save text for data entry screen
   CALL zmnsst

   !     enter data-set numbers and coefficients
   sgrp = 110 + qnm(Opt)
   CALL qrespm(Messfl, Sclu, sgrp, inum, rnum, cnum, Dsn, const, cval, tbuff)
   !     get user exit command value
   CALL zgtret(iret)
   IF (iret == 1) THEN
      !       get info on selected data sets
      in = Nin + 1
      flag = 0
      DO i = 1, in
         !         check if dsn exists
         CALL wddsck(Wdmsfl, Dsn(i), drec, Retc)
         IF (Retc < 0 .AND. i == 1) THEN
            !           output data set does not exist, copy input attrib
            CALL wddscl(Wdmsfl, Dsn(2), Wdmsfl, Dsn(1), flag0, Retc)
            IF (Retc/=0) THEN
               !             attributes not successfully copied
               flag = flag + 1
            ELSE
               !             create and copy ok, let user know
               ival(1) = Dsn(1)
               ival(2) = Dsn(2)
               sgrp = 90
               inum = 2
               CALL pmxtxi(Messfl, Sclu, sgrp, i1, i1, flag0, inum, ival)
            END IF
         ELSE IF (Retc < 0) THEN
            !           input data set does not exist
            flag = flag + 1
            sgrp = 83
            CALL pmxtxi(Messfl, Sclu, sgrp, lines, i1, flag0, i1, Dsn(i))
         END IF
         IF (Retc == 0) THEN
            !           data set exists, get details
            CALL wdbsgi(Wdmsfl, Dsn(i), 33, i1, Tsstep(i), Retc)
            CALL wdbsgi(Wdmsfl, Dsn(i), 17, i1, Tunit(i), Retc)
            CALL wtfndt(Wdmsfl, Dsn(i), gpflg, drec, start(1, i), stop(1, i), Retc)
         END IF
      END DO
   ELSE
      !       user selected previous, back to main Compute menu
      flag = -1
   END IF

   IF (flag == 0) THEN
      !       check for compatible time steps
      DO i = 2, ndsn(Opt)
         IF (Tunit(1)/=Tunit(i) .OR. Tsstep(1)/=Tsstep(i)) THEN
            !           time units/steps not the same
            flag = flag + 1
            sgrp = 84
            ival(1) = Tunit(1)
            ival(2) = Tsstep(1)
            ival(3) = Tunit(i)
            ival(4) = Tsstep(i)
            CALL pmxtxi(Messfl, Sclu, sgrp, lines, i1, flag0, i4, ival)
         END IF
      END DO

      !       find latest start and earliest end dates
      i = 2
      CALL dlimit(start(1, 2), Nin, i, Strt)
      i = 1
      CALL dlimit(stop(1, 2), Nin, i, Stpp)
   END IF

   IF (flag == 0) THEN
      !       set coefficients
      K1 = Dsn(3)
      C1(1) = const(1)
      C2(1) = const(2)
      IF (Opt == 2) C2(1) = C1(1)
      IF (Opt == 10) THEN
         !         time series raised to a power, check for decimal
         len = lenstr(i10, tbuff(18))
         i = strfnd(len, tbuff(18), i1, dec)
         IF (i == 0) THEN
            !           an integer constant
            K1 = chrint(len, tbuff(18))
         ELSE
            !           a real constant
            C1(1) = chrdec(len, tbuff(18))
            K1 = 0
         END IF
      END IF
   END IF

   IF (flag == 0 .AND. Opt == 24) THEN
      !       File for table?
      sgrp = 117
      CALL qfopen(Messfl, Sclu, sgrp, fltabl, retcod)
      IF (retcod == 0) THEN
         !         file opened ok, read values
         i = 0
         Loop_1_1: DO
            i = i + 1
            READ(fltabl, *, END=20, ERR=20) C1(i), C2(i)
            IF (i > 1) THEN
               !             C1 must be increasing function
               !               problem with C1 values
               IF (C1(i) <= C1(i - 1)) flag = 1
            END IF
            IF (i >= Ksiz) THEN
               i = i + 1
               EXIT Loop_1_1
            END IF
         END DO Loop_1_1
         20 Tblsiz = i - 1
         !           not enough values read
         IF (Tblsiz <= 1) flag = 1
      ELSE
         !         could not open table file
         flag = 1
      END IF
      IF (flag/=0) THEN
         !         had problem with table file
         sgrp = 89
         CALL prntxt(Messfl, Sclu, sgrp)
      END IF

      !       ***** add echo of table here ****

      !       close table file
      i = 0
      CALL qfclos(fltabl, i)
   ELSE IF (flag == 0) THEN
      !       table size is 1 for all other options
      Tblsiz = 1
   END IF

   IF (flag == 0) THEN
      Retc = 0
   ELSE
      Retc = -1
   END IF

END SUBROUTINE gnmdsc


SUBROUTINE gntimo(Messfl, Sclu, Wdmsfl)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Create a new time series from an existing time series by shifting
   !     the time series in time and/or aggregating or disaggregating the
   !     time series over time.  The user is asked to specify the time
   !     period to be transformed, the shifted start date, time step and
   !     units for the new time series, the number of the output data set,
   !     and the current status of the output data set.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Wdmsfl

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - screen cluster number on message file
   !     WDMSFL - Fortran unit number of WDM file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cmpflg, crtflg, dtran, flgd, flgs, init, iwrt, l, maxl, naoro, optn, retc, retcod, &
         & sgrp, tform, tstep, tunit
   INTEGER, DIMENSION(6, 3) :: dates
   INTEGER, DIMENSION(2) :: dsn
   INTEGER, DIMENSION(3) :: ival
   REAL :: miss
   CHARACTER(23) :: wndnam

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL gntdef, gntsel, gnttrn, pmxcnw, pmxtxi, prterr, qresp, zmnsst

   !     + + + KEYWORDS + + +
   !     WDM file, message file

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   maxl = 10
   flgs = 0
   flgd = 0
   optn = 2
   Loop_1_1: DO
      !       transformation option: 1-Return,2-Select,3-Define,4-Transform
      init = 1
      iwrt = -1
      sgrp = 102
      CALL qresp(Messfl, Sclu, sgrp, optn)
      IF (optn == 2) THEN
         !         Select the input data set
         CALL gntsel(Messfl, Sclu, Wdmsfl, dsn, dates, tstep, tunit, tform, miss, naoro, retc)
         IF (retc == 0) THEN
            !           input data set selected
            flgs = 1
            flgd = 0
         ELSE
            !           input data set not selected
            flgs = 0
            flgd = 0
         END IF
         optn = 3
      ELSE IF (optn == 3) THEN
         !         Define the transformation and output data set
         IF (flgs == 1) THEN
            !           input data set has been defined, define output
            CALL gntdef(Messfl, Sclu, dsn, naoro, dates, tstep, tunit, dtran, retc)
            IF (retc == 0) THEN
               !             output transformation and data set defined
               flgd = 1
               optn = 4
            ELSE
               !             problem defining output
               flgd = 0
               optn = 2
            END IF
         ELSE
            !           input data set not selected, can't define output
            sgrp = 11
            CALL pmxcnw(Messfl, Sclu, sgrp, maxl, init, iwrt, l)
            CALL zmnsst
            init = 0
            optn = 2
         END IF
         optn = 4
      ELSE IF (optn == 4) THEN
         !         Transform the time series
         IF (flgs == 1 .AND. flgd == 1) THEN
            !           input and output defined, ok to transform
            CALL gnttrn(Messfl, Wdmsfl, dsn, naoro, dates, dtran, tstep, tunit, crtflg, cmpflg, &
                  & retcod)
            !           display messages upon return from execution
            iwrt = 1
            init = 1
            IF (crtflg == 1) THEN
               !             successfully created new data set
               sgrp = 15
               l = 2
               ival(1) = dsn(1)
               ival(2) = dsn(2)
               CALL pmxtxi(Messfl, Sclu, sgrp, maxl, init, iwrt, l, ival)
               init = -1
            ELSE IF (crtflg == 2) THEN
               !             problem creating new data set
               sgrp = 16
               l = 3
               ival(1) = dsn(1)
               ival(2) = dsn(2)
               ival(3) = retcod
               CALL pmxtxi(Messfl, Sclu, sgrp, maxl, init, iwrt, l, ival)
               init = -1
            ELSE IF (crtflg == 3) THEN
               !             problem with tgroup for existing data set
               sgrp = 17
               l = 1
               ival(1) = dsn(2)
               CALL pmxtxi(Messfl, Sclu, sgrp, maxl, init, iwrt, l, ival)
               init = -1
            END IF
            init = 0
            iwrt = 0
            IF (cmpflg == 1) THEN
               !             all data successfully transformed
               sgrp = 14
            ELSE IF (cmpflg == 2) THEN
               !             at least some data not transformed, error in get/put
               wndnam = "Execute (DTGTE) Problem"
               CALL prterr(Messfl, wndnam, retcod)
               sgrp = 18
            ELSE IF (cmpflg == 3) THEN
               !             none of the data transformed
               sgrp = 19
            END IF
            CALL pmxcnw(Messfl, Sclu, sgrp, maxl, init, iwrt, l)
            flgs = 0
            flgd = 0
            optn = 2
         ELSE
            !           not ready to generate
            IF (flgs == 0 .AND. flgd == 0) THEN
               !             Select input and Define output
               sgrp = 12
               optn = 2
            ELSE
               !             Define the output
               sgrp = 13
               optn = 3
            END IF
            !           informational message
            CALL pmxcnw(Messfl, Sclu, sgrp, maxl, init, iwrt, l)
            CALL zmnsst
            init = 0
         END IF
      END IF
      IF (optn == 1) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE gntimo


SUBROUTINE gntsel(Messfl, Sclu, Wdmsfl, Dsn, Dates, Tstep, Tunit, Tform, Miss, Naoro, Retc)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Gets an input time-series data set and information about that
   !     data set.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(OUT), DIMENSION(2) :: Dsn
   INTEGER, INTENT(OUT), DIMENSION(6, 3) :: Dates
   INTEGER, INTENT(OUT) :: Tstep
   INTEGER, INTENT(OUT) :: Tunit
   INTEGER, INTENT(OUT) :: Tform
   REAL, INTENT(OUT) :: Miss
   INTEGER, INTENT(OUT) :: Naoro
   INTEGER, INTENT(OUT) :: Retc

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - screen cluster number on message file
   !     WDMSFL - Fortran unit number of WDM file
   !     DSN    - data set numbers for the time series
   !              (1) - input time-series data-set number
   !              (2) - output time-series data-set number
   !     DATES  - dates for transformation, defaults to input dsn dates
   !              (_,1) start date for time series to be transformed
   !              (_,2) end date for time series to be transformed
   !              (_,3) start date for transformed time series
   !     TSTEP  - time step of transformed time series
   !     TUNIT  - time units of transformed time series
   !     TFORM  - form of data
   !              1 - mean over the time step
   !              2 - total over the time step
   !              3 - instantaneous at time (end of time step)
   !              4 - minimum over the time step
   !              5 - maximum over the time step
   !     MISS   - missing value filler
   !     NAORO  - output data set status flag
   !              1 - new data set
   !              2 - existing data set, append data
   !              3 - existing data set, overwrite data
   !     RETC   - return code
   !               0 - data sets successfully identified
   !              -1 - data sets were not selected

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, DIMENSION(3), SAVE :: indxi
   INTEGER, DIMENSION(1), SAVE :: indxr
   INTEGER, SAVE :: init, iwrt, maxl, numi, numr

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: again, flgts, flgtu, i, ilen, iret, j, l, resp, ret, sgrp
   INTEGER, DIMENSION(3) :: atribi
   REAL, DIMENSION(1) :: atribr
   INTEGER, DIMENSION(1) :: cval
   INTEGER, DIMENSION(6, 2) :: datet

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA numi, numr, init, maxl, iwrt/3, 1, 1, 10, -1/
   !                         tsstep tcode tsform   tsfill
   DATA indxi, indxr/33, 17, 84, 32/

   !  + + + EXTERNALS + + +
   EXTERNAL cmptim, copyi, pmxcnw, q1edit, q1init, qgetco, qgeti, qresp, qsetco, qseti, wdainf, &
         & zmnsst, zstcma

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     allow previous command
   i = 4
   j = 1
   CALL zstcma(i, j)

   Naoro = 1
   Dsn(1) = 0
   Dsn(2) = 0
   Loop_1_1: DO
      !       get the input and output data set number
      sgrp = 103
      CALL q1init(Messfl, Sclu, sgrp)
      ilen = 2
      CALL qseti(ilen, Dsn)
      ilen = 1
      !       set output status: 1-new,2-add,3-overwrite
      cval(1) = Naoro
      CALL qsetco(ilen, cval)
      CALL q1edit(iret)
      IF (iret == 1) THEN
         !         user accepted, continue on
         again = 0
         !         get input/output data set number
         ilen = 2
         CALL qgeti(ilen, Dsn)
         ilen = 1
         CALL qgetco(ilen, cval)
         Naoro = cval(1)
      ELSE IF (iret == 2) THEN
         !         previous, user wants back to main Transform menu
         again = -1
      ELSE IF (iret == -1) THEN
         !         oops, try again
         again = 1
      END IF
      IF (again == 0) THEN
         !         get period of record and attributes for input data set
         CALL wdainf(Wdmsfl, Dsn(1), numi, numr, indxi, indxr, Dates, atribi, atribr, ret)
         IF (ret == 0 .OR. ret == -107) THEN
            !           data available, some atributes may be missing, go for it
            Tstep = atribi(1)
            Tunit = atribi(2)
            Tform = atribi(3)
            Miss = atribr(1)
         ELSE
            !           problem with data set
            IF (ret == -6) THEN
               !             no data present in data set
               sgrp = 21
            ELSE IF (ret == -81) THEN
               !             data set does not exist
               sgrp = 22
            ELSE IF (ret == -82) THEN
               !             data set exists, but wrong data type
               sgrp = 23
            ELSE
               !             unknown problem
               sgrp = 24
            END IF
            CALL pmxcnw(Messfl, Sclu, sgrp, maxl, init, iwrt, l)
            CALL zmnsst
            !           problem, 1-select again, 2-return to transform screen
            sgrp = 104
            resp = 1
            CALL qresp(Messfl, Sclu, sgrp, resp)
            IF (resp == 1) THEN
               !             select again
               again = 1
            ELSE
               !             abandon select option
               again = -1
            END IF
         END IF
      END IF

      IF (again == 0) THEN
         !         check output data set
         sgrp = 0
         CALL wdainf(Wdmsfl, Dsn(2), numi, numr, indxi, indxr, datet, atribi, atribr, ret)
         IF (Naoro == 1) THEN
            !           expect output data set to not exist
            IF (ret == -81) THEN
               !             doesn't exist, use input attributes and start date
               ilen = 6
               CALL copyi(ilen, Dates(1, 1), Dates(1, 3))
            ELSE IF (ret == 0 .OR. ret == -1 .OR. ret == -107) THEN
               !             does exist, but shouldn't
               sgrp = 28
            ELSE IF (ret == -82) THEN
               !             does exist but not time series, shouldn't exist
               sgrp = 26
            ELSE
               !             unknown problem
               sgrp = 27
            END IF
            !           expect output data set to exist
         ELSE IF (ret == 0 .OR. ret == -6 .OR. ret == -107) THEN
            !             data set exists, are time steps compatible?
            CALL cmptim(Tunit, Tstep, atribi(2), atribi(1), flgts, flgtu)
            IF (flgts == 1 .OR. flgtu == -1) THEN
               !               time steps are not compatible
               sgrp = 25
            ELSE
               !               assume ok, add using output dsn time step
               Tstep = atribi(1)
               Tunit = atribi(2)
               IF (ret == -6) THEN
                  !                 empty dsn, use input start date for output date
                  ilen = 6
                  CALL copyi(ilen, Dates(1, 1), Dates(1, 3))
               ELSE
                  !                 use output end date for output date
                  ilen = 6
                  CALL copyi(ilen, datet(1, 2), Dates(1, 3))
               END IF
            END IF
         ELSE IF (ret == -81) THEN
            !             data set does not exist, but should
            sgrp = 32
         ELSE IF (ret == -82) THEN
            !             dsn exists, but is wrong type, not a time series
            sgrp = 26
         ELSE
            !             unknown problem
            sgrp = 27
         END IF
         IF (sgrp/=0) THEN
            !           some kind of problem
            CALL pmxcnw(Messfl, Sclu, sgrp, maxl, init, iwrt, l)
            CALL zmnsst
            !           problem: 1-select again, 2-return to transform screen
            sgrp = 104
            resp = 1
            CALL qresp(Messfl, Sclu, sgrp, resp)
            IF (resp == 1) THEN
               !             select again
               again = 1
            ELSE
               again = -1
            END IF
         END IF
      END IF
      IF (again/=1) THEN
         IF (again == 0) THEN
            !       everything looks ok
            Retc = 0
         ELSE
            !       no data sets selected
            Dsn(1) = 0
            Dsn(2) = 0
            Retc = -1
         END IF

         !     turn off previous command
         i = 4
         j = 0
         CALL zstcma(i, j)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE gntsel


SUBROUTINE gntdef(Messfl, Sclu, Dsn, Naoro, Dates, Tstep, Tunit, Dtran, Retc)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Define the type of data transformation to be performed and the
   !     output data set.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(INOUT), DIMENSION(2) :: Dsn
   INTEGER, INTENT(INOUT) :: Naoro
   INTEGER, INTENT(INOUT), DIMENSION(6, 3) :: Dates
   INTEGER, INTENT(INOUT) :: Tstep
   INTEGER, INTENT(INOUT) :: Tunit
   INTEGER, INTENT(INOUT) :: Dtran
   INTEGER, INTENT(INOUT) :: Retc

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - screen cluster number on message file
   !     DSN    - data set numbers for the time series
   !              (1) - input time-series data-set number
   !              (2) - output time-series data-set number
   !     NAORO  - output data set status flag
   !              1 - new data set
   !              2 - existing data set, append data
   !              3 - existing data set, overwrite data
   !     TSTEP  - time step of transformed time series
   !     TUNIT  - time units of transformed time series
   !     DATES  - dates for transformation, defaults to input dsn dates
   !              (_,1) start date for time series to be transformed
   !              (_,2) end date for time series to be transformed
   !              (_,3) start date for transformed time series
   !     DTRAN  - type of transformation
   !              0 - rate (average or same)
   !              1 - total (sum or divide)
   !              2 - maximum
   !              3 - minimum
   !     RETC   - return code
   !               0 - transformation successfully defined
   !              -1 - problem defining transformation

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, DIMENSION(6), SAVE :: dtrval
   INTEGER, SAVE :: i18, i19, i2, i21, i3, init, iwrt, maxl

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: again, ctmp, flag1, flag2, flagts, flagtu, i, ilen, iret, j, l, resp, sgrp
   INTEGER, DIMENSION(3) :: cval
   INTEGER, DIMENSION(21) :: itmp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA init, maxl, iwrt, i2, i3, i18, i19, i21/1, 10, -1, 2, 3, 18, 19, 21/
   !                  ave, sum, max, min, sam, div
   DATA dtrval/0, 1, 2, 3, 0, 1/

   !  + + + EXTERNALS + + +
   EXTERNAL ckbdry, cmptim, copyi, pmxcnw, q1edit, q1init, qgetco, qgeti, qresp, qsetco, qseti, &
         & zmnsst, zstcma

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     allow previous command
   i = 4
   j = 1
   CALL zstcma(i, j)

   Dtran = 0
   cval(1) = 1
   Loop_1_1: DO

      !       initialize screen
      again = 0
      IF (Naoro == 1) THEN
         !         new output data set includes time step, protect status
         sgrp = 105
         cval(2) = Tunit
         cval(3) = Naoro
      ELSE
         !         existing output data set includes status, protect time step
         sgrp = 106
         cval(2) = Naoro - 1
         cval(3) = Tunit
      END IF
      !       set dates (begin, end, shift), time step, i/o DSNs
      CALL copyi(i18, Dates, itmp)
      itmp(19) = Tstep
      CALL copyi(i2, Dsn, itmp(20))
      CALL q1init(Messfl, Sclu, sgrp)
      CALL qseti(i21, itmp)
      CALL qsetco(i3, cval)
      !       edit the screen
      CALL q1edit(iret)
      IF (iret == -1) THEN
         !         oops, try again
         again = 1
      ELSE IF (iret == 2) THEN
         !         previous, user wants back to main Transform menu
         again = -1
      ELSE
         !         accepted, get dates and time step
         CALL qgeti(i19, itmp)
         !         get transformation, time units, status
         CALL qgetco(i3, cval)
         IF (Naoro/=1) THEN
            !           existing data set, reverse order of status, time units
            ctmp = cval(2)
            cval(2) = cval(3)
            cval(3) = ctmp + 1
         END IF

         sgrp = 0
         !         is output time step compatible with input data set
         CALL cmptim(Tunit, Tstep, cval(2), itmp(19), flagts, flagtu)
         IF (flagts == 1 .OR. flagtu == -1) THEN
            !           time steps are not compatible
            sgrp = 35
         ELSE
            !           time steps ok, are dates compatible with time step
            flag1 = 0
            DO i = 1, 13, 6
               CALL ckbdry(itmp(i), itmp(19), cval(2), flag2)
               !               date is not compatible with time step
               IF (flag2/=0) flag1 = 1
            END DO
            !             date(s) not compatible with time step
            IF (flag1 == 1) sgrp = 36
         END IF
         IF (sgrp/=0) THEN
            !           some kind of problem
            CALL pmxcnw(Messfl, Sclu, sgrp, maxl, init, iwrt, l)
            CALL zmnsst
            !           problem: 1-reenter dates/time, 2-return to transform screen
            sgrp = 107
            resp = 1
            CALL qresp(Messfl, Sclu, sgrp, resp)
            IF (resp == 1) THEN
               !             reenter time steps
               again = 1
            ELSE
               !             abandon defining transformation
               again = -1
            END IF
         END IF
      END IF
      IF (again/=1) THEN

         IF (again == 0) THEN
            !       everything is ok, save the values
            ilen = 18
            CALL copyi(ilen, itmp, Dates)
            Tstep = itmp(19)
            Tunit = cval(2)
            Dtran = dtrval(cval(1))
            Naoro = cval(3)
            Retc = 0
         ELSE
            !       failed to define the transformation
            Retc = -1
         END IF

         !     turn off previous command
         i = 4
         j = 0
         CALL zstcma(i, j)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE gntdef

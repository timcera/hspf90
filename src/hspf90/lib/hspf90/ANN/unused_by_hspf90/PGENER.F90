! SUBROUTINE agener was moved from '../PGENER.F90'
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

! SUBROUTINE ogener was moved from '../PGENER.F90'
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

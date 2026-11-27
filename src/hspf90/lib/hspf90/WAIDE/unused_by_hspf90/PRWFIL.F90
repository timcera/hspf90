!

SUBROUTINE prwfil(Messfl, Pthnam, Wdmsfl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   CHARACTER(8), INTENT(IN) :: Pthnam
   INTEGER, INTENT(INOUT) :: Wdmsfl
   !
   ! Local variable declarations
   !
   INTEGER :: bldopt
   EXTERNAL prwfle
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Open, close, build, or summarize a WDM file.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMSFL - Fortran unit number of WDM file
   !     PTHNAM - character string of path of options selected to get here

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     set flag so that the build option is on
   bldopt = 1

   CALL prwfle(Messfl, bldopt, Pthnam, Wdmsfl)

END SUBROUTINE prwfil


SUBROUTINE prwfle(Messfl, Bldopt, Pthnam, Wdmsfl)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER, INTENT(IN) :: Bldopt
   CHARACTER(8), DIMENSION(1) :: Pthnam
   INTEGER, INTENT(INOUT) :: Wdmsfl
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(1) :: clen
   REAL(KIND=REAL64) :: dval
   INTEGER :: i, i0, i1, i2, i64, ival, resp, retcod, sclu, sgrp
   REAL :: rval
   INTEGER, DIMENSION(2) :: vartyp
   CHARACTER(1), DIMENSION(256) :: wdnam1
   CHARACTER(256) :: wdname
   EXTERNAL pmxtxa, pmxtxm, prntxt, prwmsu, prwopn, qresp, wdflcl, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Open, close, build (optional), or summarize a WDM file.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     BLDOPT - flag to provide the BUILD option to the user
   !              1 - yes,  0 - no
   !     WDMSFL - Fortran unit number of WDM file
   !     PTHNAM - character string of path of options selected to get here

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(wdnam1, wdname)

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   rval = 0.0
   dval = 0.0D+00
   i0 = 0
   i1 = 1
   i2 = 2
   i64 = 64
   sclu = 25

   !       File menu:  1-Open, 2-Close, 3-Build, 4-Summarize, 5-Return
   100 CALL zwnsop(i1, Pthnam)
   IF (Bldopt == 1) THEN
      !         include BUILD as option for user
      sgrp = 1
      CALL qresp(Messfl, sclu, sgrp, resp)
   ELSE
      !         don't give user the BUILD option
      sgrp = 33
      CALL qresp(Messfl, sclu, sgrp, resp)
      !         add 1 to RESPs after BUILD
      IF (resp >= 3) resp = resp + 1
   END IF

   SELECT CASE (resp)
   CASE (1)
   CASE (2)

      !         close a WDM file
      IF (Wdmsfl > 0) THEN
         !           there is a WDM file open--close it; get name first
         INQUIRE(UNIT = Wdmsfl, NAME=wdname)
         CALL wdflcl(Wdmsfl, retcod)
         IF (retcod == 0) THEN
            !             print message to user that WDM file has been closed
            sgrp = 13
            clen(1) = 64
            CALL pmxtxa(Messfl, sclu, sgrp, i1, i1, i0, i1, clen, wdnam1)
            Wdmsfl = 0
         ELSE
            !             unable to close WDM file
            ival = retcod
            !             1st var. to include in msg. is type character, 2nd is integer
            vartyp(1) = 4
            vartyp(2) = 1
            sgrp = 14
            CALL pmxtxm(Messfl, sclu, sgrp, i1, i1, i2, vartyp, i0, ival, rval, dval, i64, wdnam1)
         END IF
      ELSE
         !           no WDM file opened to close
         IF (Bldopt == 1) THEN
            !             tell user can user Open or Build option to open a WDM file
            sgrp = 8
         ELSE
            !             tell user can use Open option to open a WDM file
            sgrp = 15
         END IF
         CALL prntxt(Messfl, sclu, sgrp)
      END IF
      GOTO 200
   CASE (3)

      !         build a new WDM file
      IF (Wdmsfl == 0) THEN
         !           no WDM file open, ok to build one
         i = 2
         CALL prwopn(Messfl, sclu, i, Wdmsfl)
         !kmf        IF (WDMSFL.GT.0) THEN
         !kmf          WDM file successfully built
         !kmf          SGRP= 11
         !kmf          CALL PRNTXT (MESSFL,SCLU,SGRP)
         !kmf        END IF
      ELSE
         !           WDM file already open, can't build one
         INQUIRE(UNIT = Wdmsfl, NAME=wdname)
         sgrp = 9
         clen(1) = 64
         CALL pmxtxa(Messfl, sclu, sgrp, i1, i1, i0, i1, clen, wdnam1)
      END IF
      GOTO 200
   CASE (4)

      !         summarize WDM file contents
      IF (Wdmsfl > 0) THEN
         !           file open to summarize
         CALL prwmsu(Messfl, Wdmsfl, sclu)
      ELSE
         !           no file open to summarize
         IF (Bldopt == 1) THEN
            !             tell user need to Open or Build a WDM file first
            sgrp = 10
         ELSE
            !             tell user need to Open a WDM file first
            sgrp = 16
         END IF
         CALL prntxt(Messfl, sclu, sgrp)
      END IF

      !         return to opening screen
      GOTO 200
   CASE (5)
      GOTO 200
   END SELECT

   !         open a WDM file
   IF (Wdmsfl == 0) THEN
      !           nothing currently open, ok to open
      CALL prwopn(Messfl, sclu, i0, Wdmsfl)
   ELSE
      !           already a WDM file open, can't open another
      INQUIRE(UNIT = Wdmsfl, NAME=wdname)
      sgrp = 7
      clen(1) = 64
      CALL pmxtxa(Messfl, sclu, sgrp, i1, i1, i0, i1, clen, wdnam1)
   END IF

   200 IF (resp/=5) GOTO 100

END SUBROUTINE prwfle


SUBROUTINE prwopn(Messfl, Sclu, Newfg, Wdmsfl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER, INTENT(IN) :: Newfg
   INTEGER :: Wdmsfl
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(1) :: filun, ival
   CHARACTER(8) :: gloid
   INTEGER :: i, i0, i1, i4, iret, sgrp
   CHARACTER(1), DIMENSION(4) :: strin1
   CHARACTER(4) :: wdid
   EXTERNAL cvarar, gstglv, q1edit, q1init, qgetf, widadd, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Interactively open an existing or build a new WDM file.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     NEWFG  - new file flag,
   !              0 - opening existing file, 2 - creating a new file
   !     WDMSFL - Fortran unit number of WDM file opened
   !              0 - WDM file not opened

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i4 = 4

   !     allow 'Prev'
   i = 4
   CALL zstcma(i, i1)
   IF (Newfg == 0) THEN
      sgrp = 3
   ELSE
      sgrp = 2
   END IF
   !     init screen
   CALL q1init(Messfl, Sclu, sgrp)
   !     have user enter WDM file name
   CALL q1edit(iret)
   !     turn off 'Prev'
   i = 4
   CALL zstcma(i, i0)
   IF (iret == 1) THEN
      !       get the unit number of the WDM file opened
      CALL qgetf(i1, filun)
      Wdmsfl = filun(1)
      !       initialize wdm file id in common
      wdid = "WDM1"
      CALL widadd(Wdmsfl, i1, wdid)
      !       set global variable for wdm file ids
      gloid = "WDID    "
      ival(1) = 0
      CALL cvarar(i4, wdid, i4, strin1(1))
      CALL gstglv(gloid, i4, i4, strin1, i1, ival)
   END IF

END SUBROUTINE prwopn


SUBROUTINE prwmsu(Messfl, Wdmsfl, Sclu)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CFBUFF.INC'
   INCLUDE 'CDRLOC.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Wdmsfl
   INTEGER :: Sclu
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(1) :: bk
   INTEGER :: count, dirmax, dirmin, dsctyp, dsnmax, dsnmin, i, i0, i1, i12, idstyp, iflg, im1, j, &
         & k, l, lincnt, maxln, rind, rrec, sgrp
   CHARACTER(1), DIMENSION(12, 10) :: dsntyp
   CHARACTER(64) :: fname
   INTEGER, DIMENSION(1) :: ival
   INTEGER, EXTERNAL :: lenstr, wdckdt, wdrcgo
   CHARACTER(78) :: wname
   CHARACTER(1), DIMENSION(78) :: wnamex
   EXTERNAL chrchr, gettxt, intchr, pmxcnw, pmxtxi, zbldwr, zipc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Summarize the contents of a WDM file.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMSFL - Fortran unit number of WDM file
   !     SCLU   - cluster number on message file

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(wnamex, wname)

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   bk(1) = " "
   i0 = 0
   i1 = 1
   i12 = 12
   im1 = -1
   maxln = 50

   !     get valid dataset types
   sgrp = 31
   i = 108
   CALL gettxt(Messfl, Sclu, sgrp, i, dsntyp)
   sgrp = 32
   i = 12
   CALL gettxt(Messfl, Sclu, sgrp, i, dsntyp(1, 10))
   i = 120
   dsctyp = i / 12

   !     general summary information
   sgrp = 21
   CALL pmxcnw(Messfl, Sclu, sgrp, maxln, i1, im1, lincnt)
   !     blank line
   CALL zbldwr(i1, bk, i0, im1, lincnt)
   !     print header for name of file
   sgrp = 22
   i = 13
   CALL gettxt(Messfl, Sclu, sgrp, i, wnamex)

   !     get general directory record
   rrec = 1
   rind = wdrcgo(Wdmsfl, rrec)
   !     is name of file available?
   IF (WIbuff(PFname, rind)/=0) THEN
      !       get name of WDM file, as it was created
      WRITE(fname, 99001)(WIbuff(i, rind), i = PFname, PFname + 15)

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(16A4)
      wname(14:24) = "created as "
      wname(25:78) = fname(1:54)
      l = 78
      CALL zbldwr(l, wnamex, i0, im1, lincnt)
   END IF

   !     get name of WDM file, as it is stored, with inquire statement
   INQUIRE(UNIT = Wdmsfl, NAME=fname)
   wname(14:24) = "stored as  "
   wname(25:78) = fname(1:54)
   l = 78
   CALL zbldwr(l, wnamex, i0, im1, lincnt)
   !     print size of file
   sgrp = 23
   CALL pmxtxi(Messfl, Sclu, sgrp, maxln, im1, im1, i1, WIbuff(PMxrec, rind))
   !     write out a blank line
   CALL zbldwr(i1, bk, i0, im1, lincnt)
   !     min and maximum dataset number
   !     look for directory records used
   dirmin = 0
   DO i = PDirpt, PDirpt + 399
      IF (WIbuff(i, rind) > 0) THEN
         !         this rec is used, current max
         dirmax = WIbuff(i, rind)
         dsnmax = (i - PDirpt) * 500
         IF (dirmin == 0) THEN
            !           also min
            dirmin = dirmax
            dsnmin = dsnmax
         END IF
      END IF
   END DO
   IF (dirmin > 0) THEN
      !       datasets available, get actual min dsn
      rind = wdrcgo(Wdmsfl, dirmin)
      iflg = 0
      i = 4
      Loop_1_1: DO
         i = i + 1
         IF (WIbuff(i, rind) > 0) THEN
            !           data set found, is it type we're looking for
            j = dsnmin + i - 4
            idstyp = wdckdt(Wdmsfl, j)
            IF (idstyp > 0) THEN
               !             valid type, are we using it
               !               we are using this type, this is min
               IF (lenstr(i12, dsntyp(1, idstyp)) > 0) iflg = 1
            END IF
         END IF
         IF (iflg/=0 .OR. i >= 504) THEN
            IF (iflg > 0) THEN
               !         min found for type in use
               dsnmin = dsnmin + i - 4
            ELSE
               !         type in use not found on min directory pointer record
               dsnmin = 0
            END IF
            sgrp = 26
            ival(1) = dsnmin
            CALL pmxtxi(Messfl, Sclu, sgrp, maxln, im1, im1, i1, ival)
            !       get actual max dsn
            rind = wdrcgo(Wdmsfl, dirmax)
            iflg = 0
            i = 505
            DO
               i = i - 1
               IF (WIbuff(i, rind) > 0) THEN
                  !           data set found, is it type we're looking for
                  j = dsnmax + i - 4
                  idstyp = wdckdt(Wdmsfl, j)
                  IF (idstyp > 0) THEN
                     !             valid type, are we using it
                     !               we are using this type, this is max
                     IF (lenstr(i12, dsntyp(1, idstyp)) > 0) iflg = 1
                  END IF
               END IF
               IF (iflg/=0 .OR. i <= 5) THEN
                  IF (iflg > 0) THEN
                     !         max found for type in use
                     dsnmax = dsnmax + i - 4
                  ELSE
                     !         type in use not found on max directory pointer record
                     dsnmax = 0
                  END IF
                  sgrp = 27
                  ival(1) = dsnmax
                  CALL pmxtxi(Messfl, Sclu, sgrp, maxln, im1, im1, i1, ival)
                  EXIT Loop_1_1
               END IF
            END DO
         END IF
      END DO Loop_1_1
   END IF
   !     write out a blank line
   CALL zbldwr(i1, bk, i0, im1, lincnt)
   !     print count of each dataset type
   k = 0
   count = 0
   rrec = 1
   rind = wdrcgo(Wdmsfl, rrec)
   DO i = 1, dsctyp
      j = PTsnum + (i - 1) * 2
      IF (WIbuff(j, rind) > 0 .AND. lenstr(i12, dsntyp(1, i)) > 0) THEN
         l = 45
         CALL zipc(l, bk(1), wnamex)
         IF (k == 0) THEN
            !           first one, print general heading
            sgrp = 24
            CALL pmxcnw(Messfl, Sclu, sgrp, maxln, im1, im1, lincnt)
            sgrp = 28
            CALL pmxcnw(Messfl, Sclu, sgrp, maxln, im1, im1, lincnt)
         END IF
         k = k + 1
         l = 12
         CALL chrchr(l, dsntyp(1, i), wnamex(6))
         l = 6
         CALL intchr(WIbuff(j, rind), l, i0, l, wnamex(24))
         count = count + WIbuff(j, rind)
         l = 35
         CALL zbldwr(l, wnamex, i0, im1, lincnt)
      END IF
   END DO
   IF (k == 0) THEN
      !       no datasets present
      sgrp = 25
      CALL pmxcnw(Messfl, Sclu, sgrp, maxln, im1, im1, lincnt)
   ELSE
      !       write out total
      sgrp = 28
      CALL pmxcnw(Messfl, Sclu, sgrp, maxln, im1, im1, lincnt)
      i = 40
      CALL zipc(i, bk(1), wnamex)
      i = 20
      sgrp = 29
      CALL gettxt(Messfl, Sclu, sgrp, i, wnamex)
      i = 6
      CALL intchr(count, i, i0, l, wnamex(24))
      i = 45
      CALL zbldwr(i, wnamex, i0, im1, lincnt)
   END IF
   !     write the whole screen out
   CALL zbldwr(i1, bk, i0, i0, lincnt)

END SUBROUTINE prwmsu

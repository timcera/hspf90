!

SUBROUTINE prwmse(Messfl, Wdmsfl, Maxdsn, Pthnam, Dsn, Dsncnt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Maxdsn
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   CHARACTER(8), INTENT(IN), DIMENSION(1) :: Pthnam
   INTEGER, INTENT(INOUT), DIMENSION(Maxdsn) :: Dsn
   INTEGER, INTENT(INOUT) :: Dsncnt
   !
   ! Local variable declarations
   !
   INTEGER :: ans, i, i0, i1, i2, i24, i25, ihow, iline, iofl, iret, j, just, k, len, numdsn, &
         & sclu, sgrp
   CHARACTER(1), DIMENSION(1) :: blnk
   INTEGER, DIMENSION(10) :: dsninp
   INTEGER, DIMENSION(25) :: dsntmp
   LOGICAL :: goback
   INTEGER, DIMENSION(1) :: itmp
   INTEGER, DIMENSION(2) :: ival
   CHARACTER(1), DIMENSION(80) :: obuff
   EXTERNAL asrtip, intchr, pmxcnw, pmxtxi, prntxt, prwmba, prwmbd, prwmlf, q1edit, q1init, &
         & qfclos, qfopen, qgeti, qgtcob, qresp, qseti, qstcob, scanbf, scanwd, shifti, zbldwr, &
         & zgtret, zipc, zipi, zmnsst, zstcma, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     select for and edit the dataset buffer

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMSFL - Fortran unit number of WDM file
   !     MAXDSN - maximum number of dataset numbers allowed
   !     PTHNAM - character string of path of options selected to get here
   !     DSN    - buffer of dataset numbers
   !     DSNCNT - count of dataset numbers in buffer

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   i24 = 24
   i25 = 25
   blnk(1) = " "
   ival(1) = 1
   ival(2) = 1
   sclu = 24

   !       set prefix to window names
   100 CALL zwnsop(i1, Pthnam)
   !       show number of datasets in buffer
   IF (Dsncnt > 1) THEN
      sgrp = 6
      itmp(1) = Dsncnt
      CALL pmxtxi(Messfl, sclu, sgrp, i1, i1, -i1, i1, itmp)
   ELSE
      !         0 or 1 data set in buffer
      IF (Dsncnt == 1) THEN
         sgrp = 8
      ELSE
         sgrp = 9
      END IF
      CALL pmxcnw(Messfl, sclu, sgrp, i1, i1, -i1, j)
   END IF
   !       save text for menu
   CALL zmnsst

   !       buffer management option: 1-Add,2-Drop,3-List,4-Clear,5-Sort,
   !                                 6-Browse,7-Find,8-Input,9-Output,
   !                                 10-Return
   sgrp = 1
   CALL qresp(Messfl, sclu, sgrp, ans)
   SELECT CASE (ans)
   CASE (1)
   CASE (2)

      !         remove dsn from buffer
      !         clear temporary buffer
      CALL zipi(i25, i0, dsntmp)
      iret = 0
      !         make prev avail
      j = 4
      CALL zstcma(j, i1)
      IF (Dsncnt > 0) THEN
         Loop_1_1: DO
            !           data-set buffer contains at least 1 data set
            !             do screen to get data set numbers
            CALL zwnsop(i1, Pthnam)
            !             single dsn number
            sgrp = 22
            CALL q1init(Messfl, sclu, sgrp)
            dsntmp(1) = Maxdsn - Dsncnt
            IF (dsntmp(1) > 24) dsntmp(1) = 24
            CALL qseti(i25, dsntmp)
            CALL q1edit(iret)
            IF (iret == 1) THEN
               !               drop data sets from the buffer
               CALL qgeti(i25, dsntmp)
               !               shift left to clear zeros
               CALL shifti(i24, i0, i0, dsntmp(2), dsntmp(1))
               !               delete data sets from the buffer
               CALL prwmbd(Messfl, sclu, Wdmsfl, dsntmp(1), dsntmp(2), Maxdsn, Dsncnt, Dsn)
               goback = .FALSE.
            ELSE IF (iret == -1) THEN
               !               oops, try again
               goback = .TRUE.
            ELSE
               !               assume previous
               goback = .FALSE.
            END IF
            IF (.NOT.(goback)) EXIT Loop_1_1
         END DO Loop_1_1
      ELSE
         !           no data sets in buffer to remove
         sgrp = 10
         CALL prntxt(Messfl, sclu, sgrp)
      END IF
      !         turn off prev
      CALL zstcma(j, i0)

      GOTO 300
   CASE (3)

      !         list dsn in buffer, first set window name
      CALL zwnsop(i1, Pthnam)
      IF (Dsncnt > 1) THEN
         !           lots of datasets in buffer
         sgrp = 6
         itmp(1) = Dsncnt
         CALL pmxtxi(Messfl, sclu, sgrp, i1, i1, -i1, i1, itmp)
      ELSE IF (Dsncnt == 1) THEN
         !           only one dataset in buffer
         sgrp = 8
         CALL pmxcnw(Messfl, sclu, sgrp, i1, i1, -i1, i)
      ELSE
         !           empty buffer
         sgrp = 9
         CALL prntxt(Messfl, sclu, sgrp)
      END IF
      IF (Dsncnt > 0) THEN
         i = 0
         just = 0
         CALL zbldwr(i1, blnk, i0, -i1, k)
         !           keep track of number of lines output
         iline = 3
         120 len = 80
         CALL zipc(len, blnk, obuff)
         len = 1
         Loop_1_2: DO
            i = i + 1
            j = 7
            CALL intchr(Dsn(i), j, just, k, obuff(len))
            len = len + 8
            IF (len >= 41 .OR. i >= Dsncnt) THEN

               iline = iline + 1
               IF (iline == 49) THEN
                  !               last line allowed to put text to
                  i = Dsncnt
                  !               show more data sets out there
                  obuff(len) = "."
                  obuff(len + 1) = "."
                  obuff(len + 2) = "."
               END IF
               CALL zbldwr(len, obuff, i0, -i1, k)
               IF (i < Dsncnt) GOTO 120
               len = 0
               CALL zbldwr(len, blnk, i0, i0, k)
               EXIT Loop_1_2
            END IF
         END DO Loop_1_2
      END IF
      GOTO 300
   CASE (4)

      !         clear out buffer
      Dsncnt = 0
      CALL zipi(Maxdsn, i0, Dsn)
      GOTO 300
   CASE (5)

      !         sort by dsn
      !           only if some data sets to sort
      IF (Dsncnt > 0) CALL asrtip(Dsncnt, Dsn)
      GOTO 300
   CASE (6)
      GOTO 200
   CASE (7)

      !         find dataset numbers
      CALL prwmlf(Messfl, Wdmsfl, sclu, Maxdsn, Dsn, Dsncnt)
      !           sort after find if data sets to sort
      IF (Dsncnt > 0) CALL asrtip(Dsncnt, Dsn)
      GOTO 300
   CASE (8)

      !         input from file
      !         make prev avail
      j = 4
      CALL zstcma(j, i1)
      !         open an input file
      sgrp = 3
      CALL qfopen(Messfl, sclu, sgrp, iofl, iret)
      !         get return code
      CALL zgtret(i)
      !           user selected prev
      IF (i == 2) iret = 1

      IF (iret == 0) THEN
         140 i = 10
         CALL zipi(i, i0, dsninp)
         !             read a record from input file
         READ(iofl, 99001, END=180, ERR=160) dsninp
         !             how many dsns are on it
         numdsn = 10
         Loop_1_3: DO
            j = 0
            IF (dsninp(numdsn) == 0) THEN
               !                 not one here
               numdsn = numdsn - 1
               j = 1
            END IF
            IF (j/=1 .OR. numdsn <= 0) THEN

               IF (numdsn > 0) THEN
                  !               something to add to perm buffer
                  CALL prwmba(Messfl, sclu, Wdmsfl, numdsn, dsninp, Maxdsn, Dsncnt, Dsn, iret)
               ELSE
                  !               some problem
                  iret = 1
               END IF
               IF (iret/=0) EXIT Loop_1_3
               GOTO 140
            END IF
         END DO Loop_1_3
         !             read error
         160 sgrp = 11
         CALL prntxt(Messfl, sclu, sgrp)
         !             close input file
         180 CALL qfclos(iofl, i0)
      END IF

      !         turn off prev
      CALL zstcma(j, i0)
      GOTO 300
   CASE (9)

      !         output to file
      !         make prev avail
      j = 4
      CALL zstcma(j, i1)
      !         open an output file
      sgrp = 4
      CALL qfopen(Messfl, sclu, sgrp, iofl, iret)
      !         get return code
      CALL zgtret(i)
      !           user selected prev
      IF (i == 2) iret = 1

      IF (iret == 0) THEN
         !           ok to write buffer to file
         WRITE(iofl, 99001)(Dsn(i), i = 1, Dsncnt)
         !           close output file
         CALL qfclos(iofl, i0)
      END IF
      !         turn off prev
      CALL zstcma(j, i0)

      !         done
      GOTO 300
   CASE (10)
      GOTO 300
   END SELECT
   !         add
   !         clear temporary buffer
   CALL zipi(i25, i0, dsntmp)
   iret = 0
   !         make prev avail
   j = 4
   CALL zstcma(j, i1)
   !         do screen to get data set numbers
   CALL zwnsop(i1, Pthnam)
   !         single dsn number
   sgrp = 2
   CALL q1init(Messfl, sclu, sgrp)
   dsntmp(1) = Maxdsn - Dsncnt
   IF (dsntmp(1) > 24) dsntmp(1) = 24
   CALL qseti(i25, dsntmp)
   CALL q1edit(iret)
   IF (iret/=2) THEN
      !           user doesnt want prev, continue
      CALL qgeti(i25, dsntmp)
      !           shift left to clear zeros
      CALL shifti(i24, i0, i0, dsntmp(2), dsntmp(1))
      !           add data sets to buffer if they exist
      !             at least one dsn to add
      IF (dsntmp(1) > 0) CALL prwmba(Messfl, sclu, Wdmsfl, dsntmp(1), dsntmp(2), Maxdsn, Dsncnt, &
            & Dsn, iret)
   END IF
   !         turn off prev
   CALL zstcma(j, i0)
   GOTO 300

   !         browse option

   200 goback = .FALSE.
   !           make prev avail
   j = 4
   CALL zstcma(j, i1)

   !           display Browse selection screen
   sgrp = 7
   Loop_1_4: DO
      CALL zwnsop(i1, Pthnam)
      CALL q1init(Messfl, sclu, sgrp)
      CALL qstcob(i2, i1, ival)
      CALL q1edit(iret)
      IF (iret/=-1) THEN
         IF (iret == 1) THEN
            !             continue with scan
            CALL qgtcob(i2, i1, ival)
            ihow = ival(2)
            IF (ival(1) == 1) THEN
               !               wants to scan WDM file for data sets
               CALL scanwd(Messfl, sclu, Wdmsfl, ihow, Maxdsn, Pthnam, Dsn, Dsncnt, goback)

               !               wants to scan data set buffer
            ELSE IF (Dsncnt > 0) THEN
               CALL scanbf(Messfl, sclu, Wdmsfl, ihow, Maxdsn, Pthnam, Dsn, Dsncnt, goback)
            ELSE
               !                 no data sets in buffer
               sgrp = 9
               CALL prntxt(Messfl, sclu, sgrp)
            END IF
         ELSE IF (iret == 2) THEN
            !             user chose Prev--go back to Select menu
         END IF
         !         if user chose Prev on 1st scan screen, return to Browse selection
         IF (goback) GOTO 200

         !         turn off prev
         j = 4
         CALL zstcma(j, i0)
         EXIT Loop_1_4
      END IF
   END DO Loop_1_4

   300 IF (ans/=10) GOTO 100

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(10I6)

END SUBROUTINE prwmse


SUBROUTINE prwmba(Messfl, Sclu, Wdmsfl, Numdsn, Dsntmp, Maxdsn, Dsncnt, Dsn, Iret)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Numdsn
   INTEGER, INTENT(IN) :: Maxdsn
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Wdmsfl
   INTEGER, DIMENSION(Numdsn) :: Dsntmp
   INTEGER, INTENT(INOUT) :: Dsncnt
   INTEGER, INTENT(INOUT), DIMENSION(Maxdsn) :: Dsn
   INTEGER, INTENT(OUT) :: Iret
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(1) :: blnk
   INTEGER :: flg, i, i0, i1, init, j, retc, rrec, sgrp
   EXTERNAL pmxtxi, wddsck, zbldwr, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     add datasets from either add or input to buffer

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     SCLU   - Cluster containing information for this routine
   !     WDMSFL - Fortran unit number of WDM file
   !     NUMDSN - number of datasets to try to add to buffer
   !     DSNTMP - array containing data-set number to try to add
   !     MAXDSN - maximum number of dataset numbers allowed
   !     DSNCNT - count of dataset numbers in buffer
   !     DSN    - buffer of dataset numbers
   !     IRET   - return code, 0 - ok, 1 - user wants to interrupt

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   blnk(1) = " "
   !     initialize output screen
   init = 0
   !     assume ok exit
   Iret = 0

   DO i = 1, Numdsn
      !       try to add data-set numbers user specified
      CALL wddsck(Wdmsfl, Dsntmp(i), rrec, retc)
      IF (retc == 0) THEN
         !         dsn exists, be sure not in buffer
         flg = 0
         j = 0
         Loop_2_1: DO
            j = j + 1
            !             data-set already in buffer
            IF (Dsn(j) == Dsntmp(i)) flg = 1
            IF (j >= Dsncnt .OR. flg/=0) THEN

               IF (flg == 1) THEN
                  !           data-set already in buffer
                  sgrp = 61
                  CALL pmxtxi(Messfl, Sclu, sgrp, i1, init, i1, i1, Dsntmp(i))
                  init = -1
               ELSE IF (Dsncnt < Maxdsn) THEN
                  !           add data set to buffer
                  Dsncnt = Dsncnt + 1
                  Dsn(Dsncnt) = Dsntmp(i)
               ELSE
                  !           buffer full
                  sgrp = 63
                  CALL pmxtxi(Messfl, Sclu, sgrp, i1, init, i1, i1, Dsntmp(i))
                  init = -1
               END IF
               EXIT Loop_2_1
            END IF
         END DO Loop_2_1
      ELSE
         !         dsn does not exist
         sgrp = 62
         CALL pmxtxi(Messfl, Sclu, sgrp, i1, init, i1, i1, Dsntmp(i))
         init = -1
      END IF
   END DO

   IF (init < 0) THEN
      !       problems with some of the data sets
      !       make interrupt available
      j = 16
      CALL zstcma(j, i1)
      !       hold screen
      CALL zbldwr(i0, blnk, i0, i0, j)
      !         user wants to interrupt
      IF (j == 7) Iret = 1
      !       turn off interrupt
      j = 16
      CALL zstcma(j, i0)
   END IF

END SUBROUTINE prwmba


SUBROUTINE prwmbd(Messfl, Sclu, Wdmsfl, Numdsn, Dsntmp, Maxdsn, Dsncnt, Dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Numdsn
   INTEGER, INTENT(IN) :: Maxdsn
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Wdmsfl
   INTEGER, DIMENSION(Numdsn) :: Dsntmp
   INTEGER, INTENT(INOUT) :: Dsncnt
   INTEGER, INTENT(INOUT), DIMENSION(Maxdsn) :: Dsn
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(1) :: blnk
   INTEGER :: flg, i, i0, i1, init, j, sgrp
   EXTERNAL pmxtxi, zbldwr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Delete datasets from Eliminate option to buffer.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     SCLU   - Cluster containing information for this routine
   !     WDMSFL - Fortran unit number of WDM file
   !     NUMDSN - number of datasets to try to add to buffer
   !     DSNTMP - array containing data-set number to try to add
   !     MAXDSN - maximum number of dataset numbers allowed
   !     DSNCNT - count of dataset numbers in buffer
   !     DSN    - buffer of dataset numbers

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   blnk(1) = " "
   !     initialize output screen
   init = 0

   DO i = 1, Numdsn
      !       try to remove specified data sets from buffer
      flg = 0
      j = 0
      Loop_2_2: DO
         j = j + 1
         !           data set is in buffer
         IF (Dsn(j) == Dsntmp(i)) flg = 1
         IF (j >= Dsncnt .OR. flg/=0) THEN
            IF (flg == 1) THEN
               !         dsn in buffer, remove it
               IF (j < Dsncnt) THEN
                  Loop_3_1: DO
                     Dsn(j) = Dsn(j + 1)
                     j = j + 1
                     IF (j >= Dsncnt) EXIT Loop_3_1
                  END DO Loop_3_1
               END IF
               Dsn(j) = 0
               Dsncnt = Dsncnt - 1
            ELSE
               !         dsn not in buffer
               sgrp = 5
               CALL pmxtxi(Messfl, Sclu, sgrp, i1, init, i1, i1, Dsntmp(i))
               init = -1
            END IF
            EXIT Loop_2_2
         END IF
      END DO Loop_2_2
   END DO
   !       problems with some of the data sets, hold screen
   IF (init < 0) CALL zbldwr(i0, blnk, i0, i0, j)

END SUBROUTINE prwmbd


SUBROUTINE prwmlf(Messfl, Wdmsfl, Sclu, Maxdsn, Dsn, Dsncnt)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CPARAM.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Maxdsn
   INTEGER :: Messfl
   INTEGER :: Wdmsfl
   INTEGER :: Sclu
   INTEGER, DIMENSION(Maxdsn) :: Dsn
   INTEGER :: Dsncnt
   !
   ! Local variable declarations
   !
   INTEGER :: again, ans, dsbful, i, k, l, m, nsaflg, retcod, rtcmnd, sacnt, saorix, sgrp, stype, &
         & type
   CHARACTER(1), DIMENSION(1) :: blnk
   CHARACTER(4) :: cdum
   INTEGER, DIMENSION(1) :: dsnmax, dsnmin
   INTEGER, DIMENSION(7), SAVE :: dstyps
   INTEGER, SAVE :: i1, i2, i3, i6
   CHARACTER(1), DIMENSION(80) :: obuff
   INTEGER(KIND=INT32), DIMENSION(30) :: saval
   CHARACTER(1), DIMENSION(12) :: typstr
   EXTERNAL prntxt, prwfds, prwfls, q1edit, q1init, qgetco, qgetib, qgetrb, qgtcob, qgtctf, qresp, &
         & qresps, qstctf, wdsagx, zipc, zipi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     finds dataset numbers within the WDMS file
   !     based on user supplied specifications

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMSFL - Fortran unit number of WDM file
   !     SCLU   - Cluster containing information for this routine
   !     MAXDSN - maximum number of dataset numbers allowed
   !     DSN    - array of dataset numbers
   !     DSNCNT - count of dataset numbers in DSN

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA dstyps/0, 1, 2, 5, 7, 8, 9/
   DATA i1, i2, i3, i6/1, 2, 3, 6/

   !     + + + END SPECIFICATIONS + + +

   dsbful = 0
   blnk(1) = " "

   !     init to search for all data set types
   type = 0
   i = 12
   CALL zipc(i, blnk, typstr)
   typstr(1) = "A"
   typstr(2) = "l"
   typstr(3) = "l"

   !     init to not use any attributes
   saorix = 1
   sacnt = 0
   !     fill 'OR' index buffer with 0
   CALL zipi(SACNMX, sacnt, saor)

   !       Find type: 1-Type,2-Number,3-Subset,4-Attributes,5-Execute,6-Return
   100 sgrp = 23
   CALL qresp(Messfl, Sclu, sgrp, stype)

   IF (stype == 1) THEN
      !         determine which dataset type
      sgrp = 24
      i = 12
      CALL qresps(Messfl, Sclu, sgrp, i, i1, typstr, type)
      type = dstyps(type)
   ELSE IF (stype == 2) THEN
      Loop_1_1: DO
         !         search by dsn, get range
         sgrp = 40
         CALL q1init(Messfl, Sclu, sgrp)
         CALL q1edit(rtcmnd)
         IF (rtcmnd == 1) THEN
            CALL qgetib(i1, i1, dsnmin)
            CALL qgetib(i1, i2, dsnmax)
            again = 0
         ELSE
            !             assume oops
            again = 1
         END IF
         IF (again/=1) THEN
            type = -1
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   ELSE IF (stype == 3) THEN
      !         search thru buffer
      IF (Dsncnt == 0) THEN
         !           buffer is empty
         sgrp = 46
         CALL prntxt(Messfl, Sclu, sgrp)
         type = -3
      ELSE
         type = -2
      END IF
   ELSE IF (stype == 4) THEN
      Loop_1_5: DO
         !         which attributes
         !           come back here if an 'OR' condition is added
         sacnt = sacnt + 1
         CALL wdsagx(Messfl, saind(sacnt), sanam(1, sacnt), satyp(sacnt), salen(sacnt), nsaflg)

         IF (nsaflg/=0) THEN
            ans = 1
            !               not done
         ELSE IF (saind(sacnt) > 0) THEN
            !                 attribute is valid, store where string or value starts
            IF (sacnt == 1) THEN
               sabeg(sacnt) = 1
            ELSE IF (satyp(sacnt - 1) == 3) THEN
               !                     previous type was character
               sabeg(sacnt) = sabeg(sacnt - 1) + (salen(sacnt - 1) / 4)
            ELSE
               sabeg(sacnt) = sabeg(sacnt - 1) + salen(sacnt - 1)
            END IF
            !                 get a value or range
            i = satyp(sacnt)
            IF (i == 1) THEN
               Loop_2_2: DO
                  !                   integer type, get min, max, and t/f
                  sgrp = 32
                  CALL q1init(Messfl, Sclu, sgrp)
                  CALL qstctf(i2, i6, sanam(1, sacnt))
                  CALL q1edit(rtcmnd)
                  IF (rtcmnd == 1) THEN
                     !                       get values
                     CALL qgetib(i1, i1, saimin(sacnt))
                     CALL qgetib(i1, i2, saimax(sacnt))
                     CALL qgetco(i1, sacond(sacnt))
                     again = 0
                  ELSE
                     !                       assume oops
                     again = 1
                  END IF
                  IF (again/=1) EXIT Loop_2_2
               END DO Loop_2_2
            ELSE IF (i == 2) THEN
               Loop_2_3: DO
                  !                   real type, get min, max, and t/f
                  sgrp = 34
                  CALL q1init(Messfl, Sclu, sgrp)
                  CALL qstctf(i2, i6, sanam(1, sacnt))
                  CALL q1edit(rtcmnd)
                  IF (rtcmnd == 1) THEN
                     !                       get values
                     CALL qgetrb(i1, i1, sarmin(sacnt))
                     CALL qgetrb(i1, i2, sarmax(sacnt))
                     CALL qgetco(i1, sacond(sacnt))
                     again = 0
                  ELSE
                     !                       assume oops
                     again = 1
                  END IF
                  IF (again/=1) EXIT Loop_2_3
               END DO Loop_2_3
            ELSE
               Loop_2_4: DO
                  !                   better be character, get value and t/f
                  sgrp = 36
                  CALL q1init(Messfl, Sclu, sgrp)
                  CALL qstctf(i3, i6, sanam(1, sacnt))
                  CALL q1edit(rtcmnd)
                  IF (rtcmnd == 1) THEN
                     !                       get values
                     CALL qgtctf(i1, salen(sacnt), obuff)
                     CALL qgtcob(i1, i2, sacond(sacnt))
                     again = 0
                  ELSE
                     !                       assume oops
                     again = 1
                  END IF
                  IF (again/=1) THEN
                     !                   put string stored as 1 char/word into 4/word
                     k = sabeg(sacnt)
                     DO l = 1, salen(sacnt), 4
                        WRITE(cdum, 99002)(obuff(m), m = l, l + 3)

                        !     + + + OUTPUT FORMATS + + +
                        99002 FORMAT(4A1)
                        READ(cdum, 99001) saval(k)

                        !     + + + INPUT FORMATS + + +
                        99001 FORMAT(a4)
                        k = k + 1
                     END DO
                     EXIT Loop_2_4
                  END IF
               END DO Loop_2_4
            END IF

            ans = 1
            IF (sacnt < SACNMX) THEN
               !                   will more be used
               sgrp = 26
               CALL qresp(Messfl, Sclu, sgrp, ans)
            END IF
         END IF
         IF (ans/=2) THEN
            !             dont count this attribute
            IF (saind(sacnt) == 0 .OR. saind(sacnt) == 38) sacnt = sacnt - 1

            saor(saorix) = sacnt
            saorix = saorix + 1
            ans = 1
            IF (sacnt < SACNMX .AND. nsaflg == 0) THEN
               !             should 'or' condition be used
               sgrp = 44
               CALL qresp(Messfl, Sclu, sgrp, ans)
            END IF
            IF (ans/=2) EXIT Loop_1_5
         END IF
      END DO Loop_1_5
   ELSE IF (stype == 5) THEN
      !         list information about search
      CALL prwfls(Messfl, Sclu, type, sacnt, sanam, satyp, sabeg, saval, salen, saimin, saimax, &
            & sarmin, sarmax, sacond, saor, dsnmin(1), dsnmax(1), typstr, retcod)

      !           do search
      IF (retcod == 0) CALL prwfds(Wdmsfl, type, sacnt, saind, satyp, sabeg, saval, salen, saimin, &
            & saimax, sarmin, sarmax, sacond, saor, Messfl, Sclu, Maxdsn, &
            & dsnmin(1), dsnmax(1), Dsn, Dsncnt, dsbful)
   END IF
   IF (stype/=6) GOTO 100

END SUBROUTINE prwmlf


SUBROUTINE prwfls(Messfl, Sclu, Type, Sacnt, Sanam, Satyp, Sabeg, Saval, Salen, Saimin, Saimax, &
      & Sarmin, Sarmax, Sacond, Saor, Dsnmin, Dsnmax, Typstr, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER, INTENT(IN) :: Type
   INTEGER, INTENT(IN) :: Sacnt
   CHARACTER(1), DIMENSION(6, *) :: Sanam
   INTEGER, INTENT(IN), DIMENSION(*) :: Satyp
   INTEGER, INTENT(IN), DIMENSION(*) :: Sabeg
   INTEGER(KIND=INT32), INTENT(IN), DIMENSION(30) :: Saval
   INTEGER, INTENT(IN), DIMENSION(*) :: Salen
   INTEGER, DIMENSION(*) :: Saimin
   INTEGER, DIMENSION(*) :: Saimax
   REAL, DIMENSION(*) :: Sarmin
   REAL, DIMENSION(*) :: Sarmax
   INTEGER, INTENT(IN), DIMENSION(*) :: Sacond
   INTEGER, INTENT(IN), DIMENSION(*) :: Saor
   INTEGER, INTENT(IN) :: Dsnmin
   INTEGER, INTENT(IN) :: Dsnmax
   CHARACTER(1), DIMENSION(12) :: Typstr
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(1), SAVE :: blnk
   CHARACTER(4) :: cdum
   INTEGER, DIMENSION(2) :: dsns
   INTEGER :: i, i0, i1, i2, j, k, k1, k2, k3, kand, len, saorin, sgrp
   CHARACTER(1), DIMENSION(80) :: obuff
   EXTERNAL chrchr, chrins, decchr, gettxt, intchr, pmxcnw, pmxtxi, zbldwr, zgtret, zipc, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     list information about dataset search

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     SCLU   - Cluster containing messages for this routine
   !     TYPE   - type of dataset searching for, 1- timeseries
   !     SACNT  - number of search attributes to be considered
   !     SANAM  - array of search attribute names
   !     SATYP  - array of search attribute type indicators
   !              1 - integer number
   !              2 - real number
   !              3 - alphanumeric character
   !     SABEG  - array of beginning positions in value arrays
   !     SAVAL  - array of character values
   !     SALEN  - array of search attribute lengths
   !     SAIMIN - array of minimum acceptable values, integer attributes
   !     SAIMAX - array of maximum acceptable values, integer attributes
   !     SARMIN - array of minimum acceptable values, real attributes
   !     SARMAX - array of maximum acceptable values, real attributes
   !     SACOND - array of condition values
   !              1 - true
   !              2 - false
   !     SAOR   - array of or condition values
   !     DSNMIN - minimum dataset number to consider
   !     DSNMAX - maximum dataset number to consider
   !     TYPSTR - name of dataset type searching
   !     RETCOD - return code

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA blnk/" "/

   !     + + + END SPECIFICATIONS + + +

   len = 40
   CALL zipc(len, blnk, obuff)

   i0 = 0
   i1 = 1
   i2 = 2
   !     make prev available
   j = 4
   CALL zstcma(j, i1)

   IF (Type == -2) THEN
      !       searching through buffer
      sgrp = 51
      CALL pmxcnw(Messfl, Sclu, sgrp, i1, i1, -i1, i)
   ELSE IF (Type == -1) THEN
      !       searching by dsn
      dsns(1) = Dsnmin
      dsns(2) = Dsnmax
      sgrp = 52
      CALL pmxtxi(Messfl, Sclu, sgrp, i1, i1, -i1, i2, dsns)
   ELSE
      !       searching by type
      sgrp = 53
      len = 80
      CALL gettxt(Messfl, Sclu, sgrp, len, obuff)
      len = len + 2
      i = 12
      CALL chrchr(i, Typstr, obuff(len))
      len = len + i - 1
      CALL zbldwr(len, obuff, i1, -i1, i)
   END IF

   CALL zbldwr(i1, blnk, i0, -i1, i)

   IF (Sacnt == 0) THEN
      !       all datasets
      sgrp = 54
      CALL pmxcnw(Messfl, Sclu, sgrp, i1, -i1, i0, i)
   ELSE
      !       search criteria
      sgrp = 55
      CALL pmxcnw(Messfl, Sclu, sgrp, i1, -i1, -i1, i)
      saorin = 1
      DO i = 1, Sacnt
         !         clear the output buffer
         len = 80
         CALL zipc(len, blnk, obuff)
         !         fill the output buffer template
         sgrp = 56
         CALL gettxt(Messfl, Sclu, sgrp, len, obuff)
         !         starting position of AND
         kand = 36
         j = 6
         CALL chrchr(j, Sanam(1, i), obuff(17))
         IF (Satyp(i) == 3) THEN
            !           character type
            obuff(14) = blnk(1)
            obuff(15) = blnk(1)
            obuff(24) = blnk(1)
            IF (Salen(i) > 8) THEN
               !             move AND to right
               len = 80
               DO j = 9, Salen(i)
                  CALL chrins(len, kand, blnk, obuff)
                  kand = kand + 1
               END DO
            END IF
            k = Sabeg(i)
            k1 = 27
            DO j = 1, Salen(i), 4
               WRITE(cdum, 99002) Saval(k)

               !     + + + OUTPUT FORMATS + + +
               99002 FORMAT(a4)
               k = k + 1
               k2 = k1 + 3
               READ(cdum, 99001)(obuff(k3), k3 = k1, k2)

               !     + + + INPUT FORMATS + + +
               99001 FORMAT(4A1)
               k1 = k1 + 4
            END DO
         ELSE
            !           integer or real type
            len = 8
            IF (Satyp(i) == 1) THEN
               j = 0
               CALL intchr(Saimin(i), len, j, k, obuff(5))
               j = 1
               CALL intchr(Saimax(i), len, j, k, obuff(27))
            ELSE
               j = 0
               CALL decchr(Sarmin(i), len, j, k, obuff(5))
               j = 1
               CALL decchr(Sarmax(i), len, j, k, obuff(27))
            END IF
         END IF
         IF (i == Saor(saorin) .OR. i == Sacnt) THEN
            !           not 'and' condition
            len = 4
            CALL zipc(len, blnk, obuff(kand))
         END IF
         IF (Sacond(i)/=2) THEN
            !           true condition
            len = 4
            CALL zipc(len, blnk, obuff(1))
         END IF
         len = 78
         CALL zbldwr(len, obuff, i0, i1, k)
         IF (i == Saor(saorin) .AND. i/=Sacnt) THEN
            !           'or' condition
            sgrp = 57
            CALL pmxcnw(Messfl, Sclu, sgrp, i1, -i1, i1, k)
            saorin = saorin + 1
         END IF
      END DO
      CALL zbldwr(i0, blnk, i0, i0, k)
   END IF
   !     get return code
   CALL zgtret(k)
   IF (k == 2) THEN
      !       user wants back
      Retcod = 1
   ELSE
      !       onward
      Retcod = 0
   END IF
   !     turn off avail of prev
   j = 4
   CALL zstcma(j, i0)

END SUBROUTINE prwfls


SUBROUTINE prwfds(Wdmsfl, Type, Sacnt, Saind, Satyp, Sabeg, Saval, Salen, Saimin, Saimax, Sarmin, &
      & Sarmax, Sacond, Saor, Messfl, Sclu, Maxdsn, Dsnmin, Dsnmax, Dsn, Dsncnt, Dsbful)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CDRLOC.INC'
   INCLUDE 'CFBUFF.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Maxdsn
   INTEGER :: Wdmsfl
   INTEGER, INTENT(IN) :: Type
   INTEGER :: Sacnt
   INTEGER, DIMENSION(*) :: Saind
   INTEGER, DIMENSION(*) :: Satyp
   INTEGER, DIMENSION(*) :: Sabeg
   INTEGER(KIND=INT32), DIMENSION(30) :: Saval
   INTEGER, DIMENSION(*) :: Salen
   INTEGER, DIMENSION(*) :: Saimin
   INTEGER, DIMENSION(*) :: Saimax
   REAL, DIMENSION(*) :: Sarmin
   REAL, DIMENSION(*) :: Sarmax
   INTEGER, DIMENSION(*) :: Sacond
   INTEGER, DIMENSION(*) :: Saor
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER, INTENT(IN) :: Dsnmin
   INTEGER, INTENT(IN) :: Dsnmax
   INTEGER, INTENT(INOUT), DIMENSION(Maxdsn) :: Dsn
   INTEGER, INTENT(INOUT) :: Dsncnt
   INTEGER :: Dsbful
   !
   ! Local variable declarations
   !
   INTEGER :: dsntmp, i, i0, i1, j, ndsn, noadd, nochk, nomat, nosa, odsnct, pfdsn, retc, rind, &
         & rrec, sgrp
   INTEGER, EXTERNAL :: wdrcgo
   INTEGER, DIMENSION(1) :: dsncnt_local, i_local, noadd_local, nomat_local, nosa_local, nochk_local
   EXTERNAL pmxtxi, prwfck, wddsck
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     search WDM file for datasets matching search criteria

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMSFL - Fortran unit number of WDM file
   !     TYPE   - type of dataset searching for, 1- timeseries
   !     SACNT  - number of search attributes to be considered
   !     SAIND  - array of search attribute index numbers
   !     SATYP  - array of search attribute type indicators
   !              1 - integer number
   !              2 - real number
   !              3 - alphanumeric character
   !     SABEG  - array of beginning positions in value arrays
   !     SAVAL  - array of character values
   !     SALEN  - array of search attribute lengths
   !     SAIMIN - array of minimum acceptable values, integer attributes
   !     SAIMAX - array of maximum acceptable values, integer attributes
   !     SARMIN - array of minimum acceptable values, real attributes
   !     SARMAX - array of maximum acceptable values, real attributes
   !     SACOND - array of condition values,
   !              1 - true
   !              2 - false
   !     SAOR   - array of or condition values
   !     MESSFL - Fortran unit number of ANNIE message file
   !     SCLU   - Cluster containing information for this group
   !     MAXDSN - maximum number of dataset numbers allowed
   !     DSNMIN - minimum dataset number to consider
   !     DSNMAX - maxiumu dataset number to consider
   !     DSN    - array of dataset numbers
   !     DSNCNT - count of dataset numbers found
   !     DSBFUL - indicator flag for full DSN array
   !              0 - no
   !              1 - yes

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   odsnct = Dsncnt
   nosa = 0
   nomat = 0
   nochk = 0
   noadd = 0
   IF (Type >= 0) THEN
      i = 0
      !         loop looking by type
      50 i = i + 1
      IF (i == Type .OR. Type == 0) THEN
         !           bring file definition record into memory
         rrec = 1
         rind = wdrcgo(Wdmsfl, rrec)
         !           calculate pointers within file definition record
         pfdsn = PTsnum + (i - 1) * 2 + 1
         dsntmp = WIbuff(pfdsn, rind)

         IF (dsntmp > 0) THEN
            Loop_1_1: DO
               !               loop to check datasets
               CALL wddsck(Wdmsfl, dsntmp, rrec, retc)
               rind = wdrcgo(Wdmsfl, rrec)
               ndsn = WIbuff(2, rind)
               CALL prwfck(dsntmp, WIbuff(1, rind), WRbuff(1, rind), Sacnt, Saind, Satyp, Sabeg, &
                     & Saval, Salen, Saimin, Saimax, Sarmin, Sarmax, Sacond, Saor, Messfl, &
                     & Sclu, Maxdsn, nosa, nomat, nochk, noadd, Dsn, Dsncnt, Dsbful)
               dsntmp = ndsn
               IF (Dsbful/=0 .OR. dsntmp <= 0) EXIT Loop_1_1
            END DO Loop_1_1
         END IF
      END IF
      IF (Dsbful == 0 .AND. i < 9) GOTO 50
   ELSE IF (Type == -1) THEN
      !       loop looking by dsn range
      dsntmp = Dsnmin
      Loop_1_2: DO
         CALL wddsck(Wdmsfl, dsntmp, rrec, retc)
         IF (retc == 0) THEN
            rind = wdrcgo(Wdmsfl, rrec)
            CALL prwfck(dsntmp, WIbuff(1, rind), WRbuff(1, rind), Sacnt, Saind, Satyp, Sabeg, Saval&
                  , &
                  & Salen, Saimin, Saimax, Sarmin, Sarmax, Sacond, Saor, Messfl, Sclu, Maxdsn, &
                  & nosa, nomat, nochk, noadd, Dsn, Dsncnt, Dsbful)
         END IF
         dsntmp = dsntmp + 1
         IF (dsntmp > Dsnmax .OR. Dsbful/=0) EXIT Loop_1_2
      END DO Loop_1_2
   ELSE
      !       loop looking for buffer subset
      i = 1
      Loop_1_4: DO
         dsntmp = Dsn(i)
         CALL wddsck(Wdmsfl, dsntmp, rrec, retc)
         rind = wdrcgo(Wdmsfl, rrec)
         CALL prwfck(dsntmp, WIbuff(1, rind), WRbuff(1, rind), Sacnt, Saind, Satyp, Sabeg, Saval, &
               & Salen, Saimin, Saimax, Sarmin, Sarmax, Sacond, Saor, Messfl, Sclu, Maxdsn, &
               & nosa, nomat, nochk, noadd, Dsn, Dsncnt, Dsbful)
         IF (noadd > 0) THEN
            !           dataset met the search criteria
            i = i + 1
            noadd = 0
         ELSE
            !           not a match, dataset in buffer, remove it
            j = i
            IF (j < Dsncnt) THEN
               Loop_2_3: DO
                  Dsn(j) = Dsn(j + 1)
                  j = j + 1
                  IF (j >= Dsncnt) EXIT Loop_2_3
               END DO Loop_2_3
            END IF
            Dsn(Dsncnt) = 0
            Dsncnt = Dsncnt - 1
         END IF
         IF (i > Dsncnt) EXIT Loop_1_4
      END DO Loop_1_4
   END IF

   !     num dsn checked
   sgrp = 39
   nochk_local(1) = nochk
   CALL pmxtxi(Messfl, Sclu, sgrp, i1, i1, -i1, i1, nochk_local)
   IF (nosa > 0) THEN
      !       num of dsn without attributes
      sgrp = 29
      nosa_local(1) = nosa
      CALL pmxtxi(Messfl, Sclu, sgrp, i1, -i1, -i1, i1, nosa_local)
   END IF

   IF (nomat > 0) THEN
      !       num of dsn no match
      sgrp = 37
      nomat_local(1) = nomat
      CALL pmxtxi(Messfl, Sclu, sgrp, i1, -i1, -i1, i1, nomat_local)
   END IF

   IF (noadd > 0) THEN
      !       num dsn not added, already present
      sgrp = 42
      noadd_local(1) = noadd
      CALL pmxtxi(Messfl, Sclu, sgrp, i1, -i1, -i1, i1, noadd_local)
   END IF

   !     num dsn added
   i = Dsncnt - odsnct
   IF (i >= 0) THEN
      sgrp = 30
      i_local(1) = i
      CALL pmxtxi(Messfl, Sclu, sgrp, i1, -i1, i0, i1, i_local)
   ELSE IF (i <= 0) THEN
      !       num dsn now in buffer
      sgrp = 45
      dsncnt_local(1) = Dsncnt
      CALL pmxtxi(Messfl, Sclu, sgrp, i1, -i1, i0, i1, dsncnt_local)
   END IF

END SUBROUTINE prwfds


SUBROUTINE prwfck(Dsntmp, Tibuff, Trbuff, Sacnt, Saind, Satyp, Sabeg, Saval, Salen, Saimin, &
      & Saimax, Sarmin, Sarmax, Sacond, Saor, Messfl, Sclu, Maxdsn, Nosa, Nomat, Nochk, &
      & Noadd, Dsn, Dsncnt, Dsbful)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Maxdsn
   INTEGER, INTENT(IN) :: Dsntmp
   INTEGER(KIND=INT32), DIMENSION(512) :: Tibuff
   REAL, INTENT(IN), DIMENSION(512) :: Trbuff
   INTEGER, INTENT(IN) :: Sacnt
   INTEGER, DIMENSION(*) :: Saind
   INTEGER, INTENT(IN), DIMENSION(*) :: Satyp
   INTEGER, INTENT(IN), DIMENSION(*) :: Sabeg
   INTEGER(KIND=INT32), INTENT(IN), DIMENSION(30) :: Saval
   INTEGER, INTENT(IN), DIMENSION(*) :: Salen
   INTEGER, INTENT(IN), DIMENSION(*) :: Saimin
   INTEGER, INTENT(IN), DIMENSION(*) :: Saimax
   REAL, INTENT(IN), DIMENSION(*) :: Sarmin
   REAL, INTENT(IN), DIMENSION(*) :: Sarmax
   INTEGER, INTENT(IN), DIMENSION(*) :: Sacond
   INTEGER, INTENT(IN), DIMENSION(*) :: Saor
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER, INTENT(INOUT) :: Nosa
   INTEGER, INTENT(INOUT) :: Nomat
   INTEGER, INTENT(INOUT) :: Nochk
   INTEGER, INTENT(INOUT) :: Noadd
   INTEGER, INTENT(INOUT), DIMENSION(Maxdsn) :: Dsn
   INTEGER, INTENT(INOUT) :: Dsncnt
   INTEGER, INTENT(OUT) :: Dsbful
   !
   ! Local variable declarations
   !
   INTEGER :: dsadd, i, itmp, j, k, samat, saorfg, saorix, sapos, sgrp
   REAL :: rtmp
   INTEGER, EXTERNAL :: wdsasv
   INTEGER, DIMENSION(1) :: nochk_local
   EXTERNAL pmxtxi, prntxt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     checks datasets for match of specified search attributes

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DSNTMP - current dsn being checked
   !     TIBUFF - integer version of current label
   !     TRBUFF - real version of current label
   !     SACNT  - number of search attributes to be considered
   !     SAIND  - array of search attribute index numbers
   !     SATYP  - array of search attribute type indicators
   !              1 - integer number
   !              2 - real number
   !              3 - alphanumeric character
   !     SABEG  - array of beginning positions in value arrays
   !     SAVAL  - array of character values
   !     SALEN  - array of search attribute lengths
   !     SAIMIN - array of minimum acceptable values, integer attributes
   !     SAIMAX - array of maximum acceptable values, integer attributes
   !     SARMIN - array of minimum acceptable values, real attributes
   !     SARMAX - array of maximum acceptable values, real attributes
   !     SACOND - array of condition values,
   !              1 - true
   !              2 - false
   !     SAOR   - array of or condition values
   !     MESSFL - Fortran unit number of ANNIE message file
   !     SCLU   - message file group number
   !     MAXDSN - maximum number of dataset numbers
   !     NOSA   - num dsn missing attributes
   !     NOMAT  - num dsn not matching
   !     NOCHK  - num dsn checked
   !     NOADD  - num dsn added to buffer
   !     DSN    - array of dataset numbers
   !     DSNCNT - count of dataset numbers in DSN
   !     DSBFUL - indicator flag for full DSN array
   !              0 - no
   !              1 - yes

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   Dsbful = 0
   saorix = 1
   IF (Sacnt/=0) THEN
      !       check individual attributes
      saorfg = 1
      i = 0
      50 samat = 1
      Loop_1_1: DO
         i = i + 1
         IF (Tibuff(10)/=0) THEN
            !             okay to find start of search attribute
            sapos = wdsasv(Saind(i), Tibuff)
         ELSE
            sapos = 0
         END IF
         IF (sapos > 0) THEN
            !             attribute present, check value
            SELECT CASE (Satyp(i))
            CASE (1)
            CASE (2)
               !               real
               rtmp = Trbuff(sapos)
               IF (rtmp < Sarmin(i) .OR. rtmp > Sarmax(i)) samat = 0
               GOTO 60
            CASE (3)
               !               character
               k = Sabeg(i)
               j = 0
               DO
                  j = j + 1
                  !                   not a match
                  IF (Tibuff(sapos + j - 1)/=Saval(k)) samat = 0
                  k = k + 1
                  IF (j >= (Salen(i) / 4) .OR. samat/=1) GOTO 60
               END DO
            END SELECT
            !               integer
            itmp = Tibuff(sapos)
            IF (itmp < Saimin(i) .OR. itmp > Saimax(i)) samat = 0
            60 IF (Sacond(i) == 2) THEN
               !               use not true condition
               IF (samat == 0) THEN
                  samat = 1
               ELSE
                  samat = 0
               END IF
            END IF
         ELSE
            samat = 0
            !             only count missing attribute if on last 'or'
            !               count it
            IF (Saor(saorix) == Sacnt) Nosa = Nosa + 1
         END IF
         IF (samat/=1 .OR. i >= Saor(saorix)) THEN
            !         maybe we will make it on an 'or' condition
            IF (Saor(saorix) >= Sacnt) THEN
               !           no or
               saorfg = 0
            ELSE
               !           or case, point to correct attribute
               i = Saor(saorix)
               saorix = saorix + 1
            END IF
            IF (samat == 0 .AND. saorfg/=0) GOTO 50
            IF (samat == 0) Nomat = Nomat + 1
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   ELSE
      !       no search criteria, all match
      samat = 1
   END IF

   IF (samat == 1) THEN
      !       add dsn to buffer if not there
      dsadd = 1
      DO i = 1, Dsncnt
         !           already there
         IF (Dsn(i) == Dsntmp) dsadd = 0
      END DO

      IF (dsadd/=1) THEN
         !         didnt add it
         Noadd = Noadd + 1
      ELSE IF (Dsncnt < Maxdsn) THEN
         !           add new dataset
         Dsncnt = Dsncnt + 1
         Dsn(Dsncnt) = Dsntmp
      ELSE
         !           buffer full
         Dsbful = 1
         sgrp = 28
         CALL prntxt(Messfl, Sclu, sgrp)
      END IF
   END IF

   Nochk = Nochk + 1
   IF (mod(Nochk, 50) == 0) THEN
      !       num dsn checked
      sgrp = 39
      i = 1
      j = 0
      nochk_local(1) = Nochk
      CALL pmxtxi(Messfl, Sclu, sgrp, i, j, i, i, nochk_local)
   END IF

END SUBROUTINE prwfck


SUBROUTINE scanwd(Messfl, Sclu, Wdmsfl, Ihow, Maxdsn, Pthnam, Dsn, Dsncnt, Goback)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Maxdsn
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Wdmsfl
   INTEGER :: Ihow
   CHARACTER(8), INTENT(IN), DIMENSION(1) :: Pthnam
   INTEGER, INTENT(INOUT), DIMENSION(Maxdsn) :: Dsn
   INTEGER, INTENT(INOUT) :: Dsncnt
   LOGICAL, INTENT(OUT) :: Goback
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(1), SAVE :: blnk
   INTEGER :: check, count, dsnck, dstype, i, i0, i1, i3, i8, icnt, inbuff, incr, indx, intrid, &
         & inum, iret, iwrt, j, just, k, l73, lincnt, line, m, maxlin, morefg, olen, pos, &
         & previd, scinit, sgrp, toomny, wcnt
   CHARACTER(8), DIMENSION(3) :: cwnam
   INTEGER, DIMENSION(8) :: dsnt
   INTEGER, DIMENSION(1) :: ino, iyes, yorn
   INTEGER, DIMENSION(2) :: ival
   CHARACTER(1), DIMENSION(73) :: obuff
   LOGICAL :: oops, prev
   INTEGER, EXTERNAL :: wdckdt
   CHARACTER(1), DIMENSION(8) :: wnam
   EXTERNAL carvar, intchr, pmxtxi, q1edit, q1init, qgtcob, qstcob, qstctf, scntxt, wddsnp, &
         & wddsnx, zipc, zipi, zstcma, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine lists all data sets in the user's WDM file (8 per
   !     screen w/ a 2-line header) to let the user select data sets for
   !     further processing.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of AIDE message file
   !     WDMSFL - Fortran unit number of WDM file
   !     SCLU   - Cluster containing information for this routine
   !     IHOW   - flag for type of information to get
   !              1 - dsn, ds type, tstype, station name/ds description
   !              2 - dsn, ds type, tstype, location attributes
   !              3 - dsn, ds type, tstype, period of record, station ID
   !              4 - station name/ds descrip. for message data sets only
   !     PTHNAM - character string of path of options selected to get here
   !     MAXDSN - maximum number of data-set numbers allowed
   !     DSN    - array of data-set numbers
   !     DSNCNT - count of data-set numbers in DSN
   !     GOBACK - Boolean flag:  .TRUE. if user wants to go back to
   !              Browse selection screen

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     COUNT  - total number of data sets on WDM file
   !     DSNCK  - data set to be checked for existence (1-32000)
   !     DSNCNT - counter of DSN buffer for selected sites
   !     ICNT   - order number of data sets displayed so far--used to
   !              display sequence number of screen (e.g. "2 of 5")
   !     LINE   - counter for stations displayed on each screen

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNAL + + +

   !     + + + DATA INITIALIZATION + + +
   DATA blnk/" "/

   !     + + + END SPECIFICATIONS + + +

   ino(1) = 1
   iyes(1) = 2
   i0 = 0
   i1 = 1
   i3 = 3
   i8 = 8
   l73 = 73
   Goback = .FALSE.
   previd = 4
   intrid = 16
   just = 1
   toomny = 0
   dsnck = 0
   line = 1
   incr = 1

   !     find total number of data sets on WDM file
   count = 0
   check = 0
   Loop_1_1: DO
      check = check + 1
      CALL wddsnx(Wdmsfl, check)
      IF (check > 0) THEN
         !         found data set; if IHOW.EQ.4, check data-set type
         IF (Ihow == 4) dstype = wdckdt(Wdmsfl, check)

         !         count ds only if IHOW.NE.4 or IHOW.EQ.4 and dstype is msg.
         IF (Ihow/=4 .OR. (Ihow == 4 .AND. dstype == 9)) count = count + 1
         morefg = 1
      ELSE
         morefg = 0
      END IF
      IF (morefg/=1 .OR. check >= 32000) THEN

         !     enable Prev and Intrpt
         CALL zstcma(previd, i1)
         CALL zstcma(intrid, i1)

         icnt = 0
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1
   !     begin loop to find and display all sites
   !         return here if oops or prev
   100 prev = .FALSE.
   oops = .FALSE.

   lincnt = 0
   CALL zipi(i8, i0, dsnt)
   Loop_1_2: DO
      !           fill DSNT with up to 8 of the next/previous data-set numbers
      dsnck = dsnck + incr
      CALL wddsnp(Wdmsfl, incr, dsnck)
      IF (dsnck > 0) THEN
         !             found data set; if IHOW.EQ.4, check data-set type
         IF (Ihow == 4) dstype = wdckdt(Wdmsfl, dsnck)

         IF (Ihow/=4 .OR. (Ihow == 4 .AND. dstype == 9)) THEN
            !               display ds if IHOW.NE.4 or IHOW.EQ.4 and dstype is msg.
            dsnt(line) = dsnck
            line = line + incr
            lincnt = lincnt + 1
            IF (incr == 1) icnt = icnt + 1
         END IF
      END IF
      IF (dsnck <= 0 .OR. lincnt >= 8) THEN

         IF (lincnt > 0) THEN
            !           there are data sets to display
            !           set window name
            wcnt = icnt / 8
            IF (mod(icnt, 8)/=0) wcnt = wcnt + 1
            CALL intchr(wcnt, i8, just, olen, wnam)
            CALL carvar(i8, wnam, i8, cwnam(1))
            wcnt = count / 8
            IF (mod(count, 8)/=0) wcnt = wcnt + 1
            CALL intchr(wcnt, i8, just, olen, wnam)
            CALL carvar(i8, wnam, i8, cwnam(2))
            cwnam(3) = Pthnam(1)
            CALL zwnsop(i3, cwnam)
            sgrp = 11 + Ihow
            CALL q1init(Messfl, Sclu, sgrp)

            !           loop through DSNT and fill in screen info. for each data set
            DO i = 1, lincnt
               !             is data set in buffer?
               inbuff = 0
               DO j = 1, Dsncnt
                  IF (dsnt(i) == Dsn(j)) inbuff = 1
               END DO
               IF (inbuff == 0) THEN
                  !               set select to no
                  CALL qstcob(i1, i, ino)
               ELSE
                  !               set select to yes
                  CALL qstcob(i1, i, iyes)
               END IF
               !             fill char string with descriptive info
               CALL scntxt(Messfl, Wdmsfl, dsnt(i), Ihow, obuff)
               pos = i + 8
               CALL qstctf(pos, l73, obuff)
            END DO

            !           blank out any unused rows on screen
            CALL zipc(l73, blnk, obuff)
            DO m = lincnt + 1, 8
               CALL qstcob(i1, m, ino)
               pos = m + 8
               CALL qstctf(pos, l73, obuff)
            END DO

            !           let user edit screen
            CALL q1edit(iret)

            IF (iret == 1) THEN
               !             user chose 'Accept'
               dsnck = dsnt(8)
               line = 1
               incr = 1
            ELSE IF (iret == 2) THEN
               !             user chose 'Prev'
               dsnck = dsnt(1)
               line = 8
               incr = -1
               icnt = icnt - lincnt
               IF (icnt == 0) THEN
                  !               go back to Browse selection screen
                  Goback = .TRUE.
               ELSE
                  !               not on first screen so can do previous data screen
                  prev = .TRUE.
               END IF
            ELSE IF (iret == -1) THEN
               !             user chose 'Oops'
               oops = .TRUE.
               dsnck = dsnt(1) - 1
               line = 1
               incr = 1
               icnt = icnt - lincnt
            END IF
            !         end if (lincnt .gt. 0)
         END IF
         IF (prev .OR. oops) GOTO 100

         IF (iret == 1 .AND. lincnt > 0) THEN
            !         process only if user wants to continue and data sets were displayed
            DO i = 1, lincnt
               CALL qgtcob(i1, i, yorn)
               indx = 0
               DO j = 1, Dsncnt
                  IF (dsnt(i) == Dsn(j)) indx = j
               END DO
               IF (yorn(1) == iyes(1)) THEN
                  IF (Dsncnt < Maxdsn) THEN
                     !               add site to list if not already included
                     IF (indx == 0) THEN
                        Dsncnt = Dsncnt + 1
                        Dsn(Dsncnt) = dsnt(i)
                     END IF
                  ELSE IF (indx == 0) THEN
                     !               dsn not already in buffer and max. no. already selected
                     toomny = toomny + 1
                  END IF
                  !             data set not to be added, delete if currently in buffer
               ELSE IF (indx/=0) THEN
                  DO k = indx, Dsncnt - 1
                     Dsn(k) = Dsn(k + 1)
                  END DO
                  Dsn(Dsncnt) = 0
                  Dsncnt = Dsncnt - 1
               END IF
            END DO

            IF (toomny > 0) THEN
               !           let user know that data sets weren't added
               maxlin = 10
               scinit = 1
               iwrt = 0
               IF (toomny == 1) THEN
                  !             just 1 site not added
                  inum = 1
                  ival(1) = Maxdsn
                  sgrp = 20
               ELSE
                  !             multiple sites not added
                  inum = 2
                  ival(1) = toomny
                  ival(2) = Maxdsn
                  sgrp = 21
               END IF
               !           disable Prev and Intrpt
               CALL zstcma(previd, i0)
               CALL zstcma(intrid, i0)
               !           set window pathname
               cwnam(1) = Pthnam(1)
               CALL zwnsop(i1, cwnam)
               CALL pmxtxi(Messfl, Sclu, sgrp, maxlin, scinit, iwrt, inum, ival)
               toomny = 0
               !           enable Prev and Intrpt
               CALL zstcma(previd, i1)
               CALL zstcma(intrid, i1)
            END IF
            !       end if (iret.eq.1 .and. lincnt.gt.0)
         END IF
         !     loop back if user wants to continue, and there might be more data sets
         IF (iret == 1 .AND. dsnck > 0) GOTO 100

         !     disable Prev and Intrpt
         CALL zstcma(previd, i0)
         CALL zstcma(intrid, i0)
         EXIT Loop_1_2
      END IF
   END DO Loop_1_2

END SUBROUTINE scanwd


SUBROUTINE scanbf(Messfl, Sclu, Wdmsfl, Ihow, Maxdsn, Pthnam, Dsn, Dsncnt, Goback)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Maxdsn
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Wdmsfl
   INTEGER :: Ihow
   CHARACTER(8), INTENT(IN), DIMENSION(1) :: Pthnam
   INTEGER, INTENT(INOUT), DIMENSION(Maxdsn) :: Dsn
   INTEGER, INTENT(INOUT) :: Dsncnt
   LOGICAL, INTENT(OUT) :: Goback
   !
   ! Local variable declarations
   !
   INTEGER :: adsn, i, i3, i8, icnt, iret, j, just, k, l1, l73, line, olen, pos, qflg, sgrp, wcnt
   CHARACTER(8), DIMENSION(3) :: cwnam
   INTEGER, DIMENSION(1) :: ino, iyes, yorn
   CHARACTER(1), DIMENSION(73) :: obuff
   CHARACTER(1), DIMENSION(8) :: wnam
   EXTERNAL carvar, intchr, q1edit, q1init, qgtcob, qstcob, qstctf, scntxt, zstcma, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine lists the data sets that have been selected
   !     and added to the buffer and lets the user drop 1 or more
   !     from the list.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMSFL - Fortran unit number of WDM file
   !     SCLU   - Cluster containing information for this routine
   !     IHOW   - flag for type of information to get
   !              1 - dsn, ds type, tstype, station name/ds description
   !              2 - dsn, ds type, tstype, location attributes
   !              3 - dsn, ds type, tstype, period of record, station ID
   !              4 - station name/ds descrip. for message data sets only
   !     PTHNAM - character string of path of options selected to get here
   !     MAXDSN - maximum number of dataset numbers allowed
   !     DSN    - array of dataset numbers
   !     DSNCNT - count of dataset numbers in DSN
   !     GOBACK - Boolean flag:  .TRUE. if user wants to go back to
   !              Browse selection screen

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   ino(1) = 1
   iyes(1) = 2
   l1 = 1
   l73 = 73
   i3 = 3
   i8 = 8
   Goback = .FALSE.

   !     begin loop to display stations selected
   qflg = 0
   icnt = 0
   !     turn on Prev and Intrpt
   CALL zstcma(4, 1)
   CALL zstcma(16, 1)
   just = 1
   !       this procedure uses negative DSN numbers as flag to drop
   !       stations from the list
   !       set window name
   100 wcnt = (icnt) / 8 + 1
   CALL intchr(wcnt, i8, just, olen, wnam)
   CALL carvar(i8, wnam, i8, cwnam(1))
   wcnt = (Dsncnt - 1) / 8 + 1
   CALL intchr(wcnt, i8, just, olen, wnam)
   CALL carvar(i8, wnam, i8, cwnam(2))
   cwnam(3) = Pthnam(1)
   CALL zwnsop(i3, cwnam)
   sgrp = 15 + Ihow
   CALL q1init(Messfl, Sclu, sgrp)
   line = 0
   Loop_1_1: DO
      !       fill in site names
      icnt = icnt + 1
      line = line + 1
      IF (Dsn(icnt) > 0) THEN
         CALL qstcob(l1, line, iyes)
      ELSE
         CALL qstcob(l1, line, ino)
      END IF
      !         get and set station name
      IF (Dsn(icnt)/=0) THEN
         adsn = abs(Dsn(icnt))
         CALL scntxt(Messfl, Wdmsfl, adsn, Ihow, obuff)
         pos = line + 8
         CALL qstctf(pos, l73, obuff)
      END IF
      IF (line >= 8 .OR. icnt >= Dsncnt) THEN
         !       let user edit screen
         CALL q1edit(iret)

         IF (iret == 1) THEN
            !         set y/n for keep
            j = icnt - line
            DO k = 1, line
               j = j + 1
               CALL qgtcob(l1, k, yorn)
               !             reverse sign of dsn value: if >0 and user spec'd. NO, make
               !             dsn negative; if <0 and user spec'd. YES, make positive
               IF ((yorn(1) == ino(1) .AND. Dsn(j) > 0) .OR. (yorn(1) == iyes(1) .AND. Dsn(j) < 0))&
                     THEN
                  Dsn(j) = -(Dsn(j))
               END IF
            END DO

            !         if no more sites, set QFLG to exit loop
            IF (icnt >= Dsncnt) qflg = 1

         ELSE IF (iret == -1) THEN
            !         oops, reset line pointer
            icnt = icnt - line
         ELSE IF (iret == 2) THEN
            !         previous
            icnt = icnt - 8 - line
            IF (icnt < 0) THEN
               qflg = 1
               Goback = .TRUE.
            ELSE
               qflg = 0
            END IF
         ELSE IF (iret == 7) THEN
            !         interupt
            qflg = 1
         END IF
         IF (qflg == 0) GOTO 100

         !     drop sites from buffer
         j = 0
         DO i = 1, Dsncnt
            IF (Dsn(i) > 0) THEN
               j = j + 1
               Dsn(j) = Dsn(i)
            END IF
         END DO
         !     zero any left over datasets in buffer
         IF (Dsncnt > j) THEN
            DO i = j + 1, Dsncnt
               Dsn(i) = 0
            END DO
         END IF
         Dsncnt = j

         !     disable Prev and Intrpt
         CALL zstcma(4, 0)
         CALL zstcma(16, 0)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE scanbf


SUBROUTINE scntxt(Messfl, Wdmsfl, Dsn, Ihow, Obuff)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER, INTENT(IN) :: Ihow
   CHARACTER(1), DIMENSION(73) :: Obuff
   !
   ! Local variable declarations
   !
   INTEGER :: blkpos, dstype, errcod, gpflg, id, idum1, just, len, olen, pos, retcod, space
   CHARACTER(1), SAVE :: blnk
   CHARACTER(1), DIMENSION(2, 9), SAVE :: ctype
   INTEGER, DIMENSION(6) :: edate, sdate
   INTEGER, SAVE :: l2, l20, l5, l73, l8
   INTEGER, EXTERNAL :: wdckdt
   EXTERNAL chrchr, datlst, intchr, scnfit, wtfndt, zipc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine retrieves attribute information from the specified
   !     WDM file and data set.  Attributes retrieved are based on the
   !     argument IHOW.  The retrieved information is placed in the
   !     character string OBUFF.  If the attribute can't be retrieved
   !     the characters "na" are used for not available.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITION + + +
   !     MESSFL - Fortran unit number for message file with awfeb clusters
   !     WDMSFL - Fortran unit number for users WDM file
   !     DSN    - data det number to use to get attribute values
   !     IHOW   - flag for type of information to get
   !              1 - data set(station) description, station name
   !              2 - data set(station) location attributes
   !              3 - data set(station) period of record
   !     OBUFF  - character string of the data set information

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA blnk/" "/, l2, l5, l8, l20, l73/2, 5, 8, 20, 73/
   DATA ctype/"T", "S", "T", "B", "S", "C", "P", "R", "V", "E", "R", "A", "S", "T", "A", "T", "M", &
         &"S"/

   !     + + + END SPECIFICATIONS + + +

   CALL zipc(l73, blnk, Obuff)
   pos = 1

   IF (Ihow/=4) THEN
      !       fill with data set number
      just = 0
      CALL intchr(Dsn, l5, just, olen, Obuff(1))

      !       fill with data set type
      dstype = wdckdt(Wdmsfl, Dsn)
      IF (dstype > 0 .AND. dstype <= 9) THEN
         CALL chrchr(l2, ctype(1, dstype), Obuff(8))
      ELSE
         Obuff(8) = "n"
         Obuff(9) = "a"
      END IF

      !       add time series type
      id = 1
      space = 4
      CALL scnfit(Messfl, Wdmsfl, Dsn, id, space, Obuff(14), retcod)

      pos = 21
   END IF

   IF (Ihow == 1 .OR. Ihow == 4) THEN
      !       station name
      id = 45
      space = 48
      CALL scnfit(Messfl, Wdmsfl, Dsn, id, space, Obuff(pos), retcod)
      IF (retcod/=0) THEN
         !         try station description
         id = 10
         space = 50
         CALL scnfit(Messfl, Wdmsfl, Dsn, id, space, Obuff(pos), retcod)
      END IF

   ELSE IF (Ihow == 2) THEN
      !       location descriptors
      !       latitude (real)
      id = 8
      space = 9
      CALL scnfit(Messfl, Wdmsfl, Dsn, id, space, Obuff(pos), retcod)
      IF (retcod/=0) THEN
         !         try latitude (integer)
         id = 54
         CALL scnfit(Messfl, Wdmsfl, Dsn, id, space, Obuff(pos), retcod)
      END IF
      pos = pos + space + 1

      !       longitude (real)
      id = 9
      space = 9
      CALL scnfit(Messfl, Wdmsfl, Dsn, id, space, Obuff(pos), retcod)
      IF (retcod/=0) THEN
         !         try longitude (integer)
         id = 55
         CALL scnfit(Messfl, Wdmsfl, Dsn, id, space, Obuff(pos), retcod)
      END IF
      pos = pos + space + 1

      !       elevation
      id = 7
      space = 9
      CALL scnfit(Messfl, Wdmsfl, Dsn, id, space, Obuff(pos), retcod)
      pos = pos + space + 3

      !       state code
      id = 41
      space = 3
      CALL scnfit(Messfl, Wdmsfl, Dsn, id, space, Obuff(pos), retcod)
      pos = pos + space + 2

      !       station id (integer)
      id = 51
      space = 8
      CALL scnfit(Messfl, Wdmsfl, Dsn, id, space, Obuff(pos), retcod)
      IF (retcod/=0) THEN
         !         try station id (character)
         id = 2
         space = 16
         CALL scnfit(Messfl, Wdmsfl, Dsn, id, space, Obuff(pos), retcod)
      END IF

   ELSE IF (Ihow == 3) THEN
      !       descriptors are period of record
      !       get start and end date
      gpflg = 0
      CALL wtfndt(Wdmsfl, Dsn, gpflg, idum1, sdate, edate, retcod)
      IF (retcod == 0) THEN
         CALL datlst(sdate, Obuff(pos), len, errcod)
         IF (len > 11) THEN
            !           blank out hours:minutes:seconds
            blkpos = pos + (len - 8)
            CALL zipc(l8, blnk, Obuff(blkpos))
         END IF
         !         put dash between dates
         pos = pos + 12
         Obuff(pos) = "-"
         pos = pos + 2
         CALL datlst(edate, Obuff(pos), len, errcod)
         IF (len > 11) THEN
            !           blank out hours:minutes:seconds
            blkpos = pos + (len - 8)
            CALL zipc(l8, blnk, Obuff(blkpos))
         END IF
         pos = pos + 13
      ELSE
         Obuff(26) = "n"
         Obuff(27) = "a"
         Obuff(33) = "-"
         Obuff(39) = "n"
         Obuff(40) = "a"
         pos = pos + 27
      END IF

      !       station id (integer)
      id = 51
      space = 8
      CALL scnfit(Messfl, Wdmsfl, Dsn, id, space, Obuff(pos), retcod)
      IF (retcod/=0) THEN
         !         try station id (character)
         id = 2
         space = 16
         CALL scnfit(Messfl, Wdmsfl, Dsn, id, space, Obuff(pos), retcod)
      END IF

   END IF

END SUBROUTINE scntxt


SUBROUTINE scnfit(Messfl, Wdmsfl, Dsn, Id, Space, Buff, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Space
   INTEGER :: Messfl
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   INTEGER :: Id
   CHARACTER(1), DIMENSION(Space) :: Buff
   INTEGER, INTENT(INOUT) :: Retcod
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: blnk
   CHARACTER(1), DIMENSION(80) :: btmp
   CHARACTER(1), DIMENSION(6) :: cdum
   INTEGER :: idum1, idum2, idum3, inum, just, len, middle, olen, slen, type
   REAL :: rnum
   EXTERNAL chrchr, decchr, intchr, wdbsgc, wdbsgi, wdbsgr, wdsagy, zipc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine retrieves the specified attribute for the
   !     specified data set and wdm file and puts the retrieved
   !     values in a character string.  If the value can't be
   !     retrieved, "na" is placed in the string.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of meesage file with awfeb cluster
   !     WDMSFL - Fortran unit number for users WDM file
   !     DSN    - data det number to use to get attribute values
   !     ID     - attribute id number
   !     SPACE  - character space available to place the value
   !     BUFF   - character string of the data-set information
   !     RETCOD - 0 - successfully filled string,
   !              not 0 - used "na", could not retrieve values

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   blnk = " "
   just = 0
   CALL zipc(Space, blnk, Buff)

   !     find type and length for given attribute id
   CALL wdsagy(Messfl, Id, cdum, idum1, type, len, idum2, idum3)

   IF (type == 1) THEN
      !       integer
      CALL wdbsgi(Wdmsfl, Dsn, Id, len, inum, Retcod)
      IF (Retcod == 0) THEN
         CALL intchr(inum, Space, just, olen, Buff)
      ELSE
         Buff(Space - 1) = "n"
         Buff(Space) = "a"
      END IF

   ELSE IF (type == 2) THEN
      !       real
      CALL wdbsgr(Wdmsfl, Dsn, Id, len, rnum, Retcod)
      IF (Retcod == 0) THEN
         CALL decchr(rnum, Space, just, olen, Buff)
      ELSE
         Buff(Space - 1) = "n"
         Buff(Space) = "a"
      END IF

   ELSE IF (type == 3) THEN
      !       character
      CALL wdbsgc(Wdmsfl, Dsn, Id, len, btmp, Retcod)
      IF (Retcod == 0) THEN
         slen = Space
         IF (len < Space) THEN
            slen = len
         ELSE
            slen = Space
         END IF
         CALL chrchr(slen, btmp, Buff)
      ELSE
         middle = Space / 2
         Buff(middle) = "n"
         Buff(middle + 1) = "a"
      END IF

   ELSE
      !       didn't recognize type
      Retcod = -1
      Buff(Space - 1) = "n"
      Buff(Space) = "a"
   END IF

END SUBROUTINE scnfit


SUBROUTINE wavrsn
   IMPLICIT NONE(TYPE, EXTERNAL)

   !     + + + PURPOSE + + +
   !     Dummy routine to include unix what version information for the
   !     waide library.

   !     + + + LOCAL VARIABLES + + +
   CHARACTER(LEN=64) :: versn

   !     + + + END SPECIFICATIONS + + +

   INCLUDE 'FVERSN.INC'

END SUBROUTINE wavrsn

!

SUBROUTINE sspeci(Messfl, Pthnam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXCLS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   CHARACTER(8), INTENT(IN), DIMENSION(1) :: Pthnam
   !
   ! Local variable declarations
   !
   INTEGER :: act, clid, cnum, dropfg, i, i0, i1, i3, i8, id, iret, maxlin, nclass, oplen, ops, &
         & resp, resp2, retflg, sclu, sgrp, tlen, tmpcnt
   CHARACTER(1) :: blnk
   INTEGER, DIMENSION(3) :: clen, mnsel, opval
   CHARACTER(8) :: cons, loc, scen
   CHARACTER(1), DIMENSION(24) :: ctxt
   INTEGER, DIMENSION(6, 3, MXCLAS) :: cval
   INTEGER, DIMENSION(1) :: inum
   INTEGER, DIMENSION(3, MXCLAS) :: ival
   REAL, DIMENSION(1, MXCLAS) :: rval
   CHARACTER(1), DIMENSION(80, MXCLAS) :: tbuff
   EXTERNAL carvar, cladd, clalls, clcnt, cldel, clfdsn, clget, clput, clsdsn, cvarar, pmxtxi, &
         & prntxt, q1edit, q1init, qgetct, qgetop, qrescx, qsetct, qsetop, sgscbf, tsespc, &
         & zgtret, zipc, zipi, zstcma, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     specify scenario/reach pairs for analysis

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     PTHNAM - path of options chosen to get here

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   sclu = 63
   i1 = 1
   i3 = 3
   i0 = 0
   i8 = 8
   blnk = " "

   !     make previous available
   i = 4
   CALL zstcma(i, i1)
   !     set window names
   CALL zwnsop(i1, Pthnam)
   Loop_1_2: DO

      !       assume wont need to return to this screen
      retflg = 0
      !       get number of classes
      CALL clcnt(nclass)
      !       clear screen buffer arrays
      CALL zipi(18 * nclass, i0, cval)
      CALL zipc(80 * nclass, blnk, tbuff)
      DO i = 1, nclass
         !         fill in screen for each class
         CALL clget(i, scen, loc, cons, act)
         cval(1, 1, i) = 1
         cval(2, 1, i) = 1
         cval(3, 1, i) = act + 1
         rval(1, i) = 0
         ival(1, i) = 0
         ival(2, i) = 0
         ival(3, i) = 0
         !         for blank scen, loc, or cons put 'all' in screen
         IF (scen == "        ") scen = "<all>   "
         IF (loc == "        ") loc = "<all>   "
         IF (cons == "        ") cons = "<all>   "
         CALL cvarar(i8, scen, i8, tbuff(16, i))
         CALL cvarar(i8, loc, i8, tbuff(24, i))
         CALL cvarar(i8, cons, i8, tbuff(32, i))
         !         recalc specs for class
         CALL clfdsn(i)
         !         dataset and location counts
         CALL clsdsn(i, ival(1, i), ival(2, i), ival(3, i))
      END DO
      cnum = 6
      sgrp = 2
      CALL qrescx(Messfl, sclu, sgrp, i3, i1, cnum, nclass, i1, ival, rval, cval, tbuff)
      !       how did user exit
      CALL zgtret(iret)
      IF (iret == 1) THEN
         !         with accept
         clid = nclass
         i = 1
         Loop_2_1: DO
            dropfg = 0
            !           check each class for action desired, active/inactive
            CALL clget(i, scen, loc, cons, act)
            IF (cval(1, 1, i) == 2) THEN
               !             browse through this class
               retflg = 1
               !             set specs
               CALL tsespc(scen, loc, cons)
               CALL sgscbf(Messfl, sclu, i, Pthnam)
               i = i + 1
            ELSE IF (cval(1, 1, i) == 3) THEN
               !             modify this class
               retflg = 1
               sgrp = 23
               CALL q1init(Messfl, sclu, sgrp)
               ops = 3
               oplen = 3
               mnsel(1) = 1
               mnsel(2) = 1
               mnsel(3) = 1
               tlen = 24
               blnk = " "
               clen(1) = 8
               clen(2) = 8
               clen(3) = 8
               CALL zipc(tlen, blnk, ctxt)
               !             set initial values on screen
               IF (scen == "        ") THEN
                  !               scenario set to all
                  opval(1) = 1
               ELSE
                  !               scenario specified, put in screen
                  opval(1) = 2
                  CALL cvarar(clen(1), scen, clen(1), ctxt(1))
               END IF
               IF (loc == "        ") THEN
                  !               location set to all
                  opval(2) = 1
               ELSE
                  !               location specified, put in screen
                  opval(2) = 2
                  CALL cvarar(clen(1), loc, clen(1), ctxt(9))
               END IF
               IF (cons == "        ") THEN
                  !               constituent set to all
                  opval(3) = 1
               ELSE
                  !               constituent specified, put in screen
                  opval(3) = 2
                  CALL cvarar(clen(1), cons, clen(1), ctxt(17))
               END IF
               !             set option fields for specifying loc, scen, or const
               CALL qsetop(ops, oplen, mnsel, mnsel, opval)
               !             set values of scen, loc, and constit for editing
               cnum = 3
               CALL qsetct(cnum, clen, tlen, ctxt)
               !             edit scen, loc, or constit value
               CALL q1edit(resp)
               IF (resp == 1) THEN
                  !               user wants to continue
                  !               read options selected
                  CALL qgetop(oplen, opval)
                  !               read scen, loc, constit char string
                  CALL qgetct(cnum, clen, tlen, ctxt)
                  IF (opval(1) == 1) THEN
                     !                 user wants all scenarios
                     scen = "        "
                  ELSE IF (opval(1) == 2) THEN
                     !                 user is specifying scenario
                     CALL carvar(clen(1), ctxt(1), clen(1), scen)
                  END IF
                  IF (opval(2) == 1) THEN
                     !                 user wants all locations
                     loc = "        "
                  ELSE IF (opval(2) == 2) THEN
                     !                 user is specifying location
                     CALL carvar(clen(1), ctxt(9), clen(1), loc)
                  END IF
                  IF (opval(3) == 1) THEN
                     !                 user wants all constituents
                     cons = "        "
                  ELSE IF (opval(3) == 2) THEN
                     !                 user is specifying constituent
                     CALL carvar(clen(1), ctxt(17), clen(1), cons)
                  END IF
               END IF
               i = i + 1
            ELSE IF (cval(1, 1, i) == 4) THEN
               !             drop this class
               dropfg = 1
               !             get number of classes
               CALL clcnt(tmpcnt)
               IF (tmpcnt == 1) THEN
                  !               no way, you cant delete the only class
                  sgrp = 40
                  CALL prntxt(Messfl, sclu, sgrp)
                  i = i + 1
               ELSE
                  !               give warning
                  sgrp = 41
                  maxlin = 4
                  inum(1) = i
                  CALL pmxtxi(Messfl, sclu, sgrp, maxlin, i1, i0, i1, inum)
                  !               get user exit command value
                  CALL zgtret(resp2)
                  IF (resp2 == 1) THEN
                     !                 go ahead
                     CALL cldel(i)
                     IF (nclass >= i) THEN
                        !                   there are more lines to follow, move actions up
                        DO id = i, nclass
                           cval(1, 1, id) = cval(1, 1, id + 1)
                        END DO
                     END IF
                     nclass = nclass - 1
                  ELSE
                     !                 dont drop
                     i = i + 1
                  END IF
                  retflg = 1
               END IF
            ELSE IF (cval(1, 1, i) == 5) THEN
               !             want to copy this class
               retflg = 1
               CALL cladd(i, clid)
               IF (clid == 0) THEN
                  !               no room for a new class, tell user
                  sgrp = 42
                  inum(1) = MXCLAS
                  CALL pmxtxi(Messfl, sclu, sgrp, i8, i1, i0, i1, inum)
               END IF
               i = i + 1
            ELSE IF (cval(1, 1, i) == 6) THEN
               !             want to select all data sets in this class
               retflg = 1
               CALL tsespc(scen, loc, cons)
               CALL clalls(Messfl, sclu, i, i1)
               i = i + 1
            ELSE IF (cval(1, 1, i) == 7) THEN
               !             want to unselect all data sets in this class
               retflg = 1
               CALL tsespc(scen, loc, cons)
               CALL clalls(Messfl, sclu, i, i0)
               i = i + 1
            ELSE IF (cval(1, 1, i) == 8) THEN
               !             want this class to be active, set it that way
               act = 1
               retflg = 1
               i = i + 1
            ELSE IF (cval(1, 1, i) == 9) THEN
               !             want this class to be inactive, set it that way
               act = 0
               retflg = 1
               i = i + 1
            ELSE
               !             no action desired
               i = i + 1
            END IF
            !             unless user wants to delete this class,
            !             put class specs back to common
            IF (dropfg == 0) CALL clput(i - 1, scen, loc, cons, act)
            IF (i > nclass) THEN
               nclass = clid
               EXIT Loop_2_1
            END IF
         END DO Loop_2_1
      END IF
      IF (iret/=1 .OR. retflg/=1) THEN

         !     make previous unavailable
         i = 4
         CALL zstcma(i, i0)
         EXIT Loop_1_2
      END IF
   END DO Loop_1_2

END SUBROUTINE sspeci


SUBROUTINE sgscbf(Messfl, Sclu, Clid, Pthnam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXTS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Clid
   CHARACTER(8), INTENT(IN), DIMENSION(1) :: Pthnam
   !
   ! Local variable declarations
   !
   CHARACTER(8), DIMENSION(3) :: cwnam
   INTEGER :: i0, i3, i8, icnt, iret, itmp, j, just, k, l1, l72, lcnt, line, olen, pos, qflg, &
         & sgrp, tdsn, wcnt
   INTEGER, DIMENSION(1) :: ino, iys, yorn
   INTEGER, DIMENSION(MXTS) :: ldsn
   CHARACTER(1), DIMENSION(80) :: obuff
   CHARACTER(1), DIMENSION(8) :: wnam
   EXTERNAL carvar, clgdsn, intchr, prntxt, q1edit, q1init, qgtcob, qstcob, qstctf, sgntxt, &
         & tsdsac, tsdsas, zstcma, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     **** cousin to SCANBF in WAIDE ****
   !     This routine lists all possible data sets and lets user
   !     select ones for analysis (browse)

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     SCLU   - Cluster containing screen specs
   !     CLID   - class id
   !     PTHNAM - path chosen to get here

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   iys(1) = 2
   ino(1) = 1
   l1 = 1
   l72 = 72
   i0 = 0
   i3 = 3
   i8 = 8
   !     build buffer of possible datasets
   CALL clgdsn(Clid, MXTS, i0, lcnt, ldsn)

   IF (lcnt == 0) THEN
      !       nothing meets spec
      sgrp = 13
      CALL prntxt(Messfl, Sclu, sgrp)
   ELSE
      !       begin loop to display stations selected
      qflg = 0
      icnt = 0
      !       turn on intrpt
      CALL zstcma(16, 1)
      just = 1
      !         this procedure uses negative DSN numbers as flag to drop
      !         stations from the list
      !         set window name
      50 cwnam(1) = Pthnam(1)
      wcnt = (icnt) / 8 + 1
      CALL intchr(wcnt, i8, just, olen, wnam)
      CALL carvar(i8, wnam, i8, cwnam(2))
      wcnt = (lcnt - 1) / 8 + 1
      CALL intchr(wcnt, i8, just, olen, wnam)
      CALL carvar(i8, wnam, i8, cwnam(3))
      CALL zwnsop(i3, cwnam)
      sgrp = 12
      CALL q1init(Messfl, Sclu, sgrp)
      line = 0
      Loop_1_2: DO
         !         fill in site names
         icnt = icnt + 1
         line = line + 1
         CALL tsdsac(ldsn(icnt), itmp)
         IF (itmp >= 1) THEN
            CALL qstcob(l1, line, iys)
         ELSE
            CALL qstcob(l1, line, ino)
         END IF
         !           get and set station name
         tdsn = abs(ldsn(icnt))
         CALL sgntxt(tdsn, obuff)
         pos = line + 8
         CALL qstctf(pos, l72, obuff)
         IF (line >= 8 .OR. icnt >= lcnt) THEN
            !         let user edit screen
            CALL q1edit(iret)

            IF (iret == -1) THEN
               !           oops, reset line pointer
               icnt = icnt - line
            ELSE
               !           not oops
               !           set y/n for keep
               j = icnt - line
               k = 0
               Loop_2_1: DO
                  j = j + 1
                  k = k + 1
                  CALL qgtcob(l1, k, yorn)
                  IF (yorn(1) == ino(1)) THEN
                     !               not active
                     CALL tsdsas(ldsn(j), i0)
                  ELSE
                     !               active
                     CALL tsdsas(ldsn(j), l1)
                  END IF
                  IF (k >= line) THEN

                     IF (iret == 2) THEN
                        !             previous
                        icnt = icnt - 8 - line
                        IF (icnt < 0) THEN
                           qflg = 1
                        ELSE
                           qflg = 0
                        END IF
                     END IF

                     !             interupt
                     IF (iret == 7) qflg = 1

                     !             no more sites, end of list
                     IF (iret == 1 .AND. icnt >= lcnt) qflg = 1
                     EXIT Loop_2_1
                  END IF
               END DO Loop_2_1
            END IF
            IF (qflg/=0) EXIT Loop_1_2
            GOTO 50
         END IF
      END DO Loop_1_2
   END IF

   !     disable intrpt
   CALL zstcma(16, 0)

END SUBROUTINE sgscbf


SUBROUTINE clalls(Messfl, Sclu, Clid, Seluns)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXTS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Clid
   INTEGER :: Seluns
   !
   ! Local variable declarations
   !
   INTEGER :: i0, j, lcnt, sgrp
   INTEGER, DIMENSION(MXTS) :: ldsn
   EXTERNAL clgdsn, prntxt, tsdsas
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     select/unselect all data sets in a class

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     SCLU   - Cluster containing screen specs
   !     CLID   - class id
   !     SELUNS - select(1) or unselect(0)

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   !     build buffer of possible datasets
   CALL clgdsn(Clid, MXTS, i0, lcnt, ldsn)

   IF (lcnt/=0) THEN
      !       add data sets to buffer or remove them
      DO j = 1, lcnt
         CALL tsdsas(ldsn(j), Seluns)
      END DO
      !       nothing meets spec
   ELSE IF (Seluns == 1) THEN
      !         message for select
      sgrp = 14
      CALL prntxt(Messfl, Sclu, sgrp)
   ELSE IF (Seluns == 0) THEN
      !         message for unselect
      sgrp = 15
      CALL prntxt(Messfl, Sclu, sgrp)
   END IF

END SUBROUTINE clalls


SUBROUTINE sgntxt(Dsnid, Obuff)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Dsnid
   CHARACTER(1), DIMENSION(72) :: Obuff
   !
   ! Local variable declarations
   !
   CHARACTER(1), SAVE :: blnk
   CHARACTER(12) :: ctmp
   INTEGER :: dsn, grpsiz, i, i0, i4, olen, ts, tu
   INTEGER, DIMENSION(6) :: edate, sdate
   INTEGER, SAVE :: just, l5, l72
   CHARACTER(8) :: lconnm, lrchnm, lscenm
   CHARACTER(4) :: wdid
   EXTERNAL cvarar, intchr, tsdspc, wid2ua, zipc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     **** Cousin to SCNTXT ****
   !     This routine retrieves attribute information from the specified
   !     data set. The retrieved information is placed in the
   !     character string OBUFF.  If the attribute can't be retrieved
   !     the characters "        " are used for not available.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITION + + +
   !     DSNID  - data det number (or dsn) to use to get attribute values
   !     OBUFF  - character string of the data set information

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA blnk/" "/, just, l5, l72/0, 5, 72/

   !     + + + END SPECIFICATIONS + + +

   CALL zipc(l72, blnk, Obuff)

   i0 = 0
   !     convert id to data set number and wdid
   CALL wid2ua(i0, Dsnid, i, dsn, wdid)

   !     fill with wdm file id
   i4 = 4
   CALL cvarar(i4, wdid, l72, Obuff(4))

   !     fill with data set number
   CALL intchr(dsn, l5, just, olen, Obuff(9))

   !     other info
   CALL tsdspc(Dsnid, lscenm, lrchnm, lconnm, tu, ts, sdate, edate, grpsiz)

   READ(lscenm, 99001)(Obuff(i), i = 16, 23)
   READ(lrchnm, 99001)(Obuff(i), i = 26, 33)
   READ(lconnm, 99001)(Obuff(i), i = 36, 43)
   WRITE(ctmp, 99002)(sdate(i), i = 1, 3)
   READ(ctmp, 99001)(Obuff(i), i = 46, 57)
   WRITE(ctmp, 99002)(edate(i), i = 1, 3)
   READ(ctmp, 99001)(Obuff(i), i = 58, 69)

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(12A1)

   !     + + + OUTPUT FORMATS + + +
   99002 FORMAT(i4, 2I3)

END SUBROUTINE sgntxt

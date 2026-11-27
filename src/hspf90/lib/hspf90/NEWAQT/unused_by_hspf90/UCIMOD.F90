!

SUBROUTINE ucimod(Messfl, Hspmfl, Pthnam, Dpraqf, Emfg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Hspmfl
   CHARACTER(8), INTENT(IN), DIMENSION(1) :: Pthnam
   INTEGER, INTENT(IN) :: Dpraqf
   INTEGER, INTENT(INOUT) :: Emfg
   !
   ! Local variable declarations
   !
   INTEGER :: blkcod, i, i1, iop, j, lpth, operno, sclu, sgrp
   INTEGER, DIMENSION(1) :: unit
   CHARACTER(48) :: wndnam
   INTEGER, EXTERNAL :: zlntxt
   EXTERNAL qresp, umblck, umform, umftab, umglob, ummltb, umoper, umopns, umspec, zstcma, zwnset, &
         & zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Modify any UCI file parameters.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     HSPMFL - Fortran unit number for HSPF message file
   !     DPRAQF - Subjective value for deep aquifer recharge
   !     PTHNAM - character string of path of options selected to get here
   !     EMFG   - english/metric units flag (1-english,2-metric)

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   sclu = 53

   i1 = 1
   !     set prefix to window names
   CALL zwnsop(i1, Pthnam(1))
   !     length of path name
   lpth = zlntxt(Pthnam(1))

   !       do main UCI modify menu
   100 sgrp = 1
   IF (lpth > 0) THEN
      !         path name available
      wndnam = "UCI (" // Pthnam(1)(1:lpth) // "U)"
   ELSE
      !         no pathname
      wndnam = "UCI (U)"
   END IF
   CALL zwnset(wndnam)
   CALL qresp(Messfl, sclu, sgrp, iop)
   operno = iop - 6

   !       allow 'Prev' command
   i = 4
   j = 1
   CALL zstcma(i, j)

   !       process block selected to modify
   SELECT CASE (iop)
   CASE (1)
   CASE (2)

      !         operation sequence block
      CALL umopns(Messfl, sclu, Pthnam(1))
      GOTO 200
   CASE (3)

      !         ftables block
      CALL umftab(Messfl, sclu, Pthnam(1))
      GOTO 200
   CASE (4)

      !         special actions block
      CALL umspec(Messfl, sclu, Pthnam(1))
      GOTO 200
   CASE (5)

      !         files block
      blkcod = 6
      CALL umblck(Messfl, sclu, blkcod, Pthnam(1))
      GOTO 200
   CASE (6)

      !         categories block
      blkcod = 8
      CALL umblck(Messfl, sclu, blkcod, Pthnam(1))
      GOTO 200
   CASE (7)

      !         operation type block
      CALL umoper(Messfl, sclu, Pthnam(1), Emfg, operno, Dpraqf)
      GOTO 200
   CASE (8)
      CALL umoper(Messfl, sclu, Pthnam(1), Emfg, operno, Dpraqf)
      GOTO 200
   CASE (9)
      CALL umoper(Messfl, sclu, Pthnam(1), Emfg, operno, Dpraqf)
      GOTO 200
   CASE (10)
      CALL umoper(Messfl, sclu, Pthnam(1), Emfg, operno, Dpraqf)
      GOTO 200
   CASE (11)
      CALL umoper(Messfl, sclu, Pthnam(1), Emfg, operno, Dpraqf)
      GOTO 200
   CASE (12)
      CALL umoper(Messfl, sclu, Pthnam(1), Emfg, operno, Dpraqf)
      GOTO 200
   CASE (13)
      CALL umoper(Messfl, sclu, Pthnam(1), Emfg, operno, Dpraqf)
      GOTO 200
   CASE (14)
      CALL umoper(Messfl, sclu, Pthnam(1), Emfg, operno, Dpraqf)
      GOTO 200
   CASE (15)
      CALL umoper(Messfl, sclu, Pthnam(1), Emfg, operno, Dpraqf)
      GOTO 200
   CASE (16)

      !         external sources block
      blkcod = 1
      CALL umblck(Messfl, sclu, blkcod, Pthnam(1))
      GOTO 200
   CASE (17)

      !         formats block
      CALL umform(Messfl, sclu, Pthnam(1))
      GOTO 200
   CASE (18)

      !         network block
      blkcod = 2
      CALL umblck(Messfl, sclu, blkcod, Pthnam(1))
      GOTO 200
   CASE (19)

      !         external targets block
      blkcod = 3
      CALL umblck(Messfl, sclu, blkcod, Pthnam(1))
      GOTO 200
   CASE (20)

      !         schematic block
      blkcod = 4
      CALL umblck(Messfl, sclu, blkcod, Pthnam(1))
      GOTO 200
   CASE (21)

      !         mass-link block
      CALL ummltb(Messfl, sclu, Pthnam(1))
      GOTO 200
   CASE (22)

      !         monthdata block
      blkcod = 9
      CALL umblck(Messfl, sclu, blkcod, Pthnam(1))
      GOTO 200
   CASE (23)

      !         pathnames block
      blkcod = 10
      CALL umblck(Messfl, sclu, blkcod, Pthnam(1))
      GOTO 200
   CASE (24)

      !         all done
      iop = 0
      GOTO 200
   END SELECT

   !         global block
   unit(1) = Emfg
   CALL umglob(Messfl, sclu, Pthnam(1), unit(1))
   Emfg = unit(1)

   !     turn off 'Prev' command
   200 i = 4
   j = 0
   CALL zstcma(i, j)

   IF (iop > 0) GOTO 100

END SUBROUTINE ucimod


SUBROUTINE umglob(Messfl, Sclu, Pthnam, Emfg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(8), DIMENSION(1) :: Pthnam
   INTEGER, DIMENSION(1) :: Emfg
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(5) :: dumend, dumstr, endat, start
   INTEGER :: ecount, i0, i1, i5, ibas, ilen, inum, iret, lpth, runmin, sgrp
   INTEGER, DIMENSION(1) :: outlvl, resfg, runfg, spout
   CHARACTER(80) :: rninfo
   INTEGER, DIMENSION(10) :: sedat
   CHARACTER(78), DIMENSION(1) :: ucinfo
   CHARACTER(48) :: wndnam
   INTEGER, EXTERNAL :: zlntxt
   EXTERNAL copyi, globlk, putglo, q1edit, q1init, qgetib, qgtctf, qsetib, qstctf, zwnset, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Modify Global block parameters.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     PTHNAM - character string of path of options selected to get here
   !     EMFG   - english/metric units flag (1-english,2-metric)

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i5 = 5
   !     set prefix to window names
   CALL zwnsop(i1, Pthnam(1))
   !     length of path name
   lpth = zlntxt(Pthnam(1))

   sgrp = 10
   IF (lpth > 0) THEN
      !       path name available
      wndnam = "Global (" // Pthnam(1)(1:lpth) // "UGl)"
   ELSE
      !       no pathname
      wndnam = "Global (UGl)"
   END IF
   CALL zwnset(wndnam)
   CALL q1init(Messfl, Sclu, sgrp)
   !     get info from global block
   ecount = 0
   CALL globlk(i0, Messfl, ecount, sedat, dumstr, dumend, runmin, outlvl(1), spout(1), resfg(1), &
         & runfg(1), Emfg(1), rninfo)
   !     put run info into c*78
   ucinfo(1) = rninfo
   CALL copyi(i5, sedat(1), start)
   CALL copyi(i5, sedat(6), endat)
   !     set uciinfo
   ibas = 1
   ilen = 78
   CALL qstctf(ibas, ilen, ucinfo)
   !     start date
   inum = 5
   CALL qsetib(inum, ibas, start)
   !     end date
   ibas = 6
   CALL qsetib(inum, ibas, endat)
   !     run interp output level
   inum = 1
   ibas = 11
   CALL qsetib(inum, ibas, outlvl)
   !     special actions output level
   ibas = 12
   CALL qsetib(inum, ibas, spout)
   !     resume flag
   ibas = 13
   CALL qsetib(inum, ibas, resfg)
   !     run flag
   ibas = 14
   CALL qsetib(inum, ibas, runfg)
   !     english/metric units flag
   ibas = 15
   CALL qsetib(inum, ibas, Emfg)
   !     edit
   CALL q1edit(iret)
   IF (iret == 1) THEN
      !       retrieve parms
      !       get uciinfo
      ibas = 1
      ilen = 78
      CALL qgtctf(ibas, ilen, ucinfo)
      !       start date
      inum = 5
      CALL qgetib(inum, ibas, start)
      !       end date
      ibas = 6
      CALL qgetib(inum, ibas, endat)
      !       run interp output level
      inum = 1
      ibas = 11
      CALL qgetib(inum, ibas, outlvl)
      !       special actions output level
      ibas = 12
      CALL qgetib(inum, ibas, spout)
      !       resume flag
      ibas = 13
      CALL qgetib(inum, ibas, resfg)
      !       run flag
      ibas = 14
      CALL qgetib(inum, ibas, runfg)
      !       english/metric units flag
      ibas = 15
      CALL qgetib(inum, ibas, Emfg)
      !       put global block parameters to in memory uci file
      rninfo = ucinfo(1)
      CALL putglo(start, endat, outlvl(1), spout(1), resfg(1), runfg(1), Emfg(1), rninfo)
   END IF

END SUBROUTINE umglob


SUBROUTINE umopns(Messfl, Sclu, Pthnam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(8), DIMENSION(1) :: Pthnam
   !
   ! Local variable declarations
   !
   INTEGER :: back, brow, contfg, erec, i, i0, i1, i78, iret, key, lpth, nrow, oplen, ops, rptflg, &
         & sgrp, srec, tmpkey, totrow
   INTEGER, DIMENSION(1, 200) :: cval
   INTEGER, DIMENSION(2) :: hrmin, opval
   INTEGER, DIMENSION(1) :: mnsel, mxsel
   CHARACTER(78) :: tbuf78
   CHARACTER(1), DIMENSION(78, 1) :: tbuff
   CHARACTER(80) :: tmpbf, ucibf
   CHARACTER(48) :: wndnam
   INTEGER, EXTERNAL :: zlntxt
   EXTERNAL carvar, comuci, cvarar, deluci, getse, getuci, prntxt, putuci, q1edit, q1init, q2edit, &
         & q2gtco, q2init, qgeti, qgetop, qgtbfb, qseti, qsetop, qstbfb, repuci, zwnset, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Modify Operation Sequence block parameters.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     PTHNAM - character string of path of options selected to get here

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i78 = 78
   !     set prefix to window names
   CALL zwnsop(i1, Pthnam(1))
   !     length of path name
   lpth = zlntxt(Pthnam(1))

   IF (lpth > 0) THEN
      !       path name available
      wndnam = "Operations Sequence (" // Pthnam(1)(1:lpth) // "UO)"
   ELSE
      !       no pathname
      wndnam = "Operations Sequence (UO)"
   END IF

   100 i = 3
   CALL getse(i, i1, srec, erec)
   IF (srec/=0) THEN
      !         this block exists to modify
      key = srec
      CALL getuci(i0, key, ucibf)
      !         get from this line ingrp time step
      READ(ucibf, 99001) hrmin(1), hrmin(2)

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(30X, i2, 1X, i2)
      !         first screen for ingrp time step
      back = 0
      sgrp = 22
      CALL zwnset(wndnam)
      CALL q1init(Messfl, Sclu, sgrp)
      ops = 1
      oplen = 2
      mnsel(1) = 0
      mxsel(1) = 2
      opval(1) = 0
      opval(2) = 0
      IF (hrmin(1)/=0) THEN
         !           set the hours option to 'on'
         opval(1) = 1
      ELSE IF (hrmin(2)/=0) THEN
         !           set the minutes option to 'on'
         opval(1) = 2
      END IF
      !         set option fields for specifying hours or minutes
      CALL qsetop(ops, oplen, mxsel, mnsel, opval)
      !         set values of hours and minutes for editing
      CALL qseti(oplen, hrmin)
      !         edit either hour or minute value
      CALL q1edit(iret)
      IF (iret == 2 .OR. iret == 7) THEN
         !           previous or interrupt out
         contfg = 0
      ELSE IF (iret == 1) THEN
         !           user wants to continue
         contfg = 1
         !           read whether user is specifying hours or minutes
         CALL qgetop(oplen, opval)
         !           read hour or minute value
         CALL qgeti(oplen, hrmin)
         IF (opval(1) == 1) THEN
            !             user is specifying hours, so minutes must be zero
            hrmin(2) = 0
         ELSE IF (opval(1) == 2 .OR. opval(2) == 1) THEN
            !             user is specifying mins, so hours must be zero
            hrmin(1) = 0
         END IF
         ucibf = " "
         WRITE(ucibf, 99002) hrmin(1), hrmin(2)

         !     + + + OUTPUT FORMATS + + +
         99002 FORMAT(4X, "INGRP              INDELT ", i2, ":", i2)
         CALL repuci(key, ucibf)
      END IF

      !         second screen for operations sequence on/off
      150 IF (contfg == 1) THEN
         sgrp = 21
         CALL zwnset(wndnam)
         !             initialize screen
         CALL q2init(Messfl, Sclu, sgrp)
         key = srec
         CALL getuci(i0, key, ucibf)
         brow = 0
         nrow = 1
         Loop_1_2: DO
            !               fill in screen with records from in-memory uci
            CALL getuci(i0, key, ucibf)
            brow = brow + 1
            tbuf78 = "NO " // ucibf
            CALL cvarar(i78, tbuf78, i78, tbuff(1, 1))
            !               put this record on the screen
            CALL qstbfb(i78, nrow, brow, tbuff)
            tmpkey = key
            !               look ahead two records for end of block
            CALL getuci(i0, tmpkey, tmpbf)
            CALL getuci(i0, tmpkey, tmpbf)
            IF (tmpkey == erec) THEN
               !             let user edit screen
               CALL q2edit(brow, iret)
               rptflg = 0
               totrow = brow
               IF (iret == 1) THEN
                  !               user wants to continue
                  !               get records from screen
                  key = srec
                  CALL getuci(i0, key, ucibf)
                  brow = 0
                  nrow = 1
                  Loop_2_1: DO
                     brow = brow + 1
                     CALL getuci(i0, key, ucibf)
                     !                 get this record from the screen
                     CALL qgtbfb(i78, nrow, brow, tbuff)
                     CALL carvar(i78, tbuff(1, 1), i78, tbuf78)
                     ucibf = tbuf78(4:78) // "     "
                     !                 put this record back to in-memory uci
                     CALL repuci(key, ucibf)
                     !                 see if we want to copy or delete it
                     CALL q2gtco(i1, brow, cval)
                     IF (cval(1, brow) == 2) THEN
                        !                   user wants to drop this line
                        rptflg = 1
                        IF (totrow > 1) THEN
                           !                     okay to delete a line
                           CALL deluci(key)
                           totrow = totrow - 1
                        ELSE
                           !                     this is only row left, can't delete it
                           sgrp = 23
                           CALL zwnset(wndnam)
                           CALL prntxt(Messfl, Sclu, sgrp)
                        END IF
                     ELSE IF (cval(1, brow) == 3) THEN
                        !                   user wants to copy this line
                        rptflg = 1
                        CALL putuci(ucibf, i1, key)
                        CALL getuci(i0, key, ucibf)
                        totrow = totrow + 1
                     ELSE IF (cval(1, brow) == 4) THEN
                        !                   user wants to comment out this line
                        IF (totrow > 1) THEN
                           !                     okay to comment a line
                           CALL comuci(key, ucibf)
                           CALL repuci(key, ucibf)
                        END IF
                     END IF
                     !                 look ahead two records for end of block
                     tmpkey = key
                     CALL getuci(i0, tmpkey, tmpbf)
                     CALL getuci(i0, tmpkey, tmpbf)
                     IF (tmpkey == erec) EXIT Loop_2_1
                  END DO Loop_2_1
               ELSE
                  !               user wants interrupt or previous
                  back = 1
               END IF
               EXIT Loop_1_2
            END IF
         END DO Loop_1_2
      END IF
      IF (rptflg == 1) GOTO 150
   ELSE
      !         no operation sequence block to modify
      sgrp = 20
      IF (lpth > 0) THEN
         !           path name available
         wndnam = "Operations Sequence (" // Pthnam(1)(1:lpth) // "UO) Problem"
      ELSE
         !           no pathname
         wndnam = "Operations Sequence (UO) Problem"
      END IF
      CALL zwnset(wndnam)
      CALL prntxt(Messfl, Sclu, sgrp)
   END IF
   IF (back == 1) GOTO 100

END SUBROUTINE umopns


SUBROUTINE umoper(Messfl, Sclu, Pthnam, Emfg, Operno, Dpraqf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(8), DIMENSION(1) :: Pthnam
   INTEGER :: Emfg
   INTEGER :: Operno
   INTEGER, INTENT(IN) :: Dpraqf
   !
   ! Local variable declarations
   !
   INTEGER :: cont, grpbas, i0, i1, initfg, iret, lmxtbl, lpth, mxtbad, olen, opid, retprv, sgrp, &
         & tabind, tclu
   REAL :: depsum
   INTEGER, DIMENSION(2) :: grpbsi, mxtbdi
   INTEGER, DIMENSION(7) :: grpbsp, mxtbdp
   INTEGER, DIMENSION(6) :: grpbsr, mxtbdr
   INTEGER, DIMENSION(1) :: mnsel, mxsel
   CHARACTER(1), DIMENSION(80) :: obuf1
   CHARACTER(80) :: obuff
   INTEGER, DIMENSION(100) :: tbmofg
   CHARACTER(48) :: wndnam
   INTEGER, EXTERNAL :: zlntxt
   INTEGER :: dpraqf_local
   EXTERNAL getdep, getnxt, modopn, prntxt, q1edit, q1init, qgetop, qsetop, wmsgtt, zgtret, zipi, &
         & zwnset, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Modify OPERATION type block parameters.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     DPRAQF - Subjective value for deep aquifer recharge (hspexp)
   !     PTHNAM - character string of path of options selected to get here
   !     EMFG   - english/metric units flag (1-english,2-metric)
   !     OPERNO - operation type, 1-perlnd, 2-implnd, etc.

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(obuff, obuf1)

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   dpraqf_local = Dpraqf

   i0 = 0
   i1 = 1

   !     return here from previous from second menu
   100 retprv = 0
   !       set prefix to window names
   CALL zwnsop(i1, Pthnam(1))
   !       length of path name
   lpth = zlntxt(Pthnam(1))

   opid = 0
   CALL getnxt(Operno, opid)
   IF (opid/=0) THEN
      !         this operation exists to modify
      IF (Operno == 1) THEN
         IF (lpth > 0) THEN
            !             path name available
            wndnam = "PErlnd (" // Pthnam(1)(1:lpth) // "UPe)"
         ELSE
            !             no pathname
            wndnam = "PErlnd (UPe)"
         END IF
      ELSE IF (Operno == 2) THEN
         IF (lpth > 0) THEN
            !             path name available
            wndnam = "Implnd (" // Pthnam(1)(1:lpth) // "UI)"
         ELSE
            !             no pathname
            wndnam = "Implnd (UI)"
         END IF
      ELSE IF (Operno == 3) THEN
         IF (lpth > 0) THEN
            !             path name available
            wndnam = "RChres (" // Pthnam(1)(1:lpth) // "URc)"
         ELSE
            !             no pathname
            wndnam = "RChres (URc)"
         END IF
      ELSE IF (Operno == 4) THEN
         IF (lpth > 0) THEN
            !             path name available
            wndnam = "Copy (" // Pthnam(1)(1:lpth) // "UC)"
         ELSE
            !             no pathname
            wndnam = "Copy (UC)"
         END IF
      ELSE IF (Operno == 5) THEN
         IF (lpth > 0) THEN
            !             path name available
            wndnam = "PLtgen (" // Pthnam(1)(1:lpth) // "UPl)"
         ELSE
            !             no pathname
            wndnam = "PLtgen (UPl)"
         END IF
      ELSE IF (Operno == 6) THEN
         IF (lpth > 0) THEN
            !             path name available
            wndnam = "DIsply (" // Pthnam(1)(1:lpth) // "UDi)"
         ELSE
            !             no pathname
            wndnam = "DIsply (UDi)"
         END IF
      ELSE IF (Operno == 7) THEN
         IF (lpth > 0) THEN
            !             path name available
            wndnam = "DUranl (" // Pthnam(1)(1:lpth) // "UDu)"
         ELSE
            !             no pathname
            wndnam = "DUranl (UDu)"
         END IF
      ELSE IF (Operno == 8) THEN
         IF (lpth > 0) THEN
            !             path name available
            wndnam = "GEner (" // Pthnam(1)(1:lpth) // "UGe)"
         ELSE
            !             no pathname
            wndnam = "GEner (UGe)"
         END IF
      ELSE IF (Operno == 9) THEN
         IF (lpth > 0) THEN
            !             path name available
            wndnam = "MUtsin (" // Pthnam(1)(1:lpth) // "UMu)"
         ELSE
            !             no pathname
            wndnam = "MUtsin (UMu)"
         END IF
      END IF
      CALL zwnset(wndnam)
      IF (Operno >= 1 .AND. Operno <= 3) THEN
         !           multiple screens for this operation type
         IF (Operno == 1) THEN
            !             init section modify flags to off
            tclu = 121
            !             fill array of addresses for intermediate screens
            sgrp = 40
            initfg = 1
            lmxtbl = 0
            Loop_1_1: DO
               olen = 80
               CALL wmsgtt(Messfl, tclu, sgrp, initfg, olen, obuf1, cont)
               lmxtbl = lmxtbl + 1
               READ(obuff, 99001) grpbsp(lmxtbl), mxtbdp(lmxtbl)
               initfg = 0
               !               loop back if more
               IF (cont/=1) THEN
                  mxsel(1) = lmxtbl
                  mnsel(1) = 1
                  EXIT Loop_1_1
               END IF
            END DO Loop_1_1
         ELSE IF (Operno == 2) THEN
            !             init section modify flags to off
            tclu = 122
            !             fill array of addresses for intermediate screens
            sgrp = 40
            initfg = 1
            lmxtbl = 0
            Loop_1_2: DO
               olen = 80
               CALL wmsgtt(Messfl, tclu, sgrp, initfg, olen, obuf1, cont)
               lmxtbl = lmxtbl + 1
               READ(obuff, 99001) grpbsi(lmxtbl), mxtbdi(lmxtbl)
               initfg = 0
               !               loop back if more
               IF (cont/=1) THEN
                  mxsel(1) = lmxtbl
                  mnsel(1) = 1
                  EXIT Loop_1_2
               END IF
            END DO Loop_1_2
         ELSE IF (Operno == 3) THEN
            !             init section modify flags to off
            tclu = 123
            !             fill array of addresses for intermediate screens
            sgrp = 40
            initfg = 1
            lmxtbl = 0
            Loop_1_3: DO
               olen = 80
               CALL wmsgtt(Messfl, tclu, sgrp, initfg, olen, obuf1, cont)
               lmxtbl = lmxtbl + 1
               READ(obuff, 99001) grpbsr(lmxtbl), mxtbdr(lmxtbl)
               initfg = 0
               !               loop back if more
               IF (cont/=1) THEN
                  mxsel(1) = lmxtbl
                  mnsel(1) = 1
                  EXIT Loop_1_3
               END IF
            END DO Loop_1_3
         END IF
         sgrp = 50
         CALL zipi(lmxtbl, i0, tbmofg)
         CALL zwnset(wndnam)
         CALL q1init(Messfl, tclu, sgrp)
         !           determine which section(s) to modify
         CALL qsetop(i1, lmxtbl, mxsel, mnsel, tbmofg)
         !           let user edit screen of values
         CALL q1edit(iret)
         IF (iret == 1) THEN
            !             user wants to continue
            !             modify which sections?
            CALL qgetop(lmxtbl, tbmofg)
            tabind = 0
            Loop_1_4: DO
               !               loop through to see which sections to modify
               tabind = tabind + 1
               IF (tbmofg(tabind) > 0) THEN
                  CALL zwnset(wndnam)
                  !                 find out which tables to modify for this section
                  IF (Operno == 1) THEN
                     tclu = 121
                     sgrp = 50 + tbmofg(tabind)
                     CALL modopn(Messfl, tclu, Sclu, sgrp, Operno, grpbsp(tbmofg(tabind)), Emfg, &
                           & mxtbdp(tbmofg(tabind)), wndnam)
                     IF (tbmofg(tabind) == 1) THEN
                        !                     check DEEPFR values to maybe set subjective parameter
                        CALL getdep(depsum)
                        !                       there is deep aquifer recharge
                        IF (depsum > 0.0) dpraqf_local = 1
                     END IF
                  ELSE IF (Operno == 2) THEN
                     tclu = 122
                     sgrp = 50 + tbmofg(tabind)
                     CALL modopn(Messfl, tclu, Sclu, sgrp, Operno, grpbsi(tbmofg(tabind)), Emfg, &
                           & mxtbdi(tbmofg(tabind)), wndnam)
                  ELSE IF (Operno == 3) THEN
                     tclu = 123
                     sgrp = 50 + tbmofg(tabind)
                     CALL modopn(Messfl, tclu, Sclu, sgrp, Operno, grpbsr(tbmofg(tabind)), Emfg, &
                           & mxtbdr(tbmofg(tabind)), wndnam)
                  END IF
                  !                 get response from previous screen
                  CALL zgtret(retprv)
               END IF
               IF (tabind < 0 .OR. tabind >= lmxtbl .OR. retprv == 2) EXIT Loop_1_4
            END DO Loop_1_4
         END IF
      ELSE
         !           only one screen for this operation type
         sgrp = 50
         tclu = 120 + Operno
         grpbas = 0
         mxtbad = 50
         CALL modopn(Messfl, tclu, Sclu, sgrp, Operno, grpbas, Emfg, mxtbad, wndnam)
      END IF
   ELSE
      !         no operation of this type to modify
      sgrp = 69
      IF (Operno == 1) THEN
         IF (lpth > 0) THEN
            !             path name available
            wndnam = "PErlnd (" // Pthnam(1)(1:lpth) // "UPe) Problem"
         ELSE
            !             no pathname
            wndnam = "PErlnd (UPe) Problem"
         END IF
      ELSE IF (Operno == 2) THEN
         IF (lpth > 0) THEN
            !             path name available
            wndnam = "Implnd (" // Pthnam(1)(1:lpth) // "UI) Problem"
         ELSE
            !             no pathname
            wndnam = "Implnd (UI) Problem"
         END IF
      ELSE IF (Operno == 3) THEN
         IF (lpth > 0) THEN
            !             path name available
            wndnam = "RChres (" // Pthnam(1)(1:lpth) // "URc) Problem"
         ELSE
            !             no pathname
            wndnam = "RChres (URc) Problem"
         END IF
      ELSE IF (Operno == 4) THEN
         IF (lpth > 0) THEN
            !             path name available
            wndnam = "Copy (" // Pthnam(1)(1:lpth) // "UC) Problem"
         ELSE
            !             no pathname
            wndnam = "Copy (UC) Problem"
         END IF
      ELSE IF (Operno == 5) THEN
         IF (lpth > 0) THEN
            !             path name available
            wndnam = "PLtgen (" // Pthnam(1)(1:lpth) // "UPl) Problem"
         ELSE
            !             no pathname
            wndnam = "PLtgen (UPl) Problem"
         END IF
      ELSE IF (Operno == 6) THEN
         IF (lpth > 0) THEN
            !             path name available
            wndnam = "DIsply (" // Pthnam(1)(1:lpth) // "UDi) Problem"
         ELSE
            !             no pathname
            wndnam = "DIsply (UDi) Problem"
         END IF
      ELSE IF (Operno == 7) THEN
         IF (lpth > 0) THEN
            !             path name available
            wndnam = "DUranl (" // Pthnam(1)(1:lpth) // "UDu) Problem"
         ELSE
            !             no pathname
            wndnam = "DUranl (UDu) Problem"
         END IF
      ELSE IF (Operno == 8) THEN
         IF (lpth > 0) THEN
            !             path name available
            wndnam = "GEner (" // Pthnam(1)(1:lpth) // "UGe) Problem"
         ELSE
            !             no pathname
            wndnam = "GEner (UGe) Problem"
         END IF
      ELSE IF (Operno == 9) THEN
         IF (lpth > 0) THEN
            !             path name available
            wndnam = "MUtsin (" // Pthnam(1)(1:lpth) // "UMu) Problem"
         ELSE
            !             no pathname
            wndnam = "MUtsin (UMu) Problem"
         END IF
      END IF
      CALL zwnset(wndnam)
      CALL prntxt(Messfl, Sclu, sgrp)
   END IF
   IF (retprv == 2) GOTO 100

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(2I10)

END SUBROUTINE umoper


SUBROUTINE modopn(Messfl, Tclu, Sclu, Sgrp, Operno, Grpbas, Emfg, Mxtbad, Wndnam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Tclu
   INTEGER :: Sclu
   INTEGER :: Sgrp
   INTEGER :: Operno
   INTEGER, INTENT(IN) :: Grpbas
   INTEGER, INTENT(IN) :: Emfg
   INTEGER :: Mxtbad
   CHARACTER(48) :: Wndnam
   !
   ! Local variable declarations
   !
   INTEGER :: brow, cont, erec, hedgrp, i, i0, i1, i12, i4, i78, idno, im1, initfg, iret, key, &
         & kgrp, nrow, numrec, olen, srec, srtflg, tabind, tgrp
   INTEGER, DIMENSION(1) :: clen, mnsel, mxsel
   CHARACTER(1), DIMENSION(12) :: cvalc
   INTEGER, EXTERNAL :: lenstr
   CHARACTER(1), DIMENSION(80) :: obuf1
   CHARACTER(80) :: obuff, ucibf
   INTEGER, DIMENSION(4, 136) :: tabgrp
   INTEGER, DIMENSION(50) :: tbmofg
   CHARACTER(78) :: tbuf78
   CHARACTER(1), DIMENSION(78, 1) :: tbuff
   CHARACTER(1), DIMENSION(12, 136) :: tnmbuf
   EXTERNAL adjlen, carvar, chkadj, chrchr, cvarar, estchk, getse, getuci, pmxtxa, q1edit, q1init, &
         & q2edit, q2init, qgetop, qgtbfb, qsetop, qstbfb, repuci, rngchk, wmsgtt, zipi, zmnsst, &
         & zstcma, zwnset
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Modify parameter tables for any operation from UCI file.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     TCLU   - cluster number on message file of table template
   !     SCLU   - cluster number on message file of tables to modify screen
   !     SGRP   - group number on message file of tables to modify screen
   !     GRPBAS - base screen group number for this group of tables
   !     EMFG   - english/metric units flag (1-english,2-metric)
   !     OPERNO - this operation number (1-perlnd,2-implnd)
   !     MXTBAD - max number of tables on this screen
   !     WNDNAM - window name

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(obuff, obuf1)

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   im1 = -1
   i0 = 0
   i1 = 1
   i4 = 4
   i12 = 12
   i78 = 78
   !     first get info about each table
   tgrp = 1
   initfg = 1
   numrec = 0
   Loop_1_1: DO
      olen = 80
      CALL wmsgtt(Messfl, Tclu, tgrp, initfg, olen, obuf1, cont)
      numrec = numrec + 1
      READ(obuff, 99001)(tnmbuf(i, numrec), i = 1, 12), (tabgrp(i, numrec), i = 1, 4)

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(8X, 12A1, 2X, 4(4X, i3))
      initfg = 0
      !       loop back if more
      IF (cont/=1) THEN
         !     init table modify flags to off
         mxsel(1) = Mxtbad
         mnsel(1) = 1
         CALL zipi(Mxtbad, i0, tbmofg)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

   100 CALL zwnset(Wndnam)
   CALL q1init(Messfl, Tclu, Sgrp)
   !       determine which table(s) to modify
   CALL qsetop(i1, Mxtbad, mxsel, mnsel, tbmofg)
   !       let user edit screen of values
   CALL q1edit(iret)
   IF (iret == 1) THEN
      !         user wants to continue
      !         modify which tables?
      CALL qgetop(Mxtbad, tbmofg)
      tabind = 0
      Loop_1_4: DO
         !           loop through to see which tables to modify
         tabind = tabind + 1
         IF (tbmofg(tabind) > 0) THEN
            !             modify parameters for table selected
            kgrp = Grpbas + tbmofg(tabind)
            tgrp = tabgrp(Emfg, kgrp)
            !             turn off 'Prev' command
            CALL zstcma(i4, i0)
            !             check that this table exists
            CALL estchk(Messfl, Sclu, Tclu, tgrp, kgrp, Operno, tnmbuf(1, kgrp), i1, srec, erec)
            !             turn on 'Prev' command
            CALL zstcma(i4, i1)
            IF (srec/=0) THEN
               !               some records exist in this table
               !               check to see if record length needs adjusting
               CALL chkadj(Messfl, Tclu, tgrp, srtflg)
               !               build header line
               clen(1) = lenstr(i12, tnmbuf(1, kgrp))
               CALL chrchr(clen(1), tnmbuf(1, kgrp), cvalc(1))
               hedgrp = 5
               CALL zwnset(Wndnam)
               CALL pmxtxa(Messfl, Sclu, hedgrp, i1, i1, im1, i1, clen, cvalc)
               !               save this text
               CALL zmnsst
               !               initialize screen
               CALL q2init(Messfl, Tclu, tgrp)
               key = srec
               CALL getuci(i0, key, ucibf)
               idno = (Operno * 1000) + kgrp
               brow = 0
               nrow = 1
               Loop_2_3: DO
                  !                 fill in screen with records from in-memory uci
                  !                 expand range of operations if needed
                  CALL rngchk(Operno, key, ucibf)
                  !                   will need to take spaces out for long records
                  IF (srtflg == 1) CALL adjlen(i0, ucibf)
                  tbuf78 = ucibf
                  CALL cvarar(i78, tbuf78, i78, tbuff(1, 1))
                  !                 put this record on the screen
                  brow = brow + 1
                  CALL qstbfb(i78, nrow, brow, tbuff)
                  !                 get next record
                  CALL getuci(i0, key, ucibf)
                  IF (key == erec) THEN
                     !               let user edit screen
                     CALL q2edit(brow, iret)
                     IF (iret == 1) THEN
                        !                 user wants to continue
                        idno = (Operno * 1000) + kgrp
                        CALL getse(idno, i1, srec, erec)
                        key = srec
                        CALL getuci(i0, key, ucibf)
                        brow = 0
                        nrow = 1
                        Loop_3_2: DO
                           brow = brow + 1
                           !                   get this record from the screen
                           CALL qgtbfb(i78, nrow, brow, tbuff)
                           CALL carvar(i78, tbuff(1, 1), i78, tbuf78)
                           ucibf = tbuf78
                           !                     will need to put spaces in for long records
                           IF (srtflg == 1) CALL adjlen(i1, ucibf)
                           !                   put this record back to in-memory uci
                           CALL repuci(key, ucibf)
                           CALL getuci(i0, key, ucibf)
                           IF (key == erec) EXIT Loop_3_2
                        END DO Loop_3_2
                     END IF
                     IF (iret == 2) THEN
                        !                 user wants previous table
                        tabind = tabind - 2
                     ELSE IF (iret == 7) THEN
                        !                 user wants to interrupt editing
                        tabind = -1
                     END IF
                     EXIT Loop_2_3
                  END IF
               END DO Loop_2_3
            END IF
         END IF
         IF (tabind < 0 .OR. tabind >= Mxtbad) EXIT Loop_1_4
      END DO Loop_1_4
   ELSE
      !         user wants back to General modify menu
      iret = 1
   END IF
   IF (iret == 2) GOTO 100

END SUBROUTINE modopn


SUBROUTINE estchk(Messfl, Sclu, Tclu, Tgrp, Kgrp, Operno, Tnmbuf, Iprmpt, Srec, Erec)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Tclu
   INTEGER :: Tgrp
   INTEGER :: Kgrp
   INTEGER :: Operno
   CHARACTER(1), DIMENSION(12) :: Tnmbuf
   INTEGER, INTENT(IN) :: Iprmpt
   INTEGER :: Srec
   INTEGER :: Erec
   !
   ! Local variable declarations
   !
   INTEGER :: i1, i12, i3, idno, im1, resp, sgrp
   INTEGER, DIMENSION(1) :: ilen
   INTEGER, EXTERNAL :: lenstr
   EXTERNAL estadd, getse, pmxtxa, qresp, zmnsst
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     check to see if this table exists in the uci file,
   !     create it if it does not exist and user wants it

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - cluster number of screen messages
   !     TCLU   - cluster number of table
   !     TGRP   - group number of table
   !     KGRP   - sequential table number
   !     OPERNO - operation number
   !     IPRMPT - flag to prompt user with question (1-ask,0-just do it)
   !     SREC   - starting record number
   !     EREC   - ending record number
   !     TNMBUF - table name for this table

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   im1 = -1
   i1 = 1
   i3 = 3
   i12 = 12

   !     check that this table exists
   idno = (Operno * 1000) + Kgrp
   CALL getse(idno, i1, Srec, Erec)
   IF (Srec == 0) THEN
      !       this table does not exist
      resp = 1
      IF (Iprmpt == 1) THEN
         !         put table name on screen
         sgrp = 80
         ilen(1) = lenstr(i12, Tnmbuf)
         CALL pmxtxa(Messfl, Sclu, sgrp, i3, i1, im1, i1, ilen, Tnmbuf)
         CALL zmnsst
         !         do you want to add it?
         sgrp = 79
         CALL qresp(Messfl, Sclu, sgrp, resp)
      END IF
      !         user wants to add this table
      IF (resp == 1) CALL estadd(Messfl, Tclu, Tgrp, Kgrp, Operno, i1, Srec, Erec)
   END IF

END SUBROUTINE estchk


SUBROUTINE umform(Messfl, Sclu, Pthnam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(8), DIMENSION(1) :: Pthnam
   !
   ! Local variable declarations
   !
   INTEGER :: i1, lpth, sgrp
   CHARACTER(48) :: wndnam
   INTEGER, EXTERNAL :: zlntxt
   EXTERNAL prntxt, zwnset, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Modify formats block from UCI file.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     PTHNAM - character string of path of options selected to get here

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1
   !     set prefix to window names
   CALL zwnsop(i1, Pthnam(1))
   !     length of path name
   lpth = zlntxt(Pthnam(1))

   sgrp = 160
   IF (lpth > 0) THEN
      !       path name available
      wndnam = "FOrmats (" // Pthnam(1)(1:lpth) // "UFo)"
   ELSE
      !       no pathname
      wndnam = "FOrmats (UFo)"
   END IF
   CALL zwnset(wndnam)
   CALL prntxt(Messfl, Sclu, sgrp)

END SUBROUTINE umform


SUBROUTINE umblck(Messfl, Sclu, Blkcod, Pthnam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER, INTENT(IN) :: Blkcod
   CHARACTER(8), DIMENSION(1) :: Pthnam
   !
   ! Local variable declarations
   !
   CHARACTER(4) :: blnk4, chdef
   INTEGER :: brow, donfg, erec, i0, i1, i4, i78, id, iret, itmp, key, lpth, nrow, rptflg, sgrp, &
         & srec, totrow
   INTEGER, DIMENSION(1, 250) :: cval
   CHARACTER(78) :: tbuf78
   CHARACTER(1), DIMENSION(78, 1) :: tbuff
   CHARACTER(80) :: ucibf
   CHARACTER(48) :: wndnam
   INTEGER, EXTERNAL :: zlntxt
   EXTERNAL addblk, carvar, comuci, cvarar, delblk, delkwd, deluci, getse, getuci, putuci, q2edit, &
         & q2gtco, q2init, qgtbfb, qstbfb, repuci, zstcma, zwnset, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Modify parameter tables for timeseries operations from UCI file.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     BLKCOD - block type code,
   !              1 - Ext Sources
   !              2 - Network
   !              3 - Ext Targets
   !              4 - Schematic
   !              6 - Files
   !              8 - Categories
   !              9 - Month-data
   !             10 - Pathnames
   !     PTHNAM - character string of path of options selected to get here

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i4 = 4
   i78 = 78
   blnk4 = "    "
   chdef = "DEF "

   !     set prefix to window names
   CALL zwnsop(i1, Pthnam(1))
   !     length of path name
   lpth = zlntxt(Pthnam(1))

   IF (Blkcod == 1) THEN
      sgrp = 150
      IF (lpth > 0) THEN
         !         path name available
         wndnam = "External Sources (" // Pthnam(1)(1:lpth) // "UEXT-S)"
      ELSE
         !         no pathname
         wndnam = "External Sources (UEXT-S)"
      END IF
      id = 5
   ELSE IF (Blkcod == 2) THEN
      sgrp = 170
      IF (lpth > 0) THEN
         !         path name available
         wndnam = "Network (" // Pthnam(1)(1:lpth) // "UN)"
      ELSE
         !         no pathname
         wndnam = "Network (UN)"
      END IF
      id = 7
   ELSE IF (Blkcod == 3) THEN
      sgrp = 180
      IF (lpth > 0) THEN
         !         path name available
         wndnam = "External Targets (" // Pthnam(1)(1:lpth) // "UEXT-T)"
      ELSE
         !         no pathname
         wndnam = "External Targets (UEXT-T)"
      END IF
      id = 8
   ELSE IF (Blkcod == 4) THEN
      sgrp = 190
      IF (lpth > 0) THEN
         !         path name available
         wndnam = "Schematic (" // Pthnam(1)(1:lpth) // "USC)"
      ELSE
         !         no pathname
         wndnam = "Schematic (USC)"
      END IF
      id = 10
   ELSE IF (Blkcod == 6) THEN
      sgrp = 50
      IF (lpth > 0) THEN
         !         path name available
         wndnam = "FIles (" // Pthnam(1)(1:lpth) // "UFi)"
      ELSE
         !         no pathname
         wndnam = "FIles (UFi)"
      END IF
      id = 12
   ELSE IF (Blkcod == 8) THEN
      sgrp = 55
      IF (lpth > 0) THEN
         !         path name available
         wndnam = "CAtegory (" // Pthnam(1)(1:lpth) // "UCa)"
      ELSE
         !         no pathname
         wndnam = "CAtegory (UCa)"
      END IF
      id = 13
   ELSE IF (Blkcod == 9) THEN
      sgrp = 60
      IF (lpth > 0) THEN
         !         path name available
         wndnam = "MOnth-data (" // Pthnam(1)(1:lpth) // "UMo)"
      ELSE
         !         no pathname
         wndnam = "MOnth-data (UMo)"
      END IF
      id = 14
   ELSE IF (Blkcod == 10) THEN
      sgrp = 65
      IF (lpth > 0) THEN
         !         path name available
         wndnam = "PAthnames (" // Pthnam(1)(1:lpth) // "UPa)"
      ELSE
         !         no pathname
         wndnam = "PAthnames (UPa)"
      END IF
      id = 15
   END IF
   CALL getse(id, i1, srec, erec)
   IF (srec/=0) THEN
      !       a starting record exists for this table.
      !       in the unlikely instance that a uci file has no records between
      !       a keyword and end keyword, dont let user edit, should never happen
      key = srec
      CALL getuci(i0, key, ucibf)
      IF (key/=erec) THEN
         !         okay, there are records between as there should be
         !           initialize screen
         20 CALL zwnset(wndnam)
         CALL q2init(Messfl, Sclu, sgrp)
         key = srec
         brow = 0
         nrow = 1
         CALL getuci(i0, key, ucibf)
         Loop_1_2: DO
            !             fill in screen with records from in-memory uci
            brow = brow + 1
            !             put in defaults if needed
            IF (Blkcod == 1) THEN
               !                 update wdm for multiple wdm files, default to wdm1
               IF (ucibf(1:4) == "WDM " .OR. ucibf(1:4) == " WDM") WRITE(ucibf(1:4), 99001) "WDM1"
               !                 change gap string from blank to default for editing
               IF (ucibf(25:28) == blnk4) WRITE(ucibf(25:28), 99001) chdef
               !                 change tran string from blank to default for editing
               IF (ucibf(39:42) == blnk4) WRITE(ucibf(39:42), 99001) chdef
               itmp = zlntxt(ucibf(72:73))
               !                 change subscript from blank to default for editing
               IF (itmp <= 0) WRITE(ucibf(72:73), 99002) i1
               itmp = zlntxt(ucibf(74:75))
               !                 change subscript from blank to default for editing
               IF (itmp <= 0) WRITE(ucibf(74:75), 99002) i1
            ELSE IF (Blkcod == 2) THEN
               itmp = zlntxt(ucibf(25:26))
               !                 change subscript from blank to default for editing
               IF (itmp <= 0) WRITE(ucibf(25:26), 99002) i1
               itmp = zlntxt(ucibf(27:28))
               !                 change subscript from blank to default for editing
               IF (itmp <= 0) WRITE(ucibf(27:28), 99002) i1
               !                 change tran string from blank to default for editing
               IF (ucibf(39:42) == blnk4) WRITE(ucibf(39:42), 99001) chdef
               itmp = zlntxt(ucibf(72:73))
               !                 change subscript from blank to default for editing
               IF (itmp <= 0) WRITE(ucibf(72:73), 99002) i1
               itmp = zlntxt(ucibf(74:75))
               !                 change subscript from blank to default for editing
               IF (itmp <= 0) WRITE(ucibf(74:75), 99002) i1
            ELSE IF (Blkcod == 3) THEN
               itmp = zlntxt(ucibf(25:26))
               !                 change subscript from blank to default for editing
               IF (itmp <= 0) WRITE(ucibf(25:26), 99002) i1
               itmp = zlntxt(ucibf(27:28))
               !                 change subscript from blank to default for editing
               IF (itmp <= 0) WRITE(ucibf(27:28), 99002) i1
               !                 change tran string from blank to default for editing
               IF (ucibf(39:42) == blnk4) WRITE(ucibf(39:42), 99001) chdef
               !                 update wdm for multiple wdm files, default to wdm1
               IF (ucibf(44:47) == "WDM " .OR. ucibf(44:47) == " WDM") WRITE(ucibf(44:47), 99001) &
                     & "WDM1"
               !                 change agg string from blank to default for editing
               IF (ucibf(69:72) == blnk4) WRITE(ucibf(69:72), 99001) chdef
            END IF
            !             add field for drop or add record if needed
            IF (Blkcod == 3) THEN
               !               remove characters to make room for copy/drop field
               tbuf78 = "NO " // ucibf(1:72) // ucibf(74:77)
            ELSE
               tbuf78 = "NO " // ucibf
            END IF
            CALL cvarar(i78, tbuf78, i78, tbuff(1, 1))
            !             put this record on the screen
            CALL qstbfb(i78, nrow, brow, tbuff)
            CALL getuci(i0, key, ucibf)
            IF (key == erec) THEN
               !           let user edit screen
               CALL q2edit(brow, iret)
               rptflg = 0
               totrow = brow
               IF (iret == 1) THEN
                  !             user wants to continue
                  key = srec
                  brow = 0
                  nrow = 1
                  CALL getuci(i0, key, ucibf)
                  donfg = 0
                  Loop_2_1: DO
                     brow = brow + 1
                     !               get this record from the screen
                     CALL qgtbfb(i78, nrow, brow, tbuff)
                     CALL carvar(i78, tbuff(1, 1), i78, tbuf78)
                     !               add field for drop or add record
                     IF (Blkcod == 3) THEN
                        !                 need to put characters back for external targets records
                        ucibf = tbuf78(4:74) // " " // tbuf78(75:78) // "    "
                        IF (ucibf(69:71) == "AGG") ucibf(69:72) = "AGGR"
                        IF (ucibf(74:76) == "INS") THEN
                           ucibf(74:77) = "INST"
                        ELSE IF (ucibf(74:76) == "REP") THEN
                           ucibf(74:77) = "REPL"
                        END IF
                     ELSE
                        ucibf = tbuf78(4:78) // "     "
                     END IF
                     !               take out defaults if needed
                     IF (Blkcod == 1) THEN
                        !                   change gap string from def back to blank after editing
                        IF (ucibf(25:28) == chdef) WRITE(ucibf(25:28), 99001) blnk4
                        !                   change tran string from def back to blnk after editing
                        IF (ucibf(39:42) == chdef) WRITE(ucibf(39:42), 99001) blnk4
                     ELSE IF (Blkcod == 2) THEN
                        !                   change tran string from def back to blnk after editing
                        IF (ucibf(39:42) == chdef) WRITE(ucibf(39:42), 99001) blnk4
                     ELSE IF (Blkcod == 3) THEN
                        !                   change tran string from def back to blnk after editing
                        IF (ucibf(39:42) == chdef) WRITE(ucibf(39:42), 99001) blnk4
                        !                   change gap string from def back to blank after editing
                        IF (ucibf(69:72) == chdef) WRITE(ucibf(69:72), 99001) blnk4
                     END IF
                     !               put this record back to in-memory uci
                     CALL repuci(key, ucibf)
                     !               see if we want to copy or delete it
                     CALL q2gtco(i1, brow, cval)
                     IF (cval(1, brow) == 2) THEN
                        !                 user wants to drop this line
                        IF (totrow > 1) THEN
                           !                   okay to delete a line
                           CALL deluci(key)
                           totrow = totrow - 1
                           rptflg = 1
                        ELSE
                           !                   deleting this line means deleting this block
                           CALL delblk(id)
                           CALL delkwd(id)
                           donfg = 1
                           rptflg = 0
                        END IF
                     ELSE IF (cval(1, brow) == 3) THEN
                        !                 user wants to copy this line
                        rptflg = 1
                        CALL putuci(ucibf, i1, key)
                        CALL getuci(i0, key, ucibf)
                        totrow = totrow + 1
                     ELSE IF (cval(1, brow) == 4) THEN
                        !                 user wants to comment out this line
                        IF (totrow > 1) THEN
                           !                   okay to comment a line
                           CALL comuci(key, ucibf)
                           CALL repuci(key, ucibf)
                        END IF
                     END IF
                     IF (donfg == 0) CALL getuci(i0, key, ucibf)
                     IF (key == erec .OR. donfg/=0) EXIT Loop_2_1
                  END DO Loop_2_1
               END IF
               IF (rptflg/=1) EXIT Loop_1_2
               GOTO 20
            END IF
         END DO Loop_1_2
      END IF
   ELSE
      !       no data available for this block
      IF (Blkcod == 1) THEN
         IF (lpth > 0) THEN
            !           path name available
            wndnam = "External Sources (" // Pthnam(1)(1:lpth) // "UEXT-S) Problem"
         ELSE
            !           no pathname
            wndnam = "External Sources (UEXT-S) Problem"
         END IF
      ELSE IF (Blkcod == 2) THEN
         IF (lpth > 0) THEN
            !           path name available
            wndnam = "Network (" // Pthnam(1)(1:lpth) // "UN) Problem"
         ELSE
            !           no pathname
            wndnam = "Network (UN) Problem"
         END IF
      ELSE IF (Blkcod == 3) THEN
         IF (lpth > 0) THEN
            !           path name available
            wndnam = "External Targets (" // Pthnam(1)(1:lpth) // "UEXT-T) " // "Problem"
         ELSE
            !           no pathname
            wndnam = "External Targets (UEXT-T) Problem"
         END IF
      ELSE IF (Blkcod == 4) THEN
         IF (lpth > 0) THEN
            !           path name available
            wndnam = "Schematic (" // Pthnam(1)(1:lpth) // "USC) Problem"
         ELSE
            !           no pathname
            wndnam = "Schematic (USC) Problem"
         END IF
      ELSE IF (Blkcod == 6) THEN
         IF (lpth > 0) THEN
            !           path name available
            wndnam = "FIles (" // Pthnam(1)(1:lpth) // "UFi) Problem"
         ELSE
            !           no pathname
            wndnam = "FIles (UFi) Problem"
         END IF
      ELSE IF (Blkcod == 8) THEN
         IF (lpth > 0) THEN
            !           path name available
            wndnam = "CAtegory (" // Pthnam(1)(1:lpth) // "UCa) Problem"
         ELSE
            !           no pathname
            wndnam = "CAtegory (UCa) Problem"
         END IF
      ELSE IF (Blkcod == 9) THEN
         IF (lpth > 0) THEN
            !           path name available
            wndnam = "MOnth-Data (" // Pthnam(1)(1:lpth) // "UMo) Problem"
         ELSE
            !           no pathname
            wndnam = "MOnth-Data (UMo) Problem"
         END IF
      ELSE IF (Blkcod == 10) THEN
         IF (lpth > 0) THEN
            !           path name available
            wndnam = "PAthnames (" // Pthnam(1)(1:lpth) // "UPa) Problem"
         ELSE
            !           no pathname
            wndnam = "PAthnames (UPa) Problem"
         END IF
      END IF
      CALL zwnset(wndnam)
      !       turn off 'Prev' command
      CALL zstcma(i4, i0)
      CALL addblk(Messfl, Sclu, sgrp, id, i1, srec, erec)
      !       turn on 'Prev' command
      CALL zstcma(i4, i1)
   END IF

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(a4)
   99002 FORMAT(i2)

END SUBROUTINE umblck


SUBROUTINE addblk(Messfl, Sclu, Tgrp, Idno, Iprmpt, Srec, Erec)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Tgrp
   INTEGER :: Idno
   INTEGER :: Iprmpt
   INTEGER :: Srec
   INTEGER :: Erec
   !
   ! Local variable declarations
   !
   CHARACTER(80) :: chstr
   CHARACTER(1), DIMENSION(80) :: chstr1
   INTEGER :: clen, cont, i, i1, i12, i3, im1, initfg, resp, sgrp, tclu
   INTEGER, DIMENSION(1) :: ilen
   INTEGER, DIMENSION(25) :: kwdtyp
   INTEGER, EXTERNAL :: lenstr
   CHARACTER(12) :: tname
   EXTERNAL addbat, pmxtxa, qresp, wmsgtt, zmnsst
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     create a block if it does not exist, return starting and
   !     ending records of created block, flag to prompt user if
   !     wish to create this block

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - cluster number of screen messages
   !     TGRP   - group number of table
   !     IDNO   - id number for this block
   !     IPRMPT - flag to prompt user with question (1-ask,0-just do it)
   !     SREC   - starting record of new block
   !     EREC   - ending record of new block

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1)

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   im1 = -1
   i1 = 1
   i3 = 3
   i12 = 12

   !     find corresponding keyword
   sgrp = 22
   tclu = 201
   initfg = 1
   clen = 80
   i = 0
   tname = " "
   Loop_1_1: DO
      i = i + 1
      CALL wmsgtt(Messfl, tclu, sgrp, initfg, clen, chstr1, cont)
      READ(chstr, 99001) kwdtyp(i)

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(16X, i4)
      !         found keyword we need
      IF (kwdtyp(i) == Idno) tname = chstr(1:12)
      initfg = 0
      clen = 80
      IF (cont/=1 .OR. tname/="            ") THEN

         resp = 1
         IF (Iprmpt == 1) THEN
            !       put block name on screen
            sgrp = 81
            ilen(1) = lenstr(i12, chstr1)
            CALL pmxtxa(Messfl, Sclu, sgrp, i3, i1, im1, i1, ilen, chstr1)
            CALL zmnsst
            !       this block does not exist, do you want to add it?
            sgrp = 78
            CALL qresp(Messfl, Sclu, sgrp, resp)
         END IF
         !       user wants to add this block
         IF (resp == 1) CALL addbat(Messfl, Sclu, Tgrp, Idno, Iprmpt, tname, Srec, Erec)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE addblk


SUBROUTINE umspec(Messfl, Sclu, Pthnam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MXSPEC = 100
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(8), DIMENSION(1) :: Pthnam
   !
   ! Local variable declarations
   !
   INTEGER :: adrcty, anorow, brow, count, donfg, erec, found, i, i0, i1, i3, i4, i5, i78, id, &
         & indent, iret, key, key1, lkey, lpth, nrow, prvrow, repflg, resp, sgrp, srec, totrow, &
         & trow
   INTEGER, DIMENSION(1, MXSPEC) :: cval
   CHARACTER(1) :: space
   CHARACTER(78) :: tbuf78
   CHARACTER(1), DIMENSION(78, MXSPEC) :: tbuff
   CHARACTER(80) :: ucibf
   CHARACTER(48) :: wndnam
   INTEGER, EXTERNAL :: zlntxt
   EXTERNAL addblk, carvar, chrins, comuci, cvarar, delblk, delkwd, deluci, getind, getse, getuci, &
         & mlcchk, preuci, prntxt, putuci, q2edit, q2gtco, q2init, qgtbfb, qresp, qstbfb, repuci, &
         & umspad, umspmd, umspna, zstcma, zwnset, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Modify parameter tables for special actions from UCI file.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     PTHNAM - character string of path of options selected to get here

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i3 = 3
   i4 = 4
   i5 = 5
   i78 = 78
   space = " "

   !     set prefix to window names
   CALL zwnsop(i1, Pthnam(1))
   !     length of path name
   lpth = zlntxt(Pthnam(1))

   IF (lpth > 0) THEN
      !       path name available
      wndnam = "SPec-actions (" // Pthnam(1)(1:lpth) // "USp)"
   ELSE
      !       no pathname
      wndnam = "SPec-actions (USp)"
   END IF

   !     check to see if any special actions records exist
   id = 9
   CALL getse(id, i1, srec, erec)
   IF (srec/=0) THEN
      !       some records exist in this table

      !       do intermediate menu for which type of special actions record
      50 sgrp = 40
      CALL zwnset(wndnam)
      CALL qresp(Messfl, Sclu, sgrp, resp)
      IF (resp/=5) THEN
         !           want to search for a particular type of record
         60 repflg = 0
         totrow = 0
         key = srec
         brow = 1
         nrow = 0
         CALL getuci(i0, key, ucibf)
         !               fill in screen with records from in-memory uci
         80 IF (ucibf(3:8) == "UVQUAN") THEN
            totrow = totrow + 1
            IF (resp == 4 .AND. MXSPEC > nrow) THEN
               !                   user defined variable quantity name
               tbuf78 = "NONE   " // ucibf(10:80)
               nrow = nrow + 1
               CALL cvarar(i78, tbuf78, i78, tbuff(1, nrow))
            END IF
         ELSE IF (ucibf(3:8) == "DISTRB") THEN
            totrow = totrow + 1
            IF (resp == 2 .AND. MXSPEC > nrow) THEN
               !                   distribute action definition
               tbuf78 = "NONE  " // ucibf(9:80)
               nrow = nrow + 1
               CALL cvarar(i78, tbuf78, i78, tbuff(1, nrow))
            END IF
         ELSE IF (ucibf(3:8) == "UVNAME") THEN
            !                 user defined variable name
            totrow = totrow + 1
            IF (resp == 3 .AND. MXSPEC > nrow) THEN
               nrow = nrow + 1
               tbuf78 = "NONE    " // ucibf(11:80)
               CALL cvarar(i78, tbuf78, i78, tbuff(1, nrow))
            END IF
            !                 need to see if more lines go with this one
            READ(ucibf(17:19), 99001) count
            IF (count > 2) THEN
               Loop_1_1: DO
                  CALL getuci(i0, key, ucibf)
                  IF (resp == 3 .AND. MXSPEC > nrow) THEN
                     nrow = nrow + 1
                     CALL getind(key, indent)
                     IF (indent <= 0) THEN
                        !                         indentation has been cleared by previous mod
                        tbuf78 = "NONE    " // ucibf(11:80)
                        CALL cvarar(i78, tbuf78, i78, tbuff(1, nrow))
                     ELSE
                        !                         insert indentation
                        tbuf78 = "NONE    " // ucibf(3:72)
                        CALL cvarar(i78, tbuf78, i78, tbuff(1, nrow))
                        DO i = 1, indent - 8
                           CALL chrins(i78, i5, space, tbuff(1, nrow))
                        END DO
                     END IF
                  END IF
                  count = count - 2
                  totrow = totrow + 1
                  IF (count <= 2) EXIT Loop_1_1
               END DO Loop_1_1
            END IF
         ELSE
            !                 old style action or conditional
            totrow = totrow + 1
            IF (resp == 1 .AND. MXSPEC > nrow) THEN
               nrow = nrow + 1
               CALL getind(key, indent)
               tbuf78 = "NO " // ucibf(1:75)
               CALL cvarar(i78, tbuf78, i78, tbuff(1, nrow))
               DO i = 1, indent
                  CALL chrins(i78, i3, space, tbuff(1, nrow))
               END DO
            END IF
         END IF
         CALL getuci(i0, key, ucibf)
         IF (key/=erec) GOTO 80

         IF (nrow == 0) THEN
            !               no records of this type exist
            IF (lpth > 0) THEN
               !                 path name available
               wndnam = "SPec-actions (" // Pthnam(1)(1:lpth) // "USp) Problem"
            ELSE
               !                 no pathname
               wndnam = "SPec-actions (USp) Problem"
            END IF
            CALL zwnset(wndnam)
            !               this type of record does not exist, want to add it?
            sgrp = 49
            adrcty = 1
            CALL qresp(Messfl, Sclu, sgrp, adrcty)
            IF (adrcty == 1) THEN
               !                 user wants to add a record of this type
               !                 figure out where to put it
               key = srec
               !                 put one line
               IF (resp == 2) THEN
                  ucibf = "  DISTRB"
               ELSE IF (resp == 3) THEN
                  ucibf = "  UVNAME"
               ELSE IF (resp == 4) THEN
                  ucibf = "  UVQUAN"
               ELSE IF (resp == 1) THEN
                  ucibf = " "
               END IF
               CALL putuci(ucibf, i1, key)
               repflg = 1
            END IF
         ELSE
            !               some records of this type exist
            IF (nrow == MXSPEC) THEN
               !                 filled buffer with max number of rows, tell user
               CALL zwnset(wndnam)
               sgrp = 59
               CALL prntxt(Messfl, Sclu, sgrp)
            END IF
            sgrp = 40 + resp
            !               initialize screen
            CALL q2init(Messfl, Sclu, sgrp)
            !               put these records on the screen
            CALL qstbfb(i78, nrow, brow, tbuff)
            !               let user edit screen
            CALL zwnset(wndnam)
            CALL q2edit(nrow, iret)
            IF (iret == 1) THEN
               !                 user wants to continue
               !                 get records from the screen
               CALL qgtbfb(i78, nrow, brow, tbuff)
               CALL q2gtco(i1, nrow, cval)
               IF (resp == 3) THEN
                  !                   move actions from secondary to primary rows
                  trow = nrow
                  Loop_1_2: DO
                     CALL carvar(i78, tbuff(1, trow), i78, tbuf78)
                     !                       this is a secondary line, action should be taken
                     !                       on line above
                     IF (cval(1, trow)/=1 .AND. tbuf78(9:14) == "      ") cval(1, trow - 1) &
                           & = cval(1, trow)
                     trow = trow - 1
                     IF (trow <= 1) EXIT Loop_1_2
                  END DO Loop_1_2
               ELSE IF (resp == 1) THEN
                  !                   action or conditional line
                  !                   see if any lines are part of a multi-line conditional
                  !                   and if so, apply action to all lines
                  CALL mlcchk(nrow, tbuff, cval)
               END IF
               key = srec
               brow = 1
               nrow = 0
               CALL getuci(i0, key, ucibf)
               donfg = 0
               85 prvrow = 0
               found = 0
               IF (ucibf(3:8) == "UVQUAN") THEN
                  IF (resp == 4 .AND. MXSPEC > nrow) THEN
                     !                       user defined variable quantity name
                     found = 1
                     nrow = nrow + 1
                     CALL carvar(i78, tbuff(1, nrow), i78, tbuf78)
                     ucibf(10:80) = tbuf78(8:78)
                     !                       put this record back to in-memory uci
                     CALL repuci(key, ucibf)
                  END IF
               ELSE IF (ucibf(3:8) == "DISTRB") THEN
                  IF (resp == 2 .AND. MXSPEC > nrow) THEN
                     !                       distribute action definition
                     found = 1
                     nrow = nrow + 1
                     CALL carvar(i78, tbuff(1, nrow), i78, tbuf78)
                     ucibf(9:80) = tbuf78(7:78)
                     !                       put this record back to in-memory uci
                     CALL repuci(key, ucibf)
                  END IF
               ELSE IF (ucibf(3:8) == "UVNAME") THEN
                  IF (resp == 3 .AND. MXSPEC > nrow) THEN
                     !                       user defined action name
                     found = 1
                     nrow = nrow + 1
                     CALL carvar(i78, tbuff(1, nrow), i78, tbuf78)
                     ucibf(11:80) = tbuf78(9:78)
                     !                       put this record back to in-memory uci
                     CALL repuci(key, ucibf)
                  END IF
                  key1 = key
                  !                     need to see if more lines go with this one
                  READ(ucibf(17:19), 99001) count
                  IF (count > 2) THEN
                     Loop_1_3: DO
                        !                       multiple lines make up this item
                        CALL getuci(i0, key, ucibf)
                        IF (resp == 3 .AND. MXSPEC > nrow) THEN
                           !                           user defined action name
                           cval(1, nrow + 1) = cval(1, nrow)
                           prvrow = prvrow + 1
                           nrow = nrow + 1
                        END IF
                        count = count - 2
                        IF (count <= 2) EXIT Loop_1_3
                     END DO Loop_1_3
                  END IF
               ELSE IF (resp == 1 .AND. MXSPEC > nrow) THEN
                  !                       old style action or conditional
                  found = 1
                  nrow = nrow + 1
               END IF

               !                   see if we want to copy, delete, or comment it
               IF (found == 1) THEN
                  !                     we found a record to check
                  IF (cval(1, nrow) == 2) THEN
                     Loop_1_4: DO
                        !                       user wants to drop this line
                        IF (totrow > 1) THEN
                           !                           okay to delete a line
                           CALL deluci(key)
                           totrow = totrow - 1
                           repflg = 1
                        ELSE
                           !                           deleting this line means deleting this block
                           CALL delblk(id)
                           CALL delkwd(id)
                           repflg = 0
                           donfg = 1
                           resp = 6
                        END IF
                        anorow = 0
                        IF (prvrow/=0) THEN
                           !                           need to do this for a previous row
                           prvrow = prvrow - 1
                           anorow = 1
                        END IF
                        IF (anorow/=1) EXIT Loop_1_4
                     END DO Loop_1_4
                  ELSE IF (cval(1, nrow) == 3) THEN
                     !                       user wants to copy this line
                     lkey = key
                     Loop_1_5: DO
                        repflg = 1
                        CALL putuci(ucibf, i1, key)
                        totrow = totrow + 1
                        anorow = 0
                        IF (prvrow/=0) THEN
                           !                           need to do this for a previous row
                           CALL preuci(lkey)
                           CALL preuci(lkey)
                           CALL getuci(i0, lkey, ucibf)
                           prvrow = prvrow - 1
                           anorow = 1
                        END IF
                        IF (anorow/=1) THEN
                           CALL getuci(i0, key, ucibf)
                           EXIT Loop_1_5
                        END IF
                     END DO Loop_1_5
                  ELSE IF (cval(1, nrow) == 4) THEN
                     !                       user wants to comment out this line
                     lkey = key
                     Loop_1_6: DO WHILE (totrow > 1)
                        !                         okay to comment a line
                        CALL comuci(lkey, ucibf)
                        CALL repuci(lkey, ucibf)
                        repflg = 1
                        anorow = 0
                        IF (prvrow/=0) THEN
                           !                           need to do this for a previous row
                           CALL preuci(lkey)
                           CALL preuci(lkey)
                           CALL getuci(i0, lkey, ucibf)
                           prvrow = prvrow - 1
                           anorow = 1
                        END IF
                        IF (anorow/=1) EXIT Loop_1_6
                     END DO Loop_1_6
                  ELSE IF (cval(1, nrow) == 5) THEN
                     !                       user wants to modify this line
                     repflg = 1
                     CALL zwnset(wndnam)
                     IF (resp == 1) THEN
                        !                         modify action line
                        CALL umspmd(Messfl, Sclu, wndnam, key)
                     ELSE IF (resp == 3) THEN
                        !                         modify name line
                        CALL umspna(Messfl, Sclu, wndnam, key1)
                        key = key1
                     END IF
                  ELSE IF (cval(1, nrow) == 6) THEN
                     !                       user wants to add a record
                     repflg = 1
                     CALL umspad(Messfl, Sclu, wndnam, key)
                     totrow = totrow + 1
                  END IF
               END IF
               IF (donfg == 0) CALL getuci(i0, key, ucibf)
               IF (key/=erec .AND. donfg == 0) GOTO 85
            END IF
         END IF
         IF (repflg == 1) GOTO 60
      END IF
      IF (resp/=5) GOTO 50

   ELSE
      !       no special actions records, tell user
      IF (lpth > 0) THEN
         !         path name available
         wndnam = "SPec-actions (" // Pthnam(1)(1:lpth) // "USp) Problem"
      ELSE
         !         no pathname
         wndnam = "SPec-actions (USp) Problem"
      END IF
      CALL zwnset(wndnam)
      sgrp = 41
      !       turn off 'Prev' command
      CALL zstcma(i4, i0)
      CALL addblk(Messfl, Sclu, sgrp, id, i1, srec, erec)
      !       turn on 'Prev' command
      CALL zstcma(i4, i1)
   END IF

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(i3)

END SUBROUTINE umspec


SUBROUTINE umspad(Messfl, Sclu, Wndnam, Key)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(48) :: Wndnam
   INTEGER :: Key
   !
   ! Local variable declarations
   !
   INTEGER :: i0, i1, i2, iret, sgrp
   INTEGER, DIMENSION(2) :: msel, opval
   CHARACTER(80) :: ucibf
   EXTERNAL getuci, preuci, putuci, q1edit, q1init, qgetop, qsetop, zwnset
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     add a special actions record (action or condition)

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - screen cluster number
   !     KEY    - key of current uci record
   !     WNDNAM - window name

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   !     do screen to specify which type to add and where
   CALL zwnset(Wndnam)
   sgrp = 39
   CALL q1init(Messfl, Sclu, sgrp)
   opval(1) = 1
   opval(2) = 1
   msel(1) = 1
   msel(2) = 1
   CALL qsetop(i2, i2, msel, msel, opval)
   CALL q1edit(iret)
   IF (iret == 1) THEN
      !       user wants to continue
      CALL qgetop(i2, opval)
      IF (opval(1) == 1) THEN
         !         if condition
         ucibf = "IF     THEN"
      ELSE IF (opval(1) == 2) THEN
         !         else condition
         ucibf = "ELSE"
      ELSE IF (opval(1) == 3) THEN
         !         else if condition
         ucibf = "ELSE IF     THEN"
      ELSE IF (opval(1) == 4) THEN
         !         end if condition
         ucibf = "END IF"
      ELSE IF (opval(1) == 5) THEN
         !         action line
         ucibf = " "
      END IF
      IF (opval(2) == 1) THEN
         !         add before
         CALL preuci(Key)
         !         put this record after the previous one
         CALL putuci(ucibf, i1, Key)
         !         go ahead two records
         CALL getuci(i0, Key, ucibf)
         CALL getuci(i0, Key, ucibf)
      ELSE IF (opval(2) == 2) THEN
         !         add after
         CALL putuci(ucibf, i1, Key)
         CALL getuci(i0, Key, ucibf)
      END IF
   END IF

END SUBROUTINE umspad


SUBROUTINE mlcchk(Nrow, Tbuff, Cval)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nrow
   CHARACTER(1), DIMENSION(78, Nrow) :: Tbuff
   INTEGER, INTENT(INOUT), DIMENSION(1, Nrow) :: Cval
   !
   ! Local variable declarations
   !
   INTEGER :: action, buflen, cend, cstart, i, i78, i80, itmtyp, j, pos, stword
   CHARACTER(10) :: citem
   INTEGER, EXTERNAL :: cknblv, lenstr
   CHARACTER(78) :: tbuf78
   CHARACTER(80) :: ucibf
   EXTERNAL carvar, spitem
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     check to see if records are part of a multi-line condition,
   !     if so make all actions for this condition the same

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NROW   - number of rows of action/condition records
   !     TBUFF  - array of character strings for each record
   !     CVAL   - array of actions entered for each record

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i78 = 78
   i80 = 80

   i = 0
   Loop_1_2: DO
      i = i + 1
      !       check all rows
      CALL carvar(i78, Tbuff(1, i), i78, tbuf78)
      ucibf = tbuf78(4:78) // "     "

      stword = cknblv(i80, ucibf)
      !         set dummy stword on blank line
      IF (stword < 1) stword = 1
      cstart = 0
      cend = 0
      IF (ucibf(stword:stword + 2) == "IF ") THEN
         !         if condition
         pos = stword + 3
         cstart = i
      ELSE IF (ucibf(stword:stword + 7) == "ELSE IF ") THEN
         !         else if condition
         pos = stword + 8
         cstart = i
      END IF
      IF (cstart > 0) THEN
         !         we have found the start of a condition, look for end
         buflen = lenstr(i80, ucibf)
         Loop_2_1: DO
            !         begin do-until loop on items
            IF (pos <= buflen) THEN
               !             more to do on this line
               !             get next item
               CALL spitem(ucibf, buflen, pos, citem, itmtyp)
               !               found delimeter
               IF (itmtyp == 11) cend = i
            ELSE
               !             need to get next line
               i = i + 1
               CALL carvar(i78, Tbuff(1, i), i78, tbuf78)
               ucibf = tbuf78 // "  "
               stword = cknblv(i80, ucibf)
               !               set dummy stword on blank line
               IF (stword < 1) stword = 1
               buflen = lenstr(i80, ucibf)
               pos = stword
            END IF
            IF (cend/=0) THEN
               !         found end of this conditional
               IF (cend > cstart) THEN
                  !           have to do some checking
                  action = 0
                  DO j = cstart, cend
                     !               remember that an action is wanted for this row
                     IF (Cval(1, j) == 2 .OR. Cval(1, j) == 3 .OR. Cval(1, j) == 4) action = &
                           Cval(1, j)
                  END DO
                  IF (action/=0) THEN
                     DO j = cstart, cend
                        !               set all rows to this action
                        Cval(1, j) = action
                     END DO
                  END IF
               END IF
               EXIT Loop_2_1
            END IF
         END DO Loop_2_1
      END IF
      IF (i >= Nrow) EXIT Loop_1_2
   END DO Loop_1_2

END SUBROUTINE mlcchk


SUBROUTINE umspmd(Messfl, Sclu, Wndnam, Key)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MXCOND = 10
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(48) :: Wndnam
   INTEGER :: Key
   !
   ! Local variable declarations
   !
   INTEGER :: blkcnt, buflen, cexist, cnum, donefg, errcod, i, i0, i1, i10, i2, i4, id, indent, &
         & ipos, iret, itmtyp, j, lcnt, lkey, lused, p1cnt, p2cnt, pos, q1cnt, retflg, sgrp, &
         & spcnt, stwor2, stword, tlen
   CHARACTER(1) :: blnk
   CHARACTER(1), DIMENSION(3) :: cactcd
   CHARACTER(1), DIMENSION(10) :: cacval
   CHARACTER(1), DIMENSION(2) :: cdtcod, crtcod
   CHARACTER(10) :: citem
   INTEGER, EXTERNAL :: cknblv, lenstr
   INTEGER, DIMENSION(10) :: clen
   CHARACTER(4), DIMENSION(MXCOND) :: comp, logi
   CHARACTER(1), DIMENSION(6) :: coptyp, cvname
   CHARACTER(1), DIMENSION(34, MXCOND) :: ctxt
   CHARACTER(34) :: ctxt34, tmp34
   INTEGER, DIMENSION(1, MXCOND) :: cval
   CHARACTER(1), DIMENSION(3, 3) :: cvsub
   INTEGER, DIMENSION(16) :: ival
   INTEGER, DIMENSION(1) :: msel, opval
   CHARACTER(1), DIMENSION(MXCOND, 3) :: p1, p2
   CHARACTER(10), DIMENSION(MXCOND, 2) :: quan1
   CHARACTER(1), DIMENSION(38) :: txt
   CHARACTER(80) :: ucibf
   EXTERNAL carvar, cvarar, deluci, getind, getuci, lftstr, preuci, prntxt, putucx, q1edit, &
         & q1init, q2edit, q2gctb, q2gtco, q2init, q2sctb, q2stco, qgetct, qgeti, qgetop, qsetct, &
         & qseti, qsetop, repucx, spitem, zipc, zwnset
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     modify a special actions record (action or condition)

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - screen cluster number
   !     KEY    - key to this line of uci file
   !     WNDNAM - window name

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(coptyp, txt(1)), (cdtcod, txt(7)), (cvname, txt(9)), (cvsub, txt(15)), &
         & (cactcd, txt(24)), (cacval, txt(27)), (crtcod, txt(37))

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   blnk = " "
   i0 = 0
   i1 = 1
   i2 = 2
   i4 = 4
   i10 = 10
   !     find first word to check if free-form conditional line
   lkey = Key
   CALL preuci(lkey)
   CALL getuci(i0, lkey, ucibf)
   CALL getind(lkey, indent)
   lused = 1
   i = 80
   stword = cknblv(i, ucibf)
   !       set dummy stword on blank line
   IF (stword < 1) stword = 1
   IF ((ucibf(stword:stword + 2) == "IF ") .OR. (ucibf(stword:stword + 3) == "ELSE") .OR. &
         & (ucibf(stword:stword + 5) == "END IF")) THEN
      !       this is a condition line
      CALL zwnset(Wndnam)
      sgrp = 46
      CALL q1init(Messfl, Sclu, sgrp)
      ival(1) = indent + stword
      !       determine which type
      IF (ucibf(stword:stword + 2) == "IF ") THEN
         !         if condition
         opval(1) = 1
         cexist = 1
         pos = stword + 3
      ELSE IF (ucibf(stword:stword + 7) == "ELSE IF ") THEN
         !         else if condition
         opval(1) = 3
         cexist = 1
         pos = stword + 8
      ELSE IF (ucibf(stword:stword + 3) == "ELSE") THEN
         !         else condition
         opval(1) = 2
         cexist = 0
      ELSE IF (ucibf(stword:stword + 5) == "END IF") THEN
         !         end if condition
         opval(1) = 4
         cexist = 0
      END IF
      msel(1) = 1
      CALL qsetop(i1, i1, msel, msel, opval)
      i = 1
      CALL qseti(i, ival)
      CALL q1edit(iret)
      IF (iret == 1) THEN
         !         user wants to continue
         CALL qgetop(i1, opval)
         i = 1
         CALL qgeti(i, ival)
         indent = ival(1) - stword
         IF (cexist == 1) THEN
            !           some conditions exist, need to parse out rest of line
            i = 80
            buflen = lenstr(i, ucibf)
            donefg = 0
            spcnt = 1
            p1cnt = 1
            p2cnt = 1
            i = 30
            CALL zipc(i, blnk, p1)
            CALL zipc(i, blnk, p2)
            q1cnt = 1
            !           begin do-until loop on items
            10 IF (pos <= buflen) THEN
               !               more to do on this line
               !               get next item
               CALL spitem(ucibf, buflen, pos, citem, itmtyp)
               !               process item by code
               SELECT CASE (itmtyp)
               CASE (1)
               CASE (2)
               CASE (3)
               CASE (4)
                  GOTO 15
               CASE (5)
                  GOTO 15
               CASE (6)
                  GOTO 15
               CASE (7)
                  !                 quantity
                  quan1(spcnt, q1cnt) = citem
                  q1cnt = q1cnt + 1
                  GOTO 30
               CASE (8)
                  !                 comparison operator
                  comp(spcnt) = citem(1:4)
                  !                 initialize logical operator as well
                  logi(spcnt) = "    "
                  GOTO 30
               CASE (9)
                  GOTO 20
               CASE (10)
                  GOTO 20
               CASE (11)
                  !                 delimiter found
                  donefg = 1
                  GOTO 30
               END SELECT
               !                 left parenthesis
               p1(spcnt, p1cnt) = citem(1:1)
               p1cnt = p1cnt + 1
               GOTO 30
               !                 right parenthesis
               15 p2(spcnt, p2cnt) = citem(1:1)
               p2cnt = p2cnt + 1
               GOTO 30
               !                 logical operator
               20 logi(spcnt) = citem(1:4)
               spcnt = spcnt + 1
               !                 start counts over for new conditional
               p1cnt = 1
               p2cnt = 1
               q1cnt = 1
               !               end computed goto
            ELSE
               !               need to get next line
               CALL getuci(i0, lkey, ucibf)
               i = 80
               stwor2 = cknblv(i, ucibf)
               !                 set dummy stword on blank line
               IF (stwor2 < 1) stwor2 = 1
               buflen = lenstr(i, ucibf)
               pos = stwor2
               lused = lused + 1
            END IF
            !           end of do-until loop on items
            30 IF (donefg == 0) GOTO 10
         ELSE IF (cexist == 0) THEN
            !           no conditions exist yet, fill in a dummy
            p1(1, 1) = "B"
            p1(1, 2) = "B"
            p1(1, 3) = "B"
            p2(1, 1) = "B"
            p2(1, 2) = "B"
            p2(1, 3) = "B"
            quan1(1, 1) = "          "
            quan1(1, 2) = "          "
            comp(1) = "    "
            logi(1) = "    "
            spcnt = 1
            lused = 1
         END IF
         IF (opval(1) == 1 .OR. opval(1) == 3) THEN
            !           if or else if condition wanted
            !           set values for character fields
            cnum = 10
            clen(1) = 1
            clen(2) = 1
            clen(3) = 1
            clen(4) = 10
            clen(5) = 4
            clen(6) = 10
            clen(7) = 1
            clen(8) = 1
            clen(9) = 1
            clen(10) = 4
            tlen = 34
            DO i = 1, spcnt
               !             fill in character buffer for each row setting defaults
               DO j = 1, 3
                  IF (p1(i, j) == " ") THEN
                     ctxt(j, i) = "B"
                  ELSE
                     ctxt(j, i) = p1(i, j)
                  END IF
               END DO
               DO j = 1, 3
                  IF (p2(i, j) == " ") THEN
                     ctxt(j + 27, i) = "B"
                  ELSE
                     ctxt(j + 27, i) = p2(i, j)
                  END IF
               END DO
               CALL cvarar(i10, quan1(i, 1), i10, ctxt(4, i))
               CALL cvarar(i4, comp(i), i4, ctxt(14, i))
               CALL cvarar(i10, quan1(i, 2), i10, ctxt(18, i))
               IF (logi(i) == "    ") logi(i) = "BLNK"
               CALL cvarar(i4, logi(i), i4, ctxt(31, i))
               cval(1, i) = 1
            END DO

            !             return here if error in entering conditions
            40 errcod = 0
            !               return here while looking at each action
            !               do screen to edit fields
            50 CALL zwnset(Wndnam)
            sgrp = 47
            CALL q2init(Messfl, Sclu, sgrp)
            CALL q2sctb(cnum, clen, tlen, i2, spcnt, ctxt)
            CALL q2stco(i1, spcnt, cval)
            CALL q2edit(spcnt, iret)
            IF (iret == 1) THEN
               !                 user wants to continue
               CALL q2gctb(cnum, clen, tlen, i2, spcnt, ctxt)
               CALL q2gtco(i1, spcnt, cval)
               retflg = 0
               i = 1
               Loop_1_2: DO
                  !                   check each condition for action desired
                  IF (cval(1, i) == 2) THEN
                     !                     drop this condition
                     retflg = 1
                     IF (spcnt <= 1) THEN
                        !                       can't drop if only one, tell user
                        sgrp = 38
                        CALL zwnset(Wndnam)
                        CALL prntxt(Messfl, Sclu, sgrp)
                        i = i + 1
                     ELSE
                        !                       drop this condition
                        spcnt = spcnt - 1
                        IF (spcnt >= i) THEN
                           !                         there are more lines to follow, move up
                           DO id = i, spcnt
                              cval(1, id) = cval(1, id + 1)
                              DO j = 1, 34
                                 ctxt(j, id) = ctxt(j, id + 1)
                              END DO
                           END DO
                        END IF
                     END IF
                  ELSE IF (cval(1, i) == 3) THEN
                     !                     want to copy this condition
                     spcnt = spcnt + 1
                     cval(1, i) = 1
                     IF (spcnt <= MXCOND) THEN
                        !                       room for a new condition
                        id = spcnt
                        Loop_2_1: DO
                           !                         move conditions after this one down
                           cval(1, id) = cval(1, id - 1)
                           DO j = 1, 34
                              ctxt(j, id) = ctxt(j, id - 1)
                           END DO
                           id = id - 1
                           IF (id == i) THEN
                              cval(1, i + 1) = 1
                              EXIT Loop_2_1
                           END IF
                        END DO Loop_2_1
                     END IF
                     retflg = 1
                     i = i + 1
                  ELSE
                     !                     look at the next condition
                     i = i + 1
                  END IF
                  IF (i > spcnt) EXIT Loop_1_2
               END DO Loop_1_2
            END IF
            IF (iret == 1 .AND. retflg == 1) GOTO 50

            IF (iret == 1) THEN
               !               user accepted
               DO j = 1, spcnt
                  !                 check for errors
                  i = 34
                  CALL carvar(i, ctxt(1, j), i, ctxt34)
                  !                   error, on last condition cannot have 'or' or 'and'
                  IF (j == spcnt .AND. ctxt34(31:34)/="BLNK") errcod = 2
                  !                   this is an error, can only have blank on last condition
                  IF (ctxt34(31:34) == "BLNK" .AND. j/=spcnt) errcod = 1
               END DO
               IF (errcod == 0) THEN
                  !                 put conditionals back
                  IF (opval(1) == 1) THEN
                     !                   if condition
                     ucibf = " "
                     ucibf(stword:stword + 2) = "IF "
                     ipos = stword + 3
                  ELSE IF (opval(1) == 3) THEN
                     !                   else if condition
                     ucibf = " "
                     ucibf(stword:stword + 6) = "ELSE IF "
                     ipos = stword + 8
                  END IF
                  lkey = Key
                  lcnt = 1
                  DO j = 1, spcnt
                     !                   put to uci buffer each conditional
                     i = 34
                     CALL carvar(i, ctxt(1, j), i, ctxt34)
                     !                   remove default blanks
                     blkcnt = 0
                     !                     error, on last condition cannot have 'or' or 'and'
                     IF (j == spcnt .AND. ctxt34(31:34)/="BLNK") errcod = 2
                     IF (ctxt34(31:34) == "BLNK") THEN
                        ctxt34(31:34) = "    "
                        blkcnt = blkcnt + 4
                        !                       this is an error, can only have blank on last
                        ! condition
                        IF (j/=spcnt) errcod = 1
                     END IF
                     IF (ctxt34(30:30) == "B") THEN
                        tmp34 = ctxt34
                        ctxt34(30:34) = tmp34(31:34) // " "
                        blkcnt = blkcnt + 1
                     END IF
                     IF (ctxt34(29:29) == "B") THEN
                        tmp34 = ctxt34
                        ctxt34(29:34) = tmp34(30:34) // " "
                        blkcnt = blkcnt + 1
                     END IF
                     IF (ctxt34(28:28) == "B") THEN
                        tmp34 = ctxt34
                        ctxt34(28:34) = tmp34(29:34) // " "
                        blkcnt = blkcnt + 1
                     END IF
                     IF (ctxt34(3:3) == "B") THEN
                        tmp34 = ctxt34
                        ctxt34(3:34) = tmp34(4:34) // " "
                        blkcnt = blkcnt + 1
                     END IF
                     IF (ctxt34(2:2) == "B") THEN
                        tmp34 = ctxt34
                        ctxt34(2:34) = tmp34(3:34) // " "
                        blkcnt = blkcnt + 1
                     END IF
                     IF (ctxt34(1:1) == "B") THEN
                        tmp34 = ctxt34
                        ctxt34(1:34) = tmp34(2:34) // " "
                        blkcnt = blkcnt + 1
                     END IF
                     IF (ipos + 34 < 74) THEN
                        !                     room to add on this record
                        ucibf(ipos:ipos + 34) = ctxt34
                     ELSE
                        !                     filled this line, save it
                        IF (lcnt < lused) THEN
                           !                       can replace existing line
                           CALL repucx(lkey, ucibf, indent)
                           CALL getuci(i0, lkey, ucibf)
                        ELSE IF (lcnt == lused) THEN
                           !                       can replace existing line
                           CALL repucx(lkey, ucibf, indent)
                        ELSE
                           !                       this is a new line
                           CALL putucx(ucibf, i1, lkey, indent)
                           CALL getuci(i0, lkey, ucibf)
                        END IF
                        ucibf = " "
                        ipos = 4
                        ucibf(ipos:ipos + 34) = ctxt34
                        lcnt = lcnt + 1
                     END IF
                     ipos = ipos + 34 - blkcnt
                  END DO
                  !                 need a 'then'
                  ucibf(ipos + 1:ipos + 5) = " THEN"
                  IF (lcnt <= lused) THEN
                     !                   can replace existing line
                     CALL repucx(lkey, ucibf, indent)
                  ELSE
                     !                   this is a new line
                     CALL putucx(ucibf, i1, lkey, indent)
                  END IF
                  IF (lcnt < lused) THEN
                     !                   want to remove remaining lines
                     DO i = lcnt + 1, lused
                        !                     get the next record and drop it
                        CALL getuci(i0, lkey, ucibf)
                        CALL deluci(lkey)
                     END DO
                  END IF
               ELSE IF (errcod == 1) THEN
                  !                 can only have blnk on last condition
                  sgrp = 51
                  CALL zwnset(Wndnam)
                  CALL prntxt(Messfl, Sclu, sgrp)
               ELSE IF (errcod == 2) THEN
                  !                 cannot have blnk on non-last condition
                  sgrp = 52
                  CALL zwnset(Wndnam)
                  CALL prntxt(Messfl, Sclu, sgrp)
               END IF
            END IF
            IF (errcod/=0) GOTO 40
         ELSE IF (opval(1) == 2) THEN
            !           else condition
            ucibf(stword:stword + 3) = "ELSE"
            ucibf(stword + 4:80) = " "
            CALL repucx(Key, ucibf, indent)
         ELSE IF (opval(1) == 4) THEN
            !           end if condition
            ucibf(stword:stword + 5) = "END IF"
            ucibf(stword + 6:80) = " "
            CALL repucx(Key, ucibf, indent)
         END IF
         IF ((opval(1) == 4 .OR. opval(1) == 2) .AND. lused > 1) THEN
            !           want to remove remaining lines
            DO i = 2, lused
               !             get the next record and drop it
               CALL getuci(i0, lkey, ucibf)
               CALL deluci(lkey)
            END DO
         END IF
      END IF
   ELSE
      !       this is an action line
      ival(1) = indent + 3
      txt(35) = " "
      READ(ucibf, 99001, ERR=100) coptyp, ival(2), ival(3), cdtcod, (ival(i), i = 4, 11), cvname, &
            & cvsub, cactcd, cacval, crtcod, ival(15), ival(16)

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(2X, 6A1, i3, i4, 2A1, i3, i4, 4(1X, i2), 2I2, 2X, 6A1, 3(3A1), 3A1, 10A1, 1X, &
            2A1, &
            & 1X, 2I3)
      i = 3
      CALL lftstr(i, cactcd)
      sgrp = 45
      CALL q1init(Messfl, Sclu, sgrp)
      !       determine if dated
      IF (ival(5) > 0 .AND. ival(5) < 32768) THEN
         !         yes, dated special action
         opval(1) = 1
      ELSE
         !         no, undated special action
         opval(1) = 2
      END IF
      msel(1) = 1
      CALL qsetop(i1, i1, msel, msel, opval)
      i = 16
      CALL qseti(i, ival)
      i = 9
      clen(1) = 6
      clen(2) = 2
      clen(3) = 6
      clen(4) = 3
      clen(5) = 3
      clen(6) = 3
      clen(7) = 3
      clen(8) = 10
      clen(9) = 2
      tlen = 38
      CALL qsetct(i, clen, tlen, txt)
      CALL q1edit(iret)
      IF (iret == 1) THEN
         !         user wants to continue
         i = 16
         CALL qgeti(i, ival)
         i = 9
         CALL qgetct(i, clen, tlen, txt)
         CALL qgetop(i1, opval)
         indent = ival(1) - 3
         IF (opval(1) == 1) THEN
            !           dated special action
            WRITE(ucibf, 99002) coptyp, ival(2), ival(3), cdtcod, (ival(i), i = 4, 11), cvname, &
                  & cvsub, cactcd, cacval, crtcod, ival(15), ival(16)

            !     + + + OUTPUT FORMATS + + +
            99002 FORMAT(2X, 6A1, i3, i4, 2A1, i3, i4, 4(1X, i2), 2I2, 2X, 6A1, 3(3A1), 3A1, 10A1, &
                  1X, &
                  & 2A1, 1X, 2I3)
         ELSE IF (opval(1) == 2) THEN
            !           undated special action
            WRITE(ucibf, 99003) coptyp, ival(2), ival(3), ival(11), cvname, cvsub, cactcd, cacval
            99003 FORMAT(2X, 6A1, i3, i4, 23X, i2, 2X, 6A1, 3(3A1), 3A1, 10A1, 10X)
         END IF
         CALL repucx(Key, ucibf, indent)
      END IF
      RETURN
      !       error in reading record, may be secondary line of conditional
      100 sgrp = 53
      CALL zwnset(Wndnam)
      CALL prntxt(Messfl, Sclu, sgrp)
   END IF

END SUBROUTINE umspmd


SUBROUTINE umspna(Messfl, Sclu, Wndnam, Key)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MXUDNL = 10
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(48) :: Wndnam
   INTEGER, INTENT(IN) :: Key
   !
   ! Local variable declarations
   !
   CHARACTER(4), DIMENSION(MXUDNL) :: acode
   INTEGER, DIMENSION(10) :: clen
   INTEGER :: count, i, i0, i1, i2, i3, i4, i5, i6, i80, id, indent, iret, j, lcnt, lkey, lused, &
         & remain, retflg, sgrp, tlen
   CHARACTER(3), DIMENSION(3, MXUDNL) :: csub
   CHARACTER(1), DIMENSION(19, MXUDNL) :: ctxt
   INTEGER, DIMENSION(1, MXUDNL) :: cval
   REAL, DIMENSION(MXUDNL) :: rval
   CHARACTER(1) :: space
   CHARACTER(80) :: ucibf
   CHARACTER(1), DIMENSION(80) :: ucibf1
   CHARACTER(6) :: udname
   CHARACTER(6), DIMENSION(MXUDNL) :: vname
   EXTERNAL carvar, chrins, cvarar, deluci, getind, getuci, preuci, prntxt, putuci, q2edit, &
         & q2gctb, q2getr, q2gtco, q2init, q2sctb, q2setr, q2stco, repuci, repucx, rhtstr, zwnset
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     modify a special actions record for user defined name

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - screen cluster number
   !     KEY    - key to this line of uci file
   !     WNDNAM - window name

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(ucibf, ucibf1)

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   i3 = 3
   i4 = 4
   i5 = 5
   i6 = 6
   i80 = 80
   space = " "

   !     get this record
   lkey = Key
   CALL preuci(lkey)
   CALL getuci(i0, lkey, ucibf)

   !     see how many varaibles associated with this name
   READ(ucibf(11:19), 99003, ERR=200) udname, count
   99003 FORMAT(a6, i3)
   remain = count

   !     fill arrays for each user-defined name
   i = 0
   lused = 0
   Loop_1_1: DO
      IF (remain >= 2) THEN
         i = i + 2
         READ(ucibf, 99001, ERR=200) vname(i - 1), (csub(j, i - 1), j = 1, 3), rval(i - 1), acode(i&
               - 1), &
               & vname(i), (csub(j, i), j = 1, 3), rval(i), acode(i)

         !     + + + INPUT FORMATS + + +
         99001 FORMAT(20X, a6, 3A3, 1X, f5.3, 1X, a4, 4X, a6, 3A3, 1X, f5.3, 1X, a4)
         cval(1, i) = 1
         cval(1, i - 1) = 1
         lused = lused + 1
         remain = remain - 2
      ELSE IF (remain == 1) THEN
         i = i + 1
         READ(ucibf, 99002, ERR=200) vname(i), (csub(j, i), j = 1, 3), rval(i), acode(i)
         99002 FORMAT(20X, a6, 3A3, 1X, f5.3, 1X, a4)
         cval(1, i) = 1
         lused = lused + 1
         remain = remain - 1
      END IF
      IF (remain > 0) THEN
         !         get next line
         CALL getuci(i0, lkey, ucibf)
         CALL getind(lkey, indent)
         IF (indent > 0) THEN
            !           reinsert indentation for continuation line
            DO j = 1, indent
               CALL chrins(i80, i3, space, ucibf1)
            END DO
            !           replace line with correct format
            CALL repucx(lkey, ucibf, i0)
         END IF
      END IF
      IF (remain <= 0) EXIT Loop_1_1
   END DO Loop_1_1

   !       return here while looking at each action
   !       do screen to edit fields
   100 CALL zwnset(Wndnam)
   sgrp = 54
   CALL q2init(Messfl, Sclu, sgrp)
   CALL q2stco(i1, count, cval)
   clen(1) = 6
   clen(2) = 3
   clen(3) = 3
   clen(4) = 3
   clen(5) = 4
   tlen = 19
   DO i = 1, count
      CALL cvarar(i6, vname(i), i6, ctxt(1, i))
      CALL cvarar(i3, csub(1, i), i3, ctxt(7, i))
      CALL cvarar(i3, csub(2, i), i3, ctxt(10, i))
      CALL cvarar(i3, csub(3, i), i3, ctxt(13, i))
      CALL cvarar(i4, acode(i), i4, ctxt(16, i))
   END DO
   CALL q2sctb(i5, clen, tlen, i2, count, ctxt)
   CALL q2setr(i1, count, rval)
   CALL q2edit(count, iret)
   IF (iret == 1) THEN
      !         user wants to continue
      CALL q2gctb(i5, clen, tlen, i2, count, ctxt)
      CALL q2getr(i1, count, rval)
      DO i = 1, count
         CALL carvar(i6, ctxt(1, i), i6, vname(i))
         CALL carvar(i3, ctxt(7, i), i3, csub(1, i))
         CALL rhtstr(i3, csub(1, i))
         CALL carvar(i3, ctxt(10, i), i3, csub(2, i))
         CALL rhtstr(i3, csub(2, i))
         CALL carvar(i3, ctxt(13, i), i3, csub(3, i))
         CALL rhtstr(i3, csub(3, i))
         CALL carvar(i4, ctxt(16, i), i4, acode(i))
      END DO
      CALL q2gtco(i1, count, cval)

      retflg = 0
      i = 1
      Loop_1_3: DO
         !           check each line for action desired
         IF (cval(1, i) == 2) THEN
            !             drop this name
            retflg = 1
            IF (count <= 1) THEN
               !               can't drop if only one, tell user
               sgrp = 57
               CALL zwnset(Wndnam)
               CALL prntxt(Messfl, Sclu, sgrp)
               i = i + 1
            ELSE
               !               drop this name
               count = count - 1
               IF (count >= i) THEN
                  !                 there are more lines to follow, move up
                  DO id = i, count
                     cval(1, id) = cval(1, id + 1)
                     vname(id) = vname(id + 1)
                     csub(1, id) = csub(1, id + 1)
                     csub(2, id) = csub(2, id + 1)
                     csub(3, id) = csub(3, id + 1)
                     rval(id) = rval(id + 1)
                     acode(id) = acode(id + 1)
                  END DO
               END IF
            END IF
         ELSE IF (cval(1, i) == 3) THEN
            !             want to copy this name
            count = count + 1
            cval(1, i) = 1
            IF (count <= MXUDNL) THEN
               !               room for a new name
               id = count
               Loop_2_2: DO
                  !                 move names after this one down
                  cval(1, id) = cval(1, id - 1)
                  vname(id) = vname(id - 1)
                  csub(1, id) = csub(1, id - 1)
                  csub(2, id) = csub(2, id - 1)
                  csub(3, id) = csub(3, id - 1)
                  rval(id) = rval(id - 1)
                  acode(id) = acode(id - 1)
                  id = id - 1
                  IF (id == i) THEN
                     cval(1, i + 1) = 1
                     EXIT Loop_2_2
                  END IF
               END DO Loop_2_2
            END IF
            retflg = 1
            i = i + 1
         ELSE
            !             look at the next condition
            i = i + 1
         END IF
         IF (i > count) EXIT Loop_1_3
      END DO Loop_1_3
   END IF
   IF (iret == 1 .AND. retflg == 1) GOTO 100

   IF (iret == 1) THEN
      !       user accepted, put names back
      lkey = Key
      lcnt = 0
      remain = count
      i = 0
      Loop_1_4: DO
         !         put to uci buffer each name
         IF (remain >= 2) THEN
            i = i + 2
            ucibf = " "
            IF (lcnt == 0) THEN
               !             first time to write this
               WRITE(ucibf, 99007) udname, count, vname(i - 1), csub(1, i - 1), csub(2, i - 1), &
                     & csub(3, i - 1), rval(i - 1), acode(i - 1), vname(i), csub(1, i), &
                     & csub(2, i), csub(3, i), rval(i), acode(i)
               99007 FORMAT("  UVNAME", 2X, a6, i3, 1X, a6, 3A3, 1X, f5.3, 1X, a4, 4X, a6, 3A3, 1X,&
                     & f5.3, 1X, a4)
            ELSE
               WRITE(ucibf, 99004) vname(i - 1), csub(1, i - 1), csub(2, i - 1), csub(3, i - 1), &
                     & rval(i - 1), acode(i - 1), vname(i), csub(1, i), csub(2, i), &
                     & csub(3, i), rval(i), acode(i)

               !     + + + OUTPUT FORMATS + + +
               99004 FORMAT(20X, a6, 3A3, 1X, f5.3, 1X, a4, 4X, a6, 3A3, 1X, f5.3, 1X, a4)
            END IF
            remain = remain - 2
            lcnt = lcnt + 1
            IF (lcnt < lused) THEN
               !             can replace existing line
               CALL repuci(lkey, ucibf)
               CALL getuci(i0, lkey, ucibf)
            ELSE IF (lcnt == lused) THEN
               !             can replace existing line
               CALL repuci(lkey, ucibf)
            ELSE
               !             this is a new line
               CALL putuci(ucibf, i1, lkey)
               CALL getuci(i0, lkey, ucibf)
            END IF
         ELSE
            i = i + 1
            ucibf = " "
            IF (lcnt == 0) THEN
               !             first time to write this
               WRITE(ucibf, 99006) udname, count, vname(i), csub(1, i), csub(2, i), csub(3, i), &
                     & rval(i), acode(i)
               99006 FORMAT("  UVNAME", 2X, a6, i3, 1X, a6, 3A3, 1X, f5.3, 1X, a4)
            ELSE
               WRITE(ucibf, 99005) vname(i), csub(1, i), csub(2, i), csub(3, i), rval(i), &
                     & acode(i)
               99005 FORMAT(20X, a6, 3A3, 1X, f5.3, 1X, a4)
            END IF
            remain = remain - 1
            lcnt = lcnt + 1
            IF (lcnt < lused) THEN
               !             can replace existing line
               CALL repuci(lkey, ucibf)
               CALL getuci(i0, lkey, ucibf)
            ELSE IF (lcnt == lused) THEN
               !             can replace existing line
               CALL repuci(lkey, ucibf)
            ELSE
               !             this is a new line
               CALL putuci(ucibf, i1, lkey)
               CALL getuci(i0, lkey, ucibf)
            END IF
         END IF
         IF (remain <= 0) THEN

            IF (lcnt < lused) THEN
               !         want to remove remaining lines
               DO i = lcnt + 1, lused
                  !           drop this record, get the next record
                  CALL deluci(lkey)
                  CALL getuci(i0, lkey, ucibf)
               END DO
            END IF
            EXIT Loop_1_4
         END IF
      END DO Loop_1_4
   END IF

   RETURN
   !     error in reading record, may be secondary line of conditional
   200 sgrp = 56
   CALL zwnset(Wndnam)
   CALL prntxt(Messfl, Sclu, sgrp)

END SUBROUTINE umspna


SUBROUTINE ummltb(Messfl, Sclu, Pthnam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(8), DIMENSION(1) :: Pthnam
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: blnk
   INTEGER :: brow, erec, i, i0, i1, i3, i4, i78, i80, i9, id, iret, j, key, lpth, nrow, rptflg, &
         & savkey, sgrp, srec, tabno, tmpkey, totrow
   CHARACTER(1), DIMENSION(3), SAVE :: cend
   CHARACTER(1), DIMENSION(9), SAVE :: cmass
   CHARACTER(1), DIMENSION(4, 50) :: cmlnos
   INTEGER, DIMENSION(1) :: cmlt, ilen, mcnt
   INTEGER, DIMENSION(1, 100) :: cval
   CHARACTER(1), DIMENSION(80) :: ibuf1
   INTEGER, DIMENSION(50, 3) :: mltbid
   INTEGER, EXTERNAL :: strfnd, zlntxt
   CHARACTER(78) :: tbuf78
   CHARACTER(1), DIMENSION(78, 1) :: tbuff
   CHARACTER(80) :: tmpbf, ucibf
   CHARACTER(48) :: wndnam
   EXTERNAL carvar, comuci, cvarar, deluci, getse, getuci, intchr, prntxt, putuci, q1edit, q1init, &
         & q2edit, q2gtco, q2init, qgetco, qgtbfb, qscstv, qsetco, qstbfb, repuci, zipc, zwnset, &
         & zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Modify parameter tables for MASS-LINK from UCI file.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     PTHNAM - character string of path of options selected to get here

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA cend/"E", "N", "D"/
   DATA cmass/"M", "A", "S", "S", "-", "L", "I", "N", "K"/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i3 = 3
   i4 = 4
   i9 = 9
   i78 = 78
   i80 = 80
   blnk = " "

   !     set prefix to window names
   CALL zwnsop(i1, Pthnam(1))
   !     length of path name
   lpth = zlntxt(Pthnam(1))

   !     need to do intermediate screen to specify mass-link table
   id = 11
   CALL getse(id, i1, srec, erec)
   IF (srec > 0) THEN
      !       at least one mass-link table exists
      key = srec
      mcnt(1) = 0
      Loop_1_3: DO
         !         look at records in in-memory uci for start and end of table
         savkey = key
         CALL getuci(i0, key, ucibf)
         CALL cvarar(i80, ucibf, i80, ibuf1)
         IF (strfnd(i9, ibuf1(3), i9, cmass) > 0) THEN
            !           found beginning of a mass-link table
            mcnt(1) = mcnt(1) + 1
            READ(ucibf, 99001) mltbid(mcnt(1), 1)

            !     + + + INPUT FORMATS + + +
            99001 FORMAT(12X, i8)
            mltbid(mcnt(1), 2) = savkey
         ELSE IF (strfnd(i3, ibuf1(3), i3, cend) > 0) THEN
            !           found end of block, so done
            mltbid(mcnt(1), 3) = savkey
         END IF
         !         look ahead one record for end of block
         tmpkey = key
         CALL getuci(i0, tmpkey, tmpbf)
         IF (tmpkey == erec) THEN
            !       now we know start and end of each mass link
            CALL zipc(4 * 50, blnk, cmlnos)
            IF (mcnt(1) > 0) THEN
               !         at least one m-l table has been specified, proceed
               sgrp = 202
               CALL q1init(Messfl, Sclu, sgrp)
               DO i = 1, mcnt(1)
                  !           fill in character buffer of valid mass-link ids
                  CALL intchr(mltbid(i, 1), i4, i1, j, cmlnos(1, i))
               END DO
               ilen(1) = 4
               CALL qscstv(i1, i1, i1, mcnt, ilen, ilen(1) * 4, cmlnos)
               i = 3
               cmlt(1) = 1
               CALL qsetco(i1, cmlt)
               IF (lpth > 0) THEN
                  !           path name available
                  wndnam = "MAss-Link (" // Pthnam(1)(1:lpth) // "UMa)"
               ELSE
                  !           no pathname
                  wndnam = "MAss-Link (UMa)"
               END IF
               CALL zwnset(wndnam)
               CALL q1edit(iret)
               IF (iret == 1) THEN
                  !           user wants to continue, get table number
                  CALL qgetco(i1, cmlt)
                  tabno = mltbid(cmlt(1), 1)
               ELSE
                  !           previous, kick out
                  tabno = 0
               END IF
            ELSE
               !         need to catch condition of no m-l specifications
               tabno = 0
            END IF
            IF (tabno > 0) THEN
               !         do second screen
               !           initialize screen
               5 sgrp = 200
               CALL zwnset(wndnam)
               CALL q2init(Messfl, Sclu, sgrp)
               srec = mltbid(cmlt(1), 2)
               erec = mltbid(cmlt(1), 3)
               key = srec
               !           move to next key
               CALL getuci(i0, key, ucibf)
               brow = 0
               nrow = 1
               CALL getuci(i0, key, ucibf)
               Loop_2_2: DO
                  !             fill in screen with records from in-memory uci
                  brow = brow + 1
                  tbuf78 = "NO " // ucibf
                  CALL cvarar(i78, tbuf78, i78, tbuff(1, 1))
                  !             put this record on the screen
                  CALL qstbfb(i78, nrow, brow, tbuff)
                  CALL getuci(i0, key, ucibf)
                  IF (key > erec) THEN
                     !           let user edit screen
                     CALL q2edit(brow, iret)
                     rptflg = 0
                     totrow = brow
                     IF (iret == 1) THEN
                        !             user wants to continue
                        key = srec
                        !             move to next key
                        CALL getuci(i0, key, ucibf)
                        brow = 0
                        nrow = 1
                        CALL getuci(i0, key, ucibf)
                        Loop_3_1: DO
                           brow = brow + 1
                           !               get this record from the screen
                           CALL qgtbfb(i78, nrow, brow, tbuff)
                           CALL carvar(i78, tbuff(1, 1), i78, tbuf78)
                           ucibf = tbuf78(4:78) // "     "
                           !               put this record back to in-memory uci
                           CALL repuci(key, ucibf)
                           !               see if we want to copy or delete it
                           CALL q2gtco(i1, brow, cval)
                           IF (cval(1, brow) == 2) THEN
                              !                 user wants to drop this line
                              rptflg = 1
                              IF (totrow > 1) THEN
                                 !                   okay to delete a line
                                 CALL deluci(key)
                                 totrow = totrow - 1
                              ELSE
                                 !                   this is only row left, can't delete it
                                 sgrp = 203
                                 CALL zwnset(wndnam)
                                 CALL prntxt(Messfl, Sclu, sgrp)
                              END IF
                           ELSE IF (cval(1, brow) == 3) THEN
                              !                 user wants to copy this line
                              rptflg = 1
                              CALL putuci(ucibf, i1, key)
                              CALL getuci(i0, key, ucibf)
                              totrow = totrow + 1
                           ELSE IF (cval(1, brow) == 4) THEN
                              !                 user wants to comment out this line
                              IF (totrow > 1) THEN
                                 !                   okay to comment a line
                                 CALL comuci(key, ucibf)
                                 CALL repuci(key, ucibf)
                              END IF
                           END IF
                           CALL getuci(i0, key, ucibf)
                           IF (key > erec) EXIT Loop_3_1
                        END DO Loop_3_1
                     END IF
                     IF (rptflg/=1) EXIT Loop_2_2
                     GOTO 5
                  END IF
               END DO Loop_2_2
            END IF
            EXIT Loop_1_3
         END IF
      END DO Loop_1_3
   ELSE
      !       no data available for this block
      sgrp = 201
      IF (lpth > 0) THEN
         !         path name available
         wndnam = "MAss-link (" // Pthnam(1)(1:lpth) // "UMa) Problem"
      ELSE
         !         no pathname
         wndnam = "MAss-link (UMa) Problem"
      END IF
      CALL zwnset(wndnam)
      CALL prntxt(Messfl, Sclu, sgrp)
   END IF

END SUBROUTINE ummltb


SUBROUTINE umftab(Messfl, Sclu, Pthnam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   CHARACTER(8), DIMENSION(1) :: Pthnam
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: blnk
   INTEGER :: brow, cnum, cplace, erec, i, i0, i1, i3, i78, i80, ilen, im1, inum, iret, itab, j, &
         & key, keynd, keyst, ktyp, lnftab, lpth, morefg, nftab, nrow, rnum, rows, savkey, &
         & sgrp, tmpkey
   CHARACTER(1), DIMENSION(3), SAVE :: cend, cmnt
   INTEGER, EXTERNAL :: chrint, strfnd, zlntxt
   INTEGER, DIMENSION(200) :: cmtkey, ftabcl, ftabno, ftabrw, ncmt
   INTEGER, DIMENSION(2, 3, 30) :: cval
   INTEGER, DIMENSION(7, 3, 5) :: cval2
   INTEGER, DIMENSION(200, 2) :: datkey
   CHARACTER(1), DIMENSION(80) :: headr, ibuf1
   INTEGER, DIMENSION(3, 30) :: ival
   INTEGER, DIMENSION(1, 1) :: ival2
   REAL, DIMENSION(100) :: rval
   REAL, DIMENSION(1) :: rval2
   CHARACTER(78) :: tbuf78
   CHARACTER(1), DIMENSION(80, 30) :: tbuff
   CHARACTER(80) :: tmpbf, ucibf
   CHARACTER(48) :: wndnam
   EXTERNAL carvar, cvarar, getse, getuci, prntxt, q2edit, q2init, qgtbfb, qrescx, qstbfb, repuci, &
         & zgtret, zipc, zipi, zwnset, zwnsop
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Modify parameter tables for FTABLE operations from UCI file.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     SCLU   - cluster number on message file
   !     PTHNAM - character string of path of options selected to get here

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA cend/"E", "N", "D"/
   DATA cmnt/"*", "*", "*"/

   !     + + + END SPECIFICATIONS + + +

   im1 = -1
   i1 = 1
   i0 = 0
   i3 = 3
   i78 = 78
   i80 = 80
   blnk = " "
   !     set prefix to window names
   CALL zwnsop(i1, Pthnam(1))
   !     length of path name
   lpth = zlntxt(Pthnam(1))
   IF (lpth > 0) THEN
      !       path name available
      wndnam = "FTable (" // Pthnam(1)(1:lpth) // "UFt)"
   ELSE
      !       no pathname
      wndnam = "FTable (UFt)"
   END IF

   ktyp = 4
   CALL getse(ktyp, i1, keyst, keynd)
   IF (keyst > 0) THEN
      !       ftables exist, go ahead
      key = keyst
      nftab = 0
      !         look at records in in-memory uci for start and end of table
      50 savkey = key
      CALL getuci(i0, key, ucibf)
      CALL cvarar(i80, ucibf, i80, ibuf1)
      !         not at end, must be start of another FTABLE
      nftab = nftab + 1
      !         start with table number
      ftabno(nftab) = chrint(i3, ibuf1(13))
      CALL getuci(i0, key, ucibf)
      CALL cvarar(i80, ucibf, i80, ibuf1)
      !         now get number of rows and columns
      i = 5
      ftabrw(nftab) = chrint(i, ibuf1)
      ftabcl(nftab) = chrint(i, ibuf1(6))
      ncmt(nftab) = 0
      Loop_1_3: DO
         !           look at records in in-memory uci for start and end of comments
         savkey = key
         CALL getuci(im1, key, ucibf)
         CALL cvarar(i80, ucibf, i80, ibuf1)
         IF (strfnd(i80, ibuf1, i3, cmnt) > 0) THEN
            !             found a comment
            ncmt(nftab) = ncmt(nftab) + 1
            !               first comment for this ftable
            IF (ncmt(nftab) == 1) cmtkey(nftab) = savkey
            morefg = 1
         ELSE
            morefg = 0
         END IF
         IF (morefg/=1) THEN
            datkey(nftab, 1) = savkey
            DO
               !           look at records in in-memory uci for start and end of data
               savkey = key
               CALL getuci(i0, key, ucibf)
               CALL cvarar(i80, ucibf, i80, ibuf1)
               IF (strfnd(i3, ibuf1(3), i3, cend) > 0) THEN
                  !             found end of this ftable
                  datkey(nftab, 2) = savkey
                  morefg = 0
               ELSE
                  morefg = 1
               END IF
               IF (morefg/=1) THEN
                  !         now we know all we need to about this ftable, do next
                  !         look ahead one record for end of block
                  tmpkey = key
                  CALL getuci(i0, tmpkey, tmpbf)
                  IF (tmpkey/=keynd) GOTO 50
                  !       now begin screens
                  ilen = 80 * nftab
                  CALL zipc(ilen, blnk, tbuff)
                  inum = 3
                  DO i = 1, nftab
                     ival(1, i) = ftabno(i)
                     ival(2, i) = ftabrw(i)
                     ival(3, i) = ftabcl(i)
                  END DO
                  cnum = 2
                  ilen = cnum * 3 * nftab
                  CALL zipi(ilen, i1, cval)
                  sgrp = 31
                  IF (nftab > 48) THEN
                     !         too many lines for one aide screen
                     lnftab = 48
                  ELSE
                     lnftab = nftab
                  END IF
                  CALL zwnset(wndnam)
                  CALL qrescx(Messfl, Sclu, sgrp, inum, i1, cnum, lnftab, i1, ival, rval, cval, &
                        & tbuff)
                  !       get user exit command value
                  CALL zgtret(iret)
                  IF (iret == 1) THEN
                     !         edit spec tables headers
                     DO itab = 1, nftab
                        !           loop through ftables
                        rows = ncmt(itab)
                        IF (cval(1, 1, itab) == 2) THEN
                           !             edit header for this ftable
                           sgrp = 32
                           cnum = 7
                           ival2(1, 1) = 0
                           rval2(1) = 0.0
                           ilen = cnum * 3 * rows
                           CALL zipi(ilen, i1, cval2)
                           key = cmtkey(itab)
                           DO i = 1, rows
                              !               write characters to local ch*1 buffer
                              CALL getuci(im1, key, ucibf)
                              CALL cvarar(i80, ucibf, i80, headr)
                              DO j = 1, 70
                                 !                 remove comment marks from header for screen
                                 IF (headr(j) == "*" .AND. headr(j + 1) == "*" .AND. headr(j + 2) &
                                       == "*") &
                                       & THEN
                                    headr(j) = " "
                                    headr(j + 1) = " "
                                    headr(j + 2) = " "
                                 END IF
                                 !                 write headers for each row to tbuff
                                 tbuff(j, i) = headr(j)
                              END DO
                           END DO
                           CALL zwnset(wndnam)
                           CALL qrescx(Messfl, Sclu, sgrp, i1, i1, cnum, rows, i1, ival2, rval2, &
                                 & cval2, tbuff)
                           !             get user exit command value
                           CALL zgtret(iret)
                           IF (iret == 1) THEN
                              !               put headers back
                              key = cmtkey(itab)
                              DO i = 1, rows
                                 CALL getuci(im1, key, ucibf)
                                 DO j = 1, 70
                                    headr(j) = tbuff(j, i)
                                 END DO
                                 !                 write headers for each row to common
                                 CALL carvar(i80, headr, i80, ucibf)
                                 IF ((zlntxt(ucibf) > 0) .AND. (strfnd(i80, ucibf, i3, cmnt) == 0))&
                                       & THEN
                                    !                   this is a header line and no comment marks
                                    ! appear,
                                    !                   comment marks need to be added
                                    cplace = zlntxt(ucibf) + 2
                                    IF (cplace < 79) THEN
                                       !                     room to put comment marks
                                       headr(cplace) = "*"
                                       headr(cplace + 1) = "*"
                                       headr(cplace + 2) = "*"
                                       !                     put header back
                                       CALL carvar(i80, headr, i80, ucibf)
                                    END IF
                                 END IF
                                 !                 put this record back to in-memory uci
                                 CALL repuci(key, ucibf)
                              END DO
                           END IF
                        END IF
                     END DO
                     !         edit spec tables data
                     DO itab = 1, nftab
                        erec = datkey(itab, 2)
                        IF (cval(2, 1, itab) == 2) THEN
                           !             edit data for this ftable
                           nrow = ftabrw(itab)
                           rnum = ftabcl(itab)
                           !             save data values
                           sgrp = 30 + rnum
                           CALL zwnset(wndnam)
                           CALL q2init(Messfl, Sclu, sgrp)
                           key = datkey(itab, 1)
                           brow = 0
                           nrow = 1
                           Loop_4_2: DO
                              !               fill in screen with records from in-memory uci
                              CALL getuci(i0, key, ucibf)
                              tbuf78 = ucibf
                              CALL cvarar(i78, tbuf78, i78, tbuff(1, 1))
                              brow = brow + 1
                              !               put this record on the screen
                              CALL qstbfb(i78, nrow, brow, tbuff)
                              IF (key == erec) THEN
                                 !             let user edit screen
                                 CALL q2edit(brow, iret)
                                 IF (iret == 1) THEN
                                    !               user wants to continue
                                    key = datkey(itab, 1)
                                    brow = 0
                                    nrow = 1
                                    Loop_5_1: DO
                                       brow = brow + 1
                                       CALL getuci(i0, key, ucibf)
                                       !                 get this record from the screen
                                       CALL qgtbfb(i78, nrow, brow, tbuff)
                                       CALL carvar(i78, tbuff(1, 1), i78, tbuf78)
                                       ucibf = tbuf78
                                       !                 put this record back to in-memory uci
                                       CALL repuci(key, ucibf)
                                       IF (key == erec) EXIT Loop_5_1
                                    END DO Loop_5_1
                                 END IF
                                 EXIT Loop_4_2
                              END IF
                           END DO Loop_4_2
                        END IF
                     END DO
                  END IF
                  EXIT Loop_1_3
               END IF
            END DO
         END IF
      END DO Loop_1_3
   ELSE
      !       no ftables available
      sgrp = 30
      IF (lpth > 0) THEN
         !         path name available
         wndnam = "FTable (" // Pthnam(1)(1:lpth) // "UFt) Problem"
      ELSE
         !         no pathname
         wndnam = "FTable (UFt) Problem"
      END IF
      CALL zwnset(wndnam)
      CALL prntxt(Messfl, Sclu, sgrp)
   END IF

END SUBROUTINE umftab

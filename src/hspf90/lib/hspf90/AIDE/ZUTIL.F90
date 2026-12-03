!     zutil.f 2.1 9/4/91

SUBROUTINE zemife(Messfl, Ztutds, Ztutgn)
   USE hspf_global_response_state, ONLY: &
         zglcnt
   USE hspf_response_state, ONLY: &
         quinit, &
         rsinit
   USE hspf_option_field_state, ONLY: &
         opbox
   USE hspf_hidden_field_state, ONLY: &
         numhid
   USE hspf_screen_field_state, ONLY: spinit, &
         winflg
   USE hspf_zcntrl_state, ONLY: &
         mxscbf, &
         zmesfl, &
         zsclu, &
         zcmdav, &
         zfkey, &
         zescst, &
         ztutps, &
         zdtyp, &
         zqufg, &
         zmnlen, &
         zwn2id, &
         zmnsav, &
         zstnln, &
         zstcsl, &
         zcmdst, &
         zxplen, &
         zxpnln, &
         zxpcsl, &
         zxplin, &
         zxpcol, &
         zwldfl, &
         hpinit, &
         zmntxt, &
         zsttxt, &
         zxptxt, &
         zapnam, &
         zscnam, &
         zscnop, &
         zwnam1, &
         zcmdn1, &
         zb1f, &
         zb2f, &
         zb3f, &
         zb1n, &
         zb2n, &
         zb3n, &
         zmnnli, &
         zmnlni, &
         zwnflg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  retrieve control parameters from users TERM.DAT file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Ztutds
   INTEGER, INTENT(IN) :: Ztutgn

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number for WDM file
   !  ZTUTDS - screen cluster number for tutorial
   !  ZTUTGN - screen group number for tutorial

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   !  control parameters

   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(8) :: aidpth
   INTEGER :: b1, b2, bord, cmptyp, f1, f2, fun, i, i0, ilen, iparm, itype, lmxfld, pthlen, sgrp, &
         trmtyp
   CHARACTER(64) :: filnam
   CHARACTER(12) :: iflnam
   CHARACTER(52) :: pthnam

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL anprgt, bldfnm, colset, getfun, getpth, gettxt, qfclos, zcolor, zipi, zstcma

   !  + + + STATEMENT INCLUDES + + +
   INCLUDE 'FAIDEP.INC'

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   !  save message file and DSN for EMIFE utils
   ZMesfl = Messfl
   ZSclu = 4
   !  set local version of max fields to remove
   !  any chance of parameter MXFLD being modified
   lmxfld = MXFLD

   !  set colors read from configuration file
   iparm = 30
   CALL anprgt(iparm, f1)
   iparm = 34
   CALL anprgt(iparm, b1)
   !  set inverse video colors
   f2 = b1
   b2 = f1
   CALL colset(f1, b1)
   iparm = 1
   CALL anprgt(iparm, cmptyp)
   iparm = 2
   CALL anprgt(iparm, trmtyp)
   IF (cmptyp == 1) THEN
      !     PC
      itype = 2
   ELSE IF (trmtyp == 2) THEN
      !     Prime or Vax
      !     VT100 with graphics
      itype = 3
   ELSE
      !     dumb ANSI terminal
      itype = 1
   END IF
   bord = 1
   CALL zcolor(itype, bord, f1, b1, f2, b2)

   !  init window names
   sgrp = 1
   ilen = 104
   CALL gettxt(Messfl, ZSclu, sgrp, ilen, ZWnam1)
   !  initialize application window name
   ZApnam = " "
   !  initialize screen name and variable text to fill in screen name
   ZScnam = " "
   DO i = 1, 6
      ZScnop(i) = " "
   END DO
   ZWnflg = 0
   !  no middle window to start
   ZWn2id = 0
   ZQufg = 1
   ZB1f = 2
   ZB2f = 14
   ZB3f = 20
   ZB1n = 16
   ZB2n = 0
   ZB3n = 3
   !  quiet not available
   CALL zstcma(20, 0)

   !  init command names
   sgrp = 2
   ilen = 120
   CALL gettxt(Messfl, ZSclu, sgrp, ilen, ZCmdn1)
   sgrp = 3
   ilen = 36
   CALL gettxt(Messfl, ZSclu, sgrp, ilen, ZCmdn1(1, 21))

   !  initialize function keys from TERM.DAT
   DO i = 1, 10
      iparm = i + 90
      CALL anprgt(iparm, ZFkey(i))
   END DO
   !  F3 reserved for ESC
   ZFkey(3) = 0
   !  F10 not available
   !PRH      ZFKEY(10)= 0
   !  initialize available commands
   i = 26
   CALL zipi(i, i0, ZCmdav)
   !  init more stuff
   ZEscst = 0
   ZTutps(1) = Ztutds
   ZTutps(2) = Ztutgn
   !       tutor available
   IF (ZTutps(1) > 0) CALL zstcma(5, 1)
   !  init commands to be displayed
   ZCmdst = 1
   !  'next' command always available
   CALL zstcma(3, 1)
   !  'cmnd' command always available
   CALL zstcma(2, 1)
   !  'xpad' command always available
   CALL zstcma(21, 1)
   !  set number of lines to initialize
   ZMnnli = MXSCBF
   ZMnlni = 0
   ZWldfl = 0
   WInflg = 0
   DO i = 1, ZMnnli
      !     initialize main window text
      ZMntxt(i) = " "
      ZMnlen(i) = 0
   END DO
   !  no data type to start
   ZDtyp = 0
   !  dont save menu
   ZMnsav = 0
   !  init special flags
   RSinit = 0
   QUinit = 0
   SPinit = 0
   HPinit = 0
   !  no hidden fields
   NUmhid = 0
   !  no option field box highlights
   CALL zipi(lmxfld, i0, OPbox)
   !  no system status
   ZStnln = 0
   ZStcsl = 1
   DO i = 1, 10
      ZSttxt(i) = " "
      ZXptxt(i) = " "
   END DO
   !  xpad
   ZXplin = 1
   ZXpcol = 1
   ZXpnln = 0
   ZXpcsl = 1
   i = 1
   !  open xpad file
   CALL getfun(i, fun)
   !  first get path for file
   CALL getpth(aidpth, pthnam, pthlen)
   iflnam = "XPAD.DAT"
   CALL bldfnm(pthlen, pthnam, iflnam, filnam)
   OPEN(UNIT = fun, FILE=filnam, STATUS="OLD", ERR=100)
   Loop_1_1: DO
      !     read records from xpad file
      READ(fun, 99001, ERR=100, END=100) ZXptxt(ZXpnln + 1)

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(a78)
      ZXpnln = ZXpnln + 1
      ZXplen(ZXpnln) = zlntxt(ZXptxt(ZXpnln))
      !         default place to type on first empty record
      IF (ZXplen(ZXpnln) > 0) ZXplin = ZXpnln + 1
      IF (ZXpnln >= 10) EXIT Loop_1_1
   END DO Loop_1_1
   !  close the xpad file
   100 i = 0
   CALL qfclos(fun, i)
   !  jump to here if no existing xpad file
   IF (ZXplin > 10) THEN
      !     no empty records, at end of last record
      ZXplin = 10
      ZXpcol = ZXplen(ZXplin) + 1
      IF (ZXpcol > 78) ZXpcol = 78
   END IF
   !  always allow 10 records
   ZXpnln = 10
   !  first line to display
   ZXpcsl = ZXplin - 3
   IF (ZXpcsl < 1) ZXpcsl = 1

   !  nothing in global values buffer
   ZGlcnt = 0

END SUBROUTINE zemife


SUBROUTINE zgtkyd(Igrp, Lfld, Group, Code)
   USE hspf_screen_field_state, ONLY: crow, &
         fprot, &
         nmhdrw, &
         winflg
   USE hspf_zcntrl_state, ONLY: zcmdav, &
         zfkey, &
         zescst, &
         zdtyp, &
         zhllin, &
         zhlcol, &
         zhllen, &
         zmntxt, &
         zb1n, &
         zmnnli, &
         zmncsl
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  get a key stroke for the data screen

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Igrp
   INTEGER, INTENT(IN) :: Lfld
   INTEGER, INTENT(INOUT) :: Group
   INTEGER, INTENT(INOUT) :: Code

   !  + + + ARGUMENT DEFINITIONS + + +
   !  IGRP   - group of standard instructions
   !  LFLD   - current field
   !  GROUP  - key group number
   !  CODE   - ASCII code for key

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cmdcod, cmdfg, egrp, getkey, i, j, lmov, mcmd, mcol, mrow, wndid

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zcmdex, zcmdis, zcmmse, zgtkey, zwrscr, zwrtb3, zwrvdr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  assume dont move any lines
   lmov = 0
   Loop_1_1: DO

      i = 0
      !     write valid commands
      CALL zcmdis(i, j)

      IF (Igrp/=85 .OR. WInflg == 0) THEN
         !        display instructions (dont do when window is first turned on)
         wndid = 12
         CALL zwrtb3(wndid, Igrp)
      END IF
      !     get a key stroke
      CALL zgtkey(Group, Code)
      !     assume we dont want any more
      getkey = 0
      cmdfg = 0

      IF (Group == 4) THEN
         !        function key, is it defined?
         IF (Code == 3) THEN
            !           want command mode
            cmdfg = 1
            !           unknown command
            cmdcod = 0
         ELSE IF (ZFkey(Code) == 0) THEN
            !           undefined function key
            wndid = 13
            egrp = 51
            CALL zwrtb3(wndid, egrp)
            getkey = 1
         ELSE
            !           defined function key, want command mode
            cmdfg = 1
            cmdcod = ZFkey(Code)
         END IF
      ELSE IF (Group == 3) THEN
         !        cursor movement
         IF (ZDtyp == 1) THEN
            !           move within text screen
            IF (Code == 7 .AND. ZCmdav(15) == 1) THEN
               !              up page
               cmdfg = 1
               cmdcod = 15
            ELSE IF (Code == 8 .AND. ZCmdav(14) == 1) THEN
               !              down page
               cmdfg = 1
               cmdcod = 14
            ELSE IF (Code == 5 .AND. ZCmdav(15) == 1) THEN
               !              home
               lmov = -ZMncsl + 1
               cmdfg = 1
               cmdcod = 15
            ELSE IF (Code == 6 .AND. ZCmdav(14) == 1) THEN
               !              end of text
               lmov = ZMnnli - ZB1n - ZMncsl + 1
               cmdfg = 1
               cmdcod = 14
            ELSE IF (Code == 1 .AND. ZCmdav(15) == 1) THEN
               !              up one line
               lmov = -1
               cmdfg = 1
               cmdcod = 15
            ELSE IF (Code == 2 .AND. ZCmdav(14) == 1) THEN
               !              down one line
               lmov = 1
               cmdfg = 1
               cmdcod = 14
            ELSE
               !              undefined cursor movement
               wndid = 13
               egrp = 51
               CALL zwrtb3(wndid, egrp)
               getkey = 1
            END IF
         END IF
      ELSE IF (Group == 2) THEN
         !        unprintable character
         IF (Code == 27) THEN
            !           escape
            IF (ZEscst == 1) THEN
               !              clear error/warning message
               ZEscst = 0
            ELSE IF (WInflg == 0) THEN
               !              go to command mode
               cmdfg = 1
               cmdcod = 0
            END IF
         END IF
      ELSE IF (Group == 7) THEN
         !        mouse movement
         mrow = Code / 1000
         mcol = mod(Code, 1000)
         IF (mrow == 24) THEN
            CALL zcmmse(mcol, mcmd)
         ELSE
            mcmd = 0
         END IF
         !        WRITE(99,*) 'ZGTKYD:',GROUP,CODE,MROW,MCOL,MCMD
         IF (mcmd > 0) THEN
            cmdcod = mcmd
            getkey = 0
            cmdfg = 1
         END IF
         !        printable character
      ELSE IF (Code == 63) THEN
         !        question mark, get some help
         cmdfg = 1
         cmdcod = 1
      ELSE IF (FProt(Lfld) == 2 .AND. ZDtyp >= 3) THEN
         !        cant change protected field on parm1 or parm2 screen
         wndid = 13
         egrp = 88
         CALL zwrtb3(wndid, egrp)
         getkey = 1
      END IF

      !     WRITE(99,*) 'ZGTKYD:',CMDFG,LFLD,GETKEY,LMOV
      IF (cmdfg == 1) THEN
         !        command mode time
         i = ZHlcol + ZHllen - 1
         IF (ZHllin > 0) THEN
            !           turn off highlight
            IF (ZDtyp/=4) THEN
               !              use exact line
               j = ZHllin
            ELSE
               !              use offset line
               j = CRow + NMhdrw
            END IF
            CALL zwrscr(ZMntxt(j)(ZHlcol:i), ZHllin + 1, ZHlcol + 1)
         END IF
         CALL zcmdex(cmdcod, Lfld, getkey, lmov)
         IF (ZHllin > 0) THEN
            !           rehighlight current field
            IF (ZDtyp/=4) THEN
               !              use exact line
               j = ZHllin
            ELSE
               !              use offset line
               j = CRow + NMhdrw
               IF (cmdcod == 15) THEN
                  !                 page up set, may need to set GROUP/CODE
                  Group = 3
                  Code = 7
               ELSE IF (cmdcod == 14) THEN
                  !                 page down set, may need to set GROUP/CODE
                  Group = 3
                  Code = 8
               END IF
            END IF
            CALL zwrvdr(ZMntxt(j)(ZHlcol:i), ZHllin + 1, ZHlcol + 1)
         END IF
      END IF
      !     clear escape status
      ZEscst = 0
      IF (getkey/=1) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE zgtkyd


SUBROUTINE zcmdex(Cmdcod, Cfld, Getkey, Lmov)
   USE hspf_zcntrl_state, ONLY: &
         zerr, &
         zret, &
         zmesfl, &
         zcmdav, &
         zcmdmx, &
         zdtyp, &
         zmnlen, &
         zwn2id, &
         gptr, &
         hptr, &
         zmntxt, &
         zcmdn1, &
         zb1f, &
         zb1n, &
         zmnnli, &
         zmncsl
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  handle command input and execution

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Cmdcod
   INTEGER, INTENT(IN) :: Cfld
   INTEGER, INTENT(INOUT) :: Getkey
   INTEGER, INTENT(INOUT) :: Lmov

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CMDCOD - command code
   !  CFLD   - current field
   !  GETKEY - get a key flag (0- no, 1- yes)
   !  LMOV   - relative number of lines to move

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1), DIMENSION(1) :: chcmd
   INTEGER :: cmdgud, cmdval, code, curcmd, group, i, l, lans, lgrp, nans, qflg, tlen, ulen, wndid

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chkanq, zcmdis, zgtkey, zlimit, zquiet, zstcma, zstwrt, zwindo, zwrhlp, zwrtb3, &
         zwrtcm, zwrtmn, zxpad

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   qflg = 0

   !  set current command to next
   curcmd = 1
   IF (ZCmdav(1)/=0) curcmd = curcmd + 1
   !  IF (ZCMDAV(2).NE.0) CURCMD= CURCMD+1
   !  WRITE(99,*) 'ZCMDEX:',CMDCOD
   100 IF (Cmdcod == 0) THEN
      Loop_1_1: DO
         !        write instruction, get a command
         wndid = 12
         lgrp = 61
         CALL zwrtb3(wndid, lgrp)
         cmdgud = 1
         !        highlight current command
         CALL zcmdis(curcmd, cmdval)
         !        get a key
         CALL zgtkey(group, code)
         !        assume no error
         ZErr = 0
         IF (group == 2 .AND. code == 27) THEN
            !           escape back to data
            Cmdcod = 0
         ELSE IF (group == 4 .AND. code == 3) THEN
            !           f3 back to data
            Cmdcod = 0
         ELSE IF (group == 1 .AND. code/=63) THEN
            !           get the command name
            nans = 26
            lans = 6
            ulen = 1
            tlen = nans * lans
            chcmd(1) = char(code)
            CALL chkanq(nans, lans, ulen, tlen, ZCmdn1, chcmd, Cmdcod, l)
         ELSE IF (group == 3 .AND. code == 4) THEN
            !           try moving left
            cmdgud = 0
            IF (curcmd == 1) THEN
               !              at leftmost command, move to rightmost
               curcmd = ZCmdmx
            ELSE
               !              ok to move
               curcmd = curcmd - 1
            END IF
         ELSE IF (group == 3 .AND. code == 3) THEN
            !           try moving right
            cmdgud = 0
            IF (curcmd == ZCmdmx) THEN
               !              at rightmost command, move to leftmost
               curcmd = 1
            ELSE
               !              ok to move
               curcmd = curcmd + 1
            END IF
         ELSE IF (group == 2 .AND. code == 13) THEN
            !           carriage return, get command code from CMDVAL
            Cmdcod = cmdval
         ELSE
            !           everything else is an error
            cmdgud = 0
            lgrp = 64
            wndid = 13
            CALL zwrtb3(wndid, lgrp)
         END IF
         IF (cmdgud/=0) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

   !  assume need another keystroke
   Getkey = 1
   !  set current command to undefined
   curcmd = 0
   CALL zcmdis(curcmd, cmdval)

   !  WRITE(99,*) 'ZCMDE2:',CMDCOD,ZCMDAV(CMDCOD)
   IF (Cmdcod == 0) THEN
      !     no more commands needed
      Cmdcod = -1
      !     execute a command
   ELSE IF (ZCmdav(Cmdcod) == 0) THEN
      !     invalid command in this context
      wndid = 13
      lgrp = 52
      CALL zwrtb3(wndid, lgrp)
      Cmdcod = -1
   ELSE
      !     do the command
      SELECT CASE (Cmdcod)
      CASE (1)
      CASE (2)

         !        commands
         CALL zwrtcm(qflg)
         GOTO 200
      CASE (3)

         !        next
         ZRet = 1
         Getkey = 0
         GOTO 200
      CASE (4)

         !        previous
         ZRet = 2
         Getkey = 0

         !        tutor
         GOTO 200
      CASE (5)
         GOTO 200
      CASE (6)

         !        limits
         ZWn2id = -1
         CALL zlimit
         GOTO 200
      CASE (7)

         !        status
         CALL zstwrt(qflg)
         GOTO 200
      CASE (8)

         !        oops
         ZRet = -1
         Getkey = 0
         GOTO 200
      CASE (9)

         !        window
         CALL zwindo

         !        move

         !        view
         GOTO 200
      CASE (10)
         GOTO 200
      CASE (11)
         GOTO 200
      CASE (12)

         !        begin
         ZRet = 3
         Getkey = 0
         GOTO 200
      CASE (13)

         !        go to
         ZRet = 4
         Getkey = 0
         GOTO 200
      CASE (14)

         !        down page
         IF (ZDtyp/=4) THEN
            !           paging for 2-d data handled elsewhere
            !                 figure out how far down to move
            IF (Lmov == 0) Lmov = ZB1n
            IF (Lmov + ZMncsl + ZB1n - 1 >= ZMnnli) THEN
               !              cant move that far
               Lmov = ZMnnli - ZMncsl - ZB1n + 1
               !              page down not available
               CALL zstcma(14, 0)
            END IF
            !           page up available
            CALL zstcma(15, 1)
         END IF
         Getkey = 0
         GOTO 200
      CASE (15)

         !        up page
         IF (ZDtyp/=4) THEN
            !           paging for 2-d data handled elsewhere
            !                 figure out how far to move up
            IF (Lmov == 0) Lmov = -ZB1n
            IF (Lmov + ZMncsl <= 1) THEN
               !              cant move that far
               Lmov = -ZMncsl + 1
               !              page up not available
               CALL zstcma(15, 0)
            END IF
            !           page down available
            CALL zstcma(14, 1)
         END IF
         Getkey = 0
         GOTO 200
      CASE (16)

         !        interupt
         ZRet = 7
         Getkey = 0
         GOTO 200
      CASE (17)

         !        exit
         ZRet = 5
         Getkey = 0
         GOTO 200
      CASE (18)

         !        abort
         ZRet = 6
         Getkey = 0

         !        keys
         GOTO 200
      CASE (19)
         GOTO 200
      CASE (20)

         !        turn quiet on
         CALL zquiet
         GOTO 200
      CASE (21)

         !        xpad
         CALL zxpad(qflg)
         GOTO 200
      END SELECT

      !     help
      wndid = 7
      CALL zwrhlp(ZMesfl, GPtr, HPtr(Cfld), wndid, qflg)

      !     never need another command
      !PRH  CMDCOD= -1
   END IF

   200 IF (Lmov/=0) THEN
      !     rewrite screen
      ZMncsl = ZMncsl + Lmov
      DO i = ZMncsl, ZMncsl + ZB1n - 1
         !        check for longer lengths in current display
         l = ZMnlen(i - Lmov)
         !             current longer
         IF (l > ZMnlen(i)) ZMnlen(i) = l
      END DO
      !     write a page of text
      CALL zwrtmn(ZB1f, ZB1n, 1, ZMntxt(ZMncsl), ZMnlen(ZMncsl))
      !     movement complete
      Lmov = 0
   END IF

   IF (Getkey == 1 .AND. Cmdcod == 0) GOTO 100

END SUBROUTINE zcmdex


SUBROUTINE zxpad(Qflg)
   USE hspf_zcntrl_state, ONLY: &
         zerr, &
         zescst, &
         zqufg, &
         zb2len, &
         zwn2id, &
         zxplen, &
         zxpnln, &
         zxpcsl, &
         zxplin, &
         zxpcol, &
         zcrlin, &
         zcrcol, &
         zxptxt, &
         zwnnam, &
         zxptx1, &
         zitype, &
         zb2f, &
         zb2n
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  display and modify scratch pad

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Qflg

   !  + + + ARGUMENT DEFINITIONS + + +
   !  QFLG   - quick flag (0- stay in status mode if more than 4 lines,
   !  1- just display current 4 lines)

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, igky, insfg, j, lcol, lgrp, llin, lwndid

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL sccumv, zb2on, zcmdis, zdrwdw, zgtkey, zwrscr, zwrtb2, zwrtb3, zwrvdr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !       turn on middle box
   IF (ZQufg == 1) CALL zb2on
   IF (ZWn2id/=11) THEN
      !     set window id
      ZWn2id = 11
      !     draw the xpad box
      CALL zdrwdw(ZItype, ZWnnam(ZWn2id), ZB2f - 1, 1, ZB2n + 2, 80, " ")
   END IF
   !  loop to write all or part of xpad
   100 IF (Qflg/=0) THEN
      !     show current 4 lines
      lgrp = 0
      !     how many lines?
   ELSE IF (ZXpnln > ZXplin) THEN
      !     more xpad available
      IF (ZXplin > 1) THEN
         !        not at top, may review also
         lgrp = 93
      ELSE
         !        only below
         lgrp = 91
      END IF
   ELSE IF (ZXplin > 1) THEN
      !     none below, may review above
      lgrp = 92
   ELSE
      !     no more pages of xpad, may modify
      lgrp = 94
   END IF
   !  write out the xpad text
   CALL zwrtb2(ZXptxt(ZXpcsl), ZXplen(ZXpcsl))
   IF (lgrp > 0) THEN
      !     erase valid commands
      i = -1
      CALL zcmdis(i, j)
      !     user needs to tell what to do
      igky = 1
      !     assume no error
      ZErr = 0
      ZEscst = 0
      !     id for instruction box
      lwndid = 12
      !     insert mode off
      insfg = 0
      Loop_1_1: DO
         !             error box instead of instruction
         IF (igky == -1) lwndid = 13
         !        display instruction
         CALL zwrtb3(lwndid, lgrp)
         !        display where to type as inverse video
         llin = ZB2f + ZXplin - ZXpcsl
         lcol = ZXpcol + 1
         CALL zwrvdr(ZXptxt(ZXplin)(ZXpcol:ZXpcol), llin, lcol)
         !        wait for keyboard interrupt
         CALL sccumv(ZCrlin, ZCrcol)
         CALL zgtkey(i, j)
         !        remove highlight
         CALL zwrscr(ZXptxt(ZXplin)(ZXpcol:ZXpcol), llin, lcol)
         !        assume invalid key
         igky = 0
         IF (i == 4 .AND. j == 3) THEN
            !           f3, all done
            lgrp = 0
            igky = 1
            ZErr = 0
            ZEscst = 0
         ELSE IF (i == 2 .AND. j == 27) THEN
            !           escape, all done
            lgrp = 0
            igky = 1
            ZErr = 0
            ZEscst = 0
         ELSE IF (i == 3) THEN
            !           cursor movement
            insfg = 0
            IF (j == 1 .AND. ZXplin > 1) THEN
               !              up a line
               ZXplin = ZXplin - 1
               IF (ZXplin < ZXpcsl) THEN
                  !                 off page at top, move back
                  ZXpcsl = ZXpcsl - 1
                  !                 rewrite screen
                  igky = 1
               END IF
            ELSE IF (j == 2 .AND. ZXplin < ZXpnln) THEN
               !              down a line
               ZXplin = ZXplin + 1
               IF (ZXplin >= ZXpcsl + ZB2n) THEN
                  !                 off page at bottom, move down
                  ZXpcsl = ZXpcsl + 1
                  !                 rewrite screen
                  igky = 1
               END IF
            ELSE IF (j == 7 .AND. ZXplin > 1) THEN
               !              up a page
               igky = 1
               ZXpcsl = ZXpcsl - ZB2n
               !                 dont go past top
               IF (ZXpcsl < 1) ZXpcsl = 1
               ZXplin = ZXplin - ZB2n
               !                 dont go past top
               IF (ZXplin < 1) ZXplin = 1
            ELSE IF (j == 8 .AND. ZXplin < ZXpnln) THEN
               !              down a page
               igky = 1
               ZXpcsl = ZXpcsl + ZB2n
               !                 dont go past bottom
               IF (ZXpcsl + ZB2n > ZXpnln) ZXpcsl = ZXpnln - ZB2n + 1
               ZXplin = ZXplin + ZB2n
               !                 dont go past bottom
               IF (ZXplin > ZXpnln) ZXplin = ZXpnln
            ELSE IF (j == 3 .AND. ZXpcol < 78) THEN
               !              move right
               ZXpcol = ZXpcol + 1
            ELSE IF (j == 4 .AND. ZXpcol > 1) THEN
               !              move left
               ZXpcol = ZXpcol - 1
            ELSE IF (j == 5) THEN
               !              home
               ZXpcol = 1
            ELSE IF (j == 6) THEN
               !              end
               ZXpcol = ZXplen(ZXplin) + 1
            ELSE IF (j == 9) THEN
               !              delete
               ZXptxt(ZXplin)(ZXpcol:78) = ZXptxt(ZXplin)(ZXpcol + 1:78)
               CALL zwrscr(ZXptxt(ZXplin)(ZXpcol:78), llin, lcol)
            ELSE IF (j == 10) THEN
               !              insert
               insfg = 1
            END IF
         ELSE IF (i == 1) THEN
            IF (insfg == 0) THEN
               !              replace character
               ZXptx1(ZXpcol, ZXplin) = char(j)
               !              write on screen
               CALL zwrscr(ZXptx1(ZXpcol, ZXplin), llin, lcol)
            ELSE
               !              insert character
               ZXptxt(ZXplin)(ZXpcol:78) = char(j) // ZXptxt(ZXplin)(ZXpcol + 1:77)
               !              write on screen
               CALL zwrscr(ZXptxt(ZXplin)(ZXpcol:78), llin, lcol)
            END IF
            IF (ZXpcol < 78) THEN
               !              move to next character position
               ZXpcol = ZXpcol + 1
               !                 record is now longer
               IF (ZXpcol > ZXplen(ZXplin)) ZXplen(ZXplin) = ZXpcol
               !                 line on screen is now longer
               IF (ZXpcol > ZB2len(llin - ZB2f + 1)) ZB2len(llin - ZB2f + 1) = ZXpcol
            ELSE IF (ZXplin < 10) THEN
               !              ok to go to next record
               ZXplin = ZXplin + 1
               ZXpcol = 1
               IF (ZXpcsl + ZB2n >= ZXplin) THEN
                  !                 move current start line
                  ZXpcsl = ZXpcsl + 1
                  igky = 1
               END IF
            END IF
         ELSE IF (i == 2 .AND. j == 13 .AND. ZXplin < 10) THEN
            !           return
            ZXplin = ZXplin + 1
            IF (ZXplin >= ZXpcsl + ZB2n) THEN
               !              off page at bottom, move down
               ZXpcsl = ZXpcsl + 1
               !              rewrite screen
               igky = 1
            END IF
            ZXpcol = 1
         ELSE IF (i == 2 .AND. j == 8 .AND. ZXpcol > 1) THEN
            !           backspace
            ZXptxt(ZXplin)(ZXpcol - 1:78) = ZXptxt(ZXplin)(ZXpcol:78)
            ZXpcol = ZXpcol - 1
            lcol = lcol - 1
            CALL zwrscr(ZXptxt(ZXplin)(ZXpcol:78), llin, lcol)
         ELSE
            !           unknown character
            igky = -1
         END IF
         IF (igky > 0) EXIT Loop_1_1
      END DO Loop_1_1
   END IF
   IF (lgrp/=0) GOTO 100
END SUBROUTINE zxpad


SUBROUTINE zcmdis(Hcmd, Cmdval)
   USE hspf_screen_color_state, ONLY: &
         frd, &
         frs, &
         bks
   USE hspf_zcntrl_state, ONLY: zcmdav, &
         zfkey, &
         zcmdmx, &
         zcmdst, &
         zcrlin, &
         zcrcol, &
         zcmdna
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  display current active commands and highlight default (if exists)

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Hcmd
   INTEGER, INTENT(OUT) :: Cmdval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  HCMD   - command to be highlighted, -1 for no command display
   !  CMDVAL - absolute command value of current command

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: pos

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(2) :: blnk2
   CHARACTER(80) :: blnk80
   INTEGER, DIMENSION(26) :: cmdisp
   INTEGER :: i, j, k, l, lcmdst
   CHARACTER(4) :: string

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA pos/0/

   !  + + + EXTERNALS + + +
   EXTERNAL colset, sccumv, zipi, zwrscr, zwrvdr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   pos = 1
   blnk2 = " "
   blnk80 = " "
   i = 26
   k = 0
   CALL zipi(i, k, cmdisp)
   lcmdst = ZCmdst
   Cmdval = 0
   IF (Hcmd >= 0 .AND. (Hcmd > 0 .OR. ZCmdst > 0)) THEN
      !     write currently valid system commands
      ZCmdmx = 0
      lcmdst = 0
      i = 0
      50 i = i + 1
      IF (ZCmdav(i) > 0) THEN
         !        command available, assigned to a function key?
         cmdisp(i) = 1
         j = 0
         Loop_1_1: DO
            j = j + 1
            IF (ZFkey(j) == i) THEN
               !              command assigned to function key, display both
               cmdisp(i) = 0
               k = k + 1
               l = zlntxt(ZCmdna(i))
               IF (k == Hcmd) THEN
                  !                 highlight command
                  CALL zwrvdr(ZCmdna(i)(1:l), 24, pos)
                  !                 absolute command value of current command
                  Cmdval = i
               ELSE IF (Hcmd > 0) THEN
                  !                 in command select mode, highlight 1st characters
                  CALL colset(FRd, BKs)
                  CALL zwrscr(ZCmdna(i)(1:1), 24, pos)
                  CALL colset(FRs, BKs)
                  CALL zwrscr(ZCmdna(i)(2:l), 24, pos + 1)
               ELSE
                  !                 normal display
                  CALL colset(FRs, BKs)
                  CALL zwrscr(ZCmdna(i)(1:l), 24, pos)
               END IF
               pos = pos + l
               !              keep track of valid commands
               ZCmdmx = ZCmdmx + 1
               string(1:2) = ":F"
               l = 3
               IF (j <= 9) THEN
                  !                 funcion keys 1 - 9
                  string(3:l) = char(j + 48)
               ELSE
                  !                 special case for function key 10
                  l = 4
                  string(3:l) = "10"
               END IF
               IF (Hcmd == 0) THEN
                  !                 no command highlighted, highlight function keys
                  CALL zwrscr(string(1:1), 24, pos)
                  CALL zwrvdr(string(2:l), 24, pos + 1)
               ELSE
                  !                 normal display
                  CALL zwrscr(string(1:l), 24, pos)
               END IF
               pos = pos + l
               CALL zwrscr(blnk2, 24, pos)
               pos = pos + 2
               j = 10
            END IF
            IF (j >= 10) EXIT Loop_1_1
         END DO Loop_1_1
      END IF
      IF (pos < 71 .AND. i < 26) GOTO 50
      i = 0
      Loop_1_2: DO
         i = i + 1
         IF (cmdisp(i) > 0) THEN
            !           command available but not yet displayed
            k = k + 1
            l = zlntxt(ZCmdna(i))
            IF (k == Hcmd) THEN
               !              highlight command
               CALL zwrvdr(ZCmdna(i)(1:l), 24, pos)
               !              absolute command value of current command
               Cmdval = i
            ELSE IF (Hcmd > 0) THEN
               !              in command select mode, highlight 1st characters
               CALL colset(FRd, BKs)
               CALL zwrscr(ZCmdna(i)(1:1), 24, pos)
               CALL colset(FRs, BKs)
               CALL zwrscr(ZCmdna(i)(2:l), 24, pos + 1)
            ELSE
               !              normal display
               CALL colset(FRs, BKs)
               CALL zwrscr(ZCmdna(i)(1:l), 24, pos)
            END IF
            pos = pos + l
            !           keep track of valid commands
            ZCmdmx = ZCmdmx + 1
            IF (pos < 79) THEN
               !              ok to put blanks
               CALL zwrscr(blnk2, 24, pos)
               pos = pos + 2
            END IF
         END IF
         IF (pos >= 76 .OR. i >= 26) THEN
            !         set to display next time
            IF (Hcmd > 0) lcmdst = 1
            EXIT Loop_1_2
         END IF
      END DO Loop_1_2
   ELSE IF (Hcmd == -1) THEN
      !     set to display next time
      lcmdst = 1
   END IF

   !  rewrite rest of command line
   IF (ZCmdst > 0 .OR. Hcmd < 0) THEN
      !     clear to end of old length
      i = 80 - pos + 1
      !         something to clear
      IF (i > 0) CALL zwrscr(blnk80(1:i), 24, pos)
   END IF
   ZCmdst = lcmdst
   !  restore cursor position
   CALL sccumv(ZCrlin, ZCrcol)

END SUBROUTINE zcmdis


SUBROUTINE zverif(Dattyp, Rmin, Rmax, Valid, Inval, Flen, Iwrt, Value, Ierr)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE hspf_numeric_constant_state, ONLY: r0max, &
         d0max
   USE hspf_zcntrl_state, ONLY: mxrsln, &
         rspstr
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  validate a data value field

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(1), INTENT(IN) :: Dattyp
   REAL, INTENT(IN) :: Rmin
   REAL, INTENT(IN) :: Rmax
   INTEGER, INTENT(IN) :: Valid
   INTEGER, INTENT(IN) :: Inval
   INTEGER, INTENT(IN) :: Flen
   INTEGER, INTENT(IN) :: Iwrt
   CHARACTER(*), INTENT(INOUT) :: Value
   INTEGER, INTENT(INOUT) :: Ierr

   !  + + + ARGUMENT DEFINITIONS + + +
   !  DATTYP - data type (I,R,D,C)
   !  RMIN   - minimum numeric value
   !  RMAX   - maximum numeric value
   !  VALID  - pointer to valid values
   !  INVAL  - pointer to invalid values
   !  FLEN   - field length
   !  IWRT   - indicates whether or not to write error message
   !  VALUE  - data value to be validate
   !  IERR   - error code (non-zero value means problems)

   !  + + + COMMON BLOCKS + + +
   !  control parameters

   !  numeric constants

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   !  2          ,USRLEV,PRMIND

   INTEGER :: cresp, i, ilen, ilst, ipos, ival, j, k, l, lgrp, nans, rchk, tresp, wndid
   CHARACTER(78) :: cval, string
   CHARACTER(1), DIMENSION(78) :: cval1
   REAL(KIND=REAL64) :: d, derr, dval
   REAL :: r, rerr, rval
   CHARACTER(1), DIMENSION(MXRSLN) :: strin1

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(cval1, cval)

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: chrdec
   REAL(KIND=REAL64), EXTERNAL :: chrdpr
   LOGICAL, EXTERNAL :: zckint
   INTEGER, EXTERNAL :: zlnstr, zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   !hnb      DATA RERR,DERR/-1.0E29,-1.0E29/

   !  + + + EXTERNALS + + +
   EXTERNAL carvar, chkanq, ggtglv, qupcas, wmspis, zckrea, zljust, zwrtb3

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   rerr = -R0max
   derr = -D0max
   wndid = 13

   IF (zlntxt(Value) >= 1) THEN
      !     assume correct
      Ierr = 0
      !     value to check
      cval = Value
      CALL zljust(cval)
      l = zlntxt(cval)
      IF (Dattyp == "I") THEN
         !        integer
         IF (l/=zlnstr(cval)) THEN
            !           not a number, has blanks
            Ierr = 1
         ELSE IF (index(cval, ",") > 0) THEN
            !           not a number, has comma
            Ierr = 1
         ELSE IF (.NOT.zckint(cval, i)) THEN
            !           not an integer
            Ierr = 1
         ELSE
            !           looks good
            rval = i
         END IF
      ELSE IF (Dattyp == "R") THEN
         !        real
         IF (l/=zlnstr(cval)) THEN
            !           not a number, has blanks
            Ierr = 1
         ELSE IF (index(cval, ",") > 0) THEN
            !           not a number, has comma
            Ierr = 1
         ELSE
            !           looks good, need to be sure
            rval = chrdec(l, cval1)
            !             whoops, didnt make it
            IF (rval <= rerr) Ierr = 1
         END IF
      ELSE IF (Dattyp == "D") THEN
         !        double precision
         IF (l/=zlnstr(cval)) THEN
            !           not a number, has blanks
            Ierr = 1
         ELSE IF (index(cval, ",") > 0) THEN
            !           not a number, has comma
            Ierr = 1
         ELSE
            !           looks good, need to be sure
            dval = chrdpr(l, cval1)
            !             whoops, didnt make it
            IF (dval <= derr) Ierr = 1
         END IF
         !        character, make no number check
      END IF

      !     check data range
      IF (Ierr == 0) THEN
         !        range reasonable
         IF (Dattyp/="C") THEN
            !           check integers, reals, or double precisions
            IF (Dattyp == "D") rval = REAL(dval, KIND=KIND(rval))
            CALL zckrea(Rmin, Rmax, rval, rchk)
            !             not in range
            IF (rchk/=1) Ierr = 1
         END IF
      END IF

      !         convert string entered to upper case for checking
      IF (Dattyp == "C") CALL qupcas(l, cval1)

      DO k = 1, 2
         string = " "
         IF (k == 1) THEN
            !           determine valid pointers
            CALL wmspis(Valid, ipos, ilen)
         ELSE
            !           determine invalid pointers
            CALL wmspis(Inval, ipos, ilen)
         END IF
         IF (Ierr == 0 .AND. ilen > 0) THEN
            !           assume not last time thru
            ilst = 0
            i = 1
            DO j = ipos, ipos + ilen - 1
               strin1(i) = RSpstr(j)
               i = i + 1
            END DO
            IF (strin1(1) == "?") THEN
               !              global values, get them
               i = 0
               CALL ggtglv(Flen, i, strin1, ilen)
            END IF

            nans = ilen / Flen
            IF (k == 1 .AND. Dattyp == "C") THEN
               !              do CHKANQ on input string, complete response not required
               CALL chkanq(nans, Flen, l, ilen, strin1, cval1, tresp, cresp)
               IF (tresp > 0 .AND. tresp <= nans .AND. cresp == 0) THEN
                  !                 valid response, no conflicts
                  ipos = (tresp - 1) * Flen + 1
                  !hnb              WRITE (VALUE,2000) (STRIN1(I),I=IPOS,IPOS+FLEN-1)
                  i = 1
                  DO j = ipos, ipos + Flen - 1
                     Value(i:i) = strin1(j)
                     i = i + 1
                  END DO
               ELSE
                  !                 problems, set to 'none'
                  Ierr = 1
                  Value = "none"
               END IF
            ELSE
               !              do checking requiring complete response
               !              (valid or invalid limited to 80 character total length)
               i = 0
               Loop_2_1: DO
                  !                 assume string is ok
                  Ierr = 0
                  !                 more to convert?
                  IF (ilst == 0) THEN
                     !                    you bet there is
                     CALL carvar(Flen, strin1(i * Flen + 1), Flen, string)
                     CALL zljust(string)
                  END IF
                  i = i + 1
                  !                 last time thru
                  IF (i == nans) ilst = 1

                  IF (Dattyp == "I") THEN
                     !                    integer
                     IF (zckint(string(1:Flen), ival)) THEN
                        !                       converts ok to integer
                        r = ival
                        !                     value in list not what we are looking for
                        IF ((r - rval) > 1.0E-5) Ierr = 1
                     ELSE
                        !                       conversion failed for value in file
                        WRITE(*, *) "BAD INTEGER (IN)VALID STRING"
                     END IF
                  ELSE IF (Dattyp == "R") THEN
                     !                    real
                     r = chrdec(Flen, strin1)
                     IF (r <= rerr) THEN
                        !                       conversion failed for value in file
                        WRITE(*, *) "BAD REAL (IN)VALID STRING"
                     ELSE IF ((r - rval) > 1.0E-5) THEN
                        !                       value in valid list not what we are looking for
                        Ierr = 1
                     END IF
                  ELSE IF (Dattyp == "D") THEN
                     !                    double precision
                     d = chrdpr(Flen, strin1)
                     IF (d <= derr) THEN
                        !                       conversion failed for value in file
                        WRITE(*, *) "BAD DOUBLE PRECISION (IN)VALID STRING"
                     ELSE IF ((d - dval) > 1.0E-5) THEN
                        !                       value in valid list not what we are looking for
                        Ierr = 1
                     END IF
                     !                    character type (invalid checking only)
                  ELSE IF (cval(1:l)/=string(1:Flen)) THEN
                     !                    value in list what we are looking for
                     Ierr = 1
                  END IF

                  IF (k == 2) THEN
                     !                    looking for invalid
                     IF (Ierr == 0) THEN
                        !                       found a match, problem
                        Ierr = 1
                        ilst = 1
                     ELSE IF (ilst == 1) THEN
                        !                       last one and havent found a match, okay
                        Ierr = 0
                     END IF
                  END IF

                  !                 more to convert?
                  !                 IF (ILST .EQ. 0) THEN
                  !                 you bet there is
                  !                 TSTR  = STRING(I*FLEN+1:80)
                  !                 STRING= TSTR
                  !                 CALL ZLJUST(STRING)
                  !                 END IF
                  IF (Ierr/=1 .OR. ilst/=0) EXIT Loop_2_1
               END DO Loop_2_1
            END IF
         END IF
      END DO

      IF (Ierr == 1 .AND. Iwrt == 1) THEN
         !        invalid input data
         lgrp = 75
         CALL zwrtb3(wndid, lgrp)
      END IF
   ELSE IF (Valid == 0 .AND. Inval == 0) THEN
      !     null field is ok
      Ierr = 0
   ELSE
      !     null field with valids, let user know its a problem
      Ierr = 1
      IF (Iwrt == 1) THEN
         !        show user error message
         lgrp = 76
         CALL zwrtb3(wndid, lgrp)
         !        put 'none' in field
         Value = "none"
      END IF
   END IF

END SUBROUTINE zverif


SUBROUTINE zwrtb2(Zb2txt, Zbxlen)
   USE hspf_zcntrl_state, ONLY: zb2len, &
         zb2f, &
         zb2n
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  write a message to middle box from specified text

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(78), DIMENSION(4), INTENT(IN) :: Zb2txt
   INTEGER, INTENT(IN), DIMENSION(4) :: Zbxlen

   !  + + + ARGUMENT DEFINITIONS + + +
   !  ZB2TXT - text to write
   !  ZBXLEN - length of each new line to write

   !  + + + COMMON BLOCKS + + +
   !  contains control parameters

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zwrtmn

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, ZB2n
      !         new line longer than old
      IF (Zbxlen(i) > ZB2len(i)) ZB2len(i) = Zbxlen(i)
   END DO
   !  write the box
   CALL zwrtmn(ZB2f, ZB2n, 0, Zb2txt, ZB2len)

END SUBROUTINE zwrtb2


SUBROUTINE zwrtb3(Wndid, Lgrp)
   USE hspf_screen_color_state, ONLY: &
         fre, &
         frs, &
         bke, &
         bks
   USE hspf_zcntrl_state, ONLY: &
         zerr, &
         zmesfl, &
         zsclu, &
         zescst, &
         zmslen, &
         zwn3id, &
         zgp3, &
         zcrlin, &
         zcrcol, &
         zmstxt, &
         zwnnam, &
         zitype, &
         zb3f, &
         zb3n
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  write a message to bottom box from WDM file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wndid
   INTEGER, INTENT(IN) :: Lgrp

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WNDID  - window id number
   !  LGRP   - group to get message from

   !  + + + COMMON BLOCKS + + +
   !  contains control parameters

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, initfg, j, olen, wndwrt
   CHARACTER(1), DIMENSION(78) :: obuff

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL colset, sccumv, wmsgtt, zdrwdw, zwrtmn

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Wndid >= 13) THEN
      !     error/warning condition text
      ZEscst = 1
      ZErr = 1
      wndwrt = 1
      !     set to error colors
      CALL colset(FRe, BKe)
   ELSE IF (Wndid == 12 .AND. ZErr == 0) THEN
      !     instruction text with no error condition
      wndwrt = 1
   ELSE
      !     dont write this text
      wndwrt = 0
   END IF

   IF (wndwrt == 1) THEN
      !     time to write all/part of bottom window
      IF (Wndid/=ZWn3id) THEN
         !        redraw bottom window
         CALL zdrwdw(ZItype, ZWnnam(Wndid), ZB3f - 1, 1, ZB3n + 2, 80, " ")
         ZWn3id = Wndid
      END IF

      IF (ZGp3/=Lgrp) THEN
         !        write text
         initfg = 1
         DO i = 1, 3
            !           text from wdm file
            olen = 78
            CALL wmsgtt(ZMesfl, ZSclu, Lgrp, initfg, olen, obuff, j)
            initfg = 0
            IF (olen > 0) THEN
               !              not a blank line
               WRITE(ZMstxt(i), 99001)(obuff(j), j = 1, olen)

               !              + + + OUTPUT FORMATS + + +
               99001 FORMAT(78A1)
            ELSE
               ZMstxt(i) = " "
            END IF
            j = i + 19
            !             write more than currently on screen
            IF (olen > ZMslen(i)) ZMslen(i) = olen
         END DO
         !        write the message
         CALL zwrtmn(ZB3f, ZB3n, 0, ZMstxt, ZMslen)
         !        new current group
         ZGp3 = Lgrp
      END IF
   END IF

   !  reset colors
   CALL colset(FRs, BKs)

   CALL sccumv(ZCrlin, ZCrcol)

END SUBROUTINE zwrtb3


SUBROUTINE zwrhlp(Messfl, Ghlp, Shlp, Wndid, Qhlp)
   USE hspf_zcntrl_state, ONLY: &
         zerr, &
         zescst, &
         zqufg, &
         zwn2id, &
         zhlpln, &
         zcmdst, &
         zhllin, &
         zhlcol, &
         zhllen, &
         zcrlin, &
         zcrcol, &
         zmntxt, &
         zhltxt, &
         zwnnam, &
         zhltx1, &
         zitype, &
         zb2f, &
         zb2n
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  display help information

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Ghlp
   INTEGER, INTENT(IN) :: Shlp
   INTEGER, INTENT(IN) :: Wndid
   INTEGER, INTENT(IN) :: Qhlp

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number for message file
   !  GHLP   - pointer to start of general help on WDM file
   !  SHLP   - pointer to start of specific option help
   !  WNDID  - id for window (help or tutor)
   !  QHLP   - flag indicating quick help
   !  (0 - show all help, 1 - show 1st four lines)

   !  + + + COMMON BLOCKS + + +
   !  control parameters

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: class, cont, dpos, drec, glen, hcnt, i, i0, i78, id, igky, iptr, itop, j, k, lgrp, &
         lwndid, mlen, nrec, olen, order, tlen

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL sccumv, wmsbcx, wmsbtr, wmsgte, zb2on, zcmdis, zcnter, zdrwdw, zgtkey, zwrtb2, zwrtb3, &
         zwrvdr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i78 = 78

   !  check the existence of help message
   iptr = 0
   IF (Shlp > 0) THEN
      !     specific help exists
      iptr = Shlp
   ELSE IF (Ghlp > 0) THEN
      !     general help exists, use it
      iptr = Ghlp
   END IF

   IF (iptr > 0) THEN
      !         turn off quiet
      IF (ZQufg == 1) CALL zb2on
      IF (ZWn2id/=Wndid) THEN
         !        set window id
         ZWn2id = Wndid
         !        draw the help box
         CALL zdrwdw(ZItype, ZWnnam(ZWn2id), ZB2f - 1, 1, ZB2n + 2, 80, " ")
      END IF

      !     display help message, a page at a time
      cont = 0
      50 IF (cont == 0) THEN
         !        split block control word for next help
         CALL wmsbcx(Messfl, iptr, drec, dpos, class, id, order, tlen)
         glen = 0
         mlen = 0
         itop = 1
         cont = 1
      END IF
      hcnt = 0
      DO i = 1, ZB2n
         IF (cont == 1) THEN
            !           get a line of text from message file
            CALL wmsgte(Messfl, tlen, i78, drec, dpos, glen, mlen, olen, ZHltx1(1, i), cont)
            hcnt = hcnt + 1
            !               new line longer than current line
            IF (olen > ZHlpln(i)) ZHlpln(i) = olen
         ELSE
            !           no more help
            ZHltxt(i) = " "
         END IF
      END DO
      !           just show 1st four lines
      IF (Qhlp == 1) cont = 0
      !     signal user to page
      lwndid = 12
      IF (cont == 1) THEN
         !        more help available below
         IF (itop == 0) THEN
            !           not at top, may review also
            lgrp = 73
         ELSE
            !           only below
            lgrp = 71
         END IF
      ELSE IF (itop == 0) THEN
         !        none below, may review above
         lgrp = 72
      ELSE
         !        no more pages of help
         lgrp = 0
      END IF
      IF (lgrp == 0) THEN
         !        center help
         i = i0
         CALL zcnter(ZB2n, i0, hcnt, ZHltxt, ZHlpln, i, i, j, k)
      END IF
      !     write a page of help
      CALL zwrtb2(ZHltxt, ZHlpln)
      IF (lgrp > 0) THEN
         !        erase valid commands
         ZCmdst = 1
         i = -1
         CALL zcmdis(i, j)
         IF (ZHllin > 0 .AND. ZHlcol > 0) THEN
            !           rehighlight current field
            i = ZHlcol + ZHllen - 1
            CALL zwrvdr(ZMntxt(ZHllin)(ZHlcol:i), ZHllin + 1, ZHlcol + 1)
         END IF
         !        user needs to tell what to do
         igky = 1
         !        assume no error
         ZErr = 0
         ZEscst = 0
         Loop_1_1: DO
            !               error box instead of instruction
            IF (igky == 0) lwndid = 13
            CALL zwrtb3(lwndid, lgrp)
            !           wait for keyboard interrupt
            CALL sccumv(ZCrlin, ZCrcol)
            CALL zgtkey(i, j)
            !           assume invalid key
            igky = 0
            IF (i == 4 .AND. j == 3) THEN
               !              f3, all done
               lgrp = 0
               igky = 1
               ZErr = 0
               ZEscst = 0
            ELSE IF (i == 2 .AND. j == 27) THEN
               !              escape, all done
               lgrp = 0
               igky = 1
               ZErr = 0
               ZEscst = 0
            ELSE IF (i == 3) THEN
               !              arrow or page
               IF (j == 1 .AND. itop == 0) THEN
                  !                 up a line
                  nrec = 5
                  igky = 1
                  CALL wmsbtr(Messfl, nrec, drec, dpos, mlen, glen, itop)
               ELSE IF (j == 2 .AND. cont == 1) THEN
                  !                 down a line
                  nrec = 3
                  igky = 1
                  CALL wmsbtr(Messfl, nrec, drec, dpos, mlen, glen, itop)
               ELSE IF (j == 7 .AND. itop == 0) THEN
                  !                 up a page
                  nrec = 8
                  igky = 1
                  CALL wmsbtr(Messfl, nrec, drec, dpos, mlen, glen, itop)
               ELSE IF (j == 8 .AND. cont == 1) THEN
                  !                 down a page
                  igky = 1
                  itop = 0
               END IF
            END IF
            IF (igky/=0) EXIT Loop_1_1
         END DO Loop_1_1
      END IF
      !     always try for more
      cont = 1
      IF (lgrp > 0) GOTO 50
   ELSE
      !     no help for this field
      lwndid = 13
      lgrp = 77
      CALL zwrtb3(lwndid, lgrp)
      IF (Qhlp == 1) THEN
         !        write a blank page of help
         DO i = 1, 4
            ZHltxt(i) = " "
            ZHlpln(i) = 1
         END DO
         CALL zwrtb2(ZHltxt, ZHlpln)
      END IF
   END IF

END SUBROUTINE zwrhlp


! SUBROUTINE zprtmn is unused by hspf90 and was moved to 'unused_by_hspf90/ZUTIL.F90'


SUBROUTINE zbldwr(Olen, String, Init, Iwrt, Donfg)
   USE hspf_zcntrl_state, ONLY: &
         mxscbf, &
         zerr, &
         zret, &
         zdtyp, &
         zclen, &
         zcwid, &
         zmnlen, &
         zhllin, &
         zhlcol, &
         zhllen, &
         zcrlin, &
         zcrcol, &
         zmntxt, &
         zmntx1, &
         zb1f, &
         zb1n, &
         zmnnli, &
         zmncsl
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  build a screen in the menu box, options are write and wait

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Olen
   CHARACTER(1), INTENT(IN), DIMENSION(*) :: String
   INTEGER, INTENT(IN) :: Init
   INTEGER, INTENT(IN) :: Iwrt
   INTEGER, INTENT(INOUT) :: Donfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !  OLEN   - length of string to write
   !  STRING - string to write
   !  INIT   - initialize screen, 0 - save old stuff,
   !  1 - initialize,
   !  -1 - overwrite last record
   !  IWRT   - write flag, -1 - dont write, 0 - write and wait,
   !  1 - write and dont wait
   !  DONFG  - user screen exit command

   !  + + + COMMON BLOCKS + + +
   !  control parameters

   !  + + + SAVES + + +
   INTEGER, SAVE :: lwrt

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i1, iget, j, lgrp, lmxscb, omncsl, prmind, prmval

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL anprgt, sccumv, zcnter, zdrwsc, zgtkyd, zscini, zstcma, zuncnt, zwrtmn

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   !  set local version of max screen buffer to remove
   !  any chance of parameter MXSCBF being modified
   lmxscb = MXSCBF

   IF (Init == 1) THEN
      !     initialize menu text
      CALL zscini
      !     not available commands
      !PRH  CALL ZSTCMA(1,0)
      CALL zstcma(6, 0)
      CALL zstcma(8, 0)
      CALL zstcma(9, 0)
      CALL zstcma(10, 0)
      CALL zstcma(11, 0)
      CALL zstcma(14, 0)
      CALL zstcma(15, 0)
      ZDtyp = 1
      !     draw the screen
      CALL zdrwsc
   ELSE IF (lwrt == 1) THEN
      !     uncenter
      CALL zuncnt(ZClen, ZCwid, ZHllen, lmxscb, ZMnnli, ZMntxt, ZMnlen, ZHllin, ZHlcol)
   END IF

   lwrt = Iwrt

   IF (Olen > 0) THEN
      !     have something to write
      !         write on next record
      IF (Init/=-1 .OR. ZMnnli == 0) ZMnnli = ZMnnli + 1

      WRITE(ZMntxt(ZMnnli), 99001)(String(i), i = 1, Olen)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(78A1)

      !         new line is longer
      IF (ZMnlen(ZMnnli) < Olen) ZMnlen(ZMnnli) = lenstr(Olen, ZMntx1(1, ZMnnli))
   END IF

   IF (Iwrt >= 0) THEN
      !     time to write things out, center text
      CALL zcnter(ZB1n, ZHllen, ZMnnli, ZMntxt, ZMnlen, ZHllin, ZHlcol, ZClen, ZCwid)

      IF (ZMnnli > ZB1n) THEN
         IF (Iwrt == 0) THEN
            !           start at top, page down available
            CALL zstcma(14, 1)
            CALL zstcma(15, 0)
            IF (ZMncsl > 1) THEN
               !              adjust lengths of lines
               DO i = 1, ZB1n
                  !                 reset length to erase current
                  IF (ZMnlen(i + ZMncsl - 1) > ZMnlen(i)) ZMnlen(i) = ZMnlen(i + ZMncsl - 1)
               END DO
            END IF
            ZMncsl = 1
         ELSE
            !           show most recent line written at bottom
            omncsl = ZMncsl
            ZMncsl = ZMnnli - ZB1n + 1
            IF (ZMncsl/=omncsl) THEN
               !              start line has changed
               j = omncsl + ZB1n - 1
               !               adjust length of newest line
               IF (j < 1) j = 1
               IF (ZMnlen(j) > ZMnlen(ZMnnli)) ZMnlen(ZMnnli) = ZMnlen(j)
            END IF
            !           page up available
            CALL zstcma(15, 1)
            CALL zstcma(14, 0)
         END IF
      END IF

      !     write a page of text
      CALL zwrtmn(ZB1f, ZB1n, 1, ZMntxt(ZMncsl), ZMnlen(ZMncsl))
      Loop_1_1: DO

         !        signal user to page
         IF (Iwrt == 0) THEN
            !           wait for a key
            iget = 1
            lgrp = 65
         ELSE IF (Iwrt == 1) THEN
            !           wait for computer
            iget = 0
            lgrp = 66
         END IF

         Donfg = 0
         IF (iget == 1) THEN
            !           wait for keyboard interrupt
            ZCrlin = 23
            ZCrcol = 80
            CALL sccumv(ZCrlin, ZCrcol)
            CALL zgtkyd(lgrp, i1, i, j)
            IF (i == 7) THEN
               !              mouse button
               ZRet = 1
            ELSE IF (i == 2 .AND. j == 13) THEN
               !              carriage return, see if we need to act on it
               prmind = 9
               CALL anprgt(prmind, prmval)
               !               user wants carriage return to act as Next
               IF (prmval == 3) ZRet = 1
            END IF
            IF (ZRet/=0) THEN
               !              all done
               Donfg = ZRet
            ELSE
               !              staying on this screen, assume no error
               ZErr = 0
            END IF
         ELSE
            !           waiting for computer, dont get key
            Donfg = 1
         END IF
         IF (Donfg/=0) EXIT Loop_1_1
      END DO Loop_1_1
   ELSE
      !     havent finished building screen
      Donfg = 0
   END IF

END SUBROUTINE zbldwr


SUBROUTINE zlimit
   USE hspf_numeric_constant_state, ONLY: r0min
   USE hspf_screen_field_state, ONLY: &
         crow, &
         cfld, &
         scol, &
         flen, &
         nmhdrw, &
         imin, &
         imax, &
         idef, &
         ccnt, &
         apos, &
         fdval, &
         fdinv, &
         rmin, &
         rmax, &
         rdef, &
         dmin, &
         dmax, &
         ddef, &
         fti, &
         ftr, &
         ftd, &
         ftf, &
         ftyp
   USE hspf_zcntrl_state, ONLY: &
         mxrsln, &
         zerr, &
         zmesfl, &
         zsclu, &
         zescst, &
         zdtyp, &
         zqufg, &
         zwn2id, &
         zhlpln, &
         zhllin, &
         zcrlin, &
         zcrcol, &
         zmntxt, &
         zhltxt, &
         rspstr, &
         zwnnam, &
         zmntx1, &
         zhltx1, &
         zitype, &
         zb2f, &
         zb2n
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  display limits for current field

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   !  contains control parameters
   !  contains screen parameters
   !  numeric constants

   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(10) :: cacces
   CHARACTER(11) :: cform
   CHARACTER(4) :: cnone
   INTEGER :: cresp, hlin, hpos, i, i1, i13, icnt, igky, ilen, ilin, ind, inone, irecl, j, just, &
         lgrp, llin, lpos, lwndid, namlen, opos, qflg, retcod, tlen, tlin, tresp, wdmflg
   CHARACTER(7) :: cstat
   CHARACTER(120) :: fsptxt
   INTEGER, DIMENSION(50) :: ipos
   CHARACTER(1), DIMENSION(78) :: istr
   CHARACTER(80) :: names
   REAL :: rchk, rnone
   CHARACTER(1), DIMENSION(MXRSLN) :: strin1, strmat
   CHARACTER(78) :: tmpstr

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   !hnb 2010 FORMAT (G13.4)

   EXTERNAL carvar, chkanq, chrchr, ckfspc, decchr, dprchr, fspars, gettxt, ggtglv, sccumv, &
         wmspis, zb2on, zcmdis, zdrwdw, zgtkey, zljust, zstrpr, zvalps, zwrtb2, zwrtb3

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   i13 = 13
   inone = -999
   rnone = -999.0
   cnone = "none"
   !hnb      RCHK  = 1.0E-5
   rchk = R0min
   qflg = 1

   !       turn off quiet
   IF (ZQufg == 1) CALL zb2on
   IF (ZWn2id/=8) THEN
      !     set window id
      !         indicates 'Limits' command was invoked, allow scrolling, if needed
      IF (ZWn2id == -1) qflg = 0
      ZWn2id = 8
      !     draw the limits window
      CALL zdrwdw(ZItype, ZWnnam(ZWn2id), ZB2f - 1, 1, ZB2n + 2, 80, " ")
   END IF

   hlin = 2
   ilin = 1
   ipos(1) = 1
   Loop_1_3: DO

      !     back here if multiple screen of limits
      DO i = 1, 4
         !        init help text
         ZHltxt(i) = " "
      END DO

      lgrp = 78
      ilen = 78
      IF (CFld == 0) CFld = 1
      ind = APos(CFld)
      IF (ind == 0) ind = 1
      IF (FTyp(CFld) == FTi) THEN
         !        integer field
         IF (IMin(ind)/=inone .OR. IMax(ind)/=inone .OR. IDef(ind)/=inone) THEN
            !           some limits exist
            CALL gettxt(ZMesfl, ZSclu, lgrp, ilen, ZHltx1(1, hlin))
            IF (IDef(ind)/=inone) THEN
               !              valid default exists
               WRITE(ZHltxt(hlin)(11:20), 99001) IDef(ind)
            ELSE
               !              put in 'none'
               ZHltxt(hlin)(11:14) = cnone
            END IF
            IF (IMin(ind)/=inone) THEN
               !              valid min exists
               WRITE(ZHltxt(hlin)(36:45), 99001) IMin(ind)
            ELSE
               !              put in 'none'
               ZHltxt(hlin)(36:39) = cnone
            END IF
            IF (IMax(ind)/=inone) THEN
               !              valid max exists
               WRITE(ZHltxt(hlin)(61:70), 99001) IMax(ind)
            ELSE
               !              put in 'none'
               ZHltxt(hlin)(61:64) = cnone
            END IF
            CALL zljust(ZHltxt(hlin)(11:20))
            CALL zljust(ZHltxt(hlin)(36:45))
            CALL zljust(ZHltxt(hlin)(61:70))
            hlin = hlin + 1
         END IF
      ELSE IF (FTyp(CFld) == FTr) THEN
         !        real field
         IF (abs(RMin(ind) - rnone) > rchk .OR. abs(RMax(ind) - rnone) > rchk .OR. abs(RDef(ind) - &
               rnone) &
               > rchk) THEN
            !           some limits exist
            CALL gettxt(ZMesfl, ZSclu, lgrp, ilen, ZHltx1(1, hlin))
            IF (abs(RDef(ind) - rnone) > rchk) THEN
               !              valid default exists
               !hnb           WRITE (ZHLTXT(HLIN)(11:23),2010) RDEF(IND)
               just = 1
               CALL decchr(RDef(ind), i13, just, tlen, ZHltxt(hlin)(11:23))
            ELSE
               !              put in 'none'
               ZHltxt(hlin)(11:14) = cnone
            END IF
            IF (abs(RMin(ind) - rnone) > rchk) THEN
               !              valid min exists
               !hnb           WRITE (ZHLTXT(HLIN)(36:48),2010) RMIN(IND)
               just = 1
               CALL decchr(RMin(ind), i13, just, tlen, ZHltxt(hlin)(36:48))
            ELSE
               !              put in 'none'
               ZHltxt(hlin)(36:39) = cnone
            END IF
            IF (abs(RMax(ind) - rnone) > rchk) THEN
               !              valid max exists
               !hnb           WRITE (ZHLTXT(HLIN)(61:73),2010) RMAX(IND)
               just = 1
               CALL decchr(RMax(ind), i13, just, tlen, ZHltxt(hlin)(61:73))
            ELSE
               !              put in 'none'
               ZHltxt(hlin)(61:64) = cnone
            END IF
            CALL zljust(ZHltxt(hlin)(11:23))
            CALL zljust(ZHltxt(hlin)(36:48))
            CALL zljust(ZHltxt(hlin)(61:73))
            hlin = hlin + 1
         END IF
      ELSE IF (FTyp(CFld) == FTd) THEN
         !        double precision field
         IF (abs(DMin(ind) - rnone) > rchk .OR. abs(DMax(ind) - rnone) > rchk .OR. abs(DDef(ind) - &
               rnone) &
               > rchk) THEN
            !           some limits exist
            CALL gettxt(ZMesfl, ZSclu, lgrp, ilen, ZHltx1(1, hlin))
            IF (abs(DDef(ind) - rnone) > rchk) THEN
               !              valid default exists
               !hnb           WRITE (ZHLTXT(HLIN)(11:23),2010) DDEF(IND)
               just = 1
               CALL dprchr(DDef(ind), i13, just, tlen, ZHltxt(hlin)(11:23))
            ELSE
               !              put in 'none'
               ZHltxt(hlin)(11:14) = cnone
            END IF
            IF (abs(DMin(ind) - rnone) > rchk) THEN
               !              valid min exists
               !hnb           WRITE (ZHLTXT(HLIN)(36:48),2010) DMIN(IND)
               just = 1
               CALL dprchr(DMin(ind), i13, just, tlen, ZHltxt(hlin)(36:48))
            ELSE
               !              put in 'none'
               ZHltxt(hlin)(36:39) = cnone
            END IF
            IF (abs(DMax(ind) - rnone) > rchk) THEN
               !              valid max exists
               !hnb           WRITE (ZHLTXT(HLIN)(61:73),2010) DMAX(IND)
               just = 1
               CALL dprchr(DMax(ind), i13, just, tlen, ZHltxt(hlin)(61:73))
            ELSE
               !              put in 'none'
               ZHltxt(hlin)(61:64) = cnone
            END IF
            CALL zljust(ZHltxt(hlin)(11:23))
            CALL zljust(ZHltxt(hlin)(36:48))
            CALL zljust(ZHltxt(hlin)(61:73))
            hlin = hlin + 1
         END IF
      ELSE IF (FTyp(CFld) == FTf) THEN
         !        file field
         cstat = "OLD"
         IF (FDval(CFld) > 0) THEN
            !           some file specs exist
            CALL wmspis(FDval(CFld), lpos, ilen)
            !           put specs from buffer into file specs string
            i = 120
            CALL carvar(ilen, RSpstr(lpos), i, fsptxt)
            CALL fspars(fsptxt, cstat, cacces, cform, irecl, names, wdmflg, retcod)
            namlen = zlntxt(names)
            IF (namlen > 0) THEN
               !              specific name required, show criteria
               IF (namlen > 64) THEN
                  !                 only so much room
                  i = 64
               ELSE
                  !                 use full length
                  i = namlen
               END IF
               tmpstr = " Valid Names: " // names(1:i)
            ELSE
               !              no name requirements
               tmpstr = " Any File Name is Acceptable"
            END IF
            i = zlntxt(tmpstr)
            IF (wdmflg/=1) THEN
               !              store string in help text
               j = (78 - i) / 2
               IF (j == 0) j = 1
               ZHltxt(hlin)(j:78) = tmpstr(1:i)
               !              must be WDM file, display indicator if possible
            ELSE IF (i < 68) THEN
               j = (78 - i - 11) / 2
               IF (j == 0) j = 1
               ZHltxt(hlin)(j:78) = tmpstr(1:i) // " (WDM file)"
            ELSE IF (i < 73) THEN
               ZHltxt(hlin) = tmpstr(1:i) // " (WDM)"
            END IF
         ELSE
            !           no specifications
            namlen = 0
            wdmflg = 0
         END IF
      END IF

      !     see about valid/invalid responses
      IF (FDval(CFld) > 0) THEN
         !        find valid values
         CALL wmspis(FDval(CFld), lpos, ilen)
         IF (FTyp(CFld)/=FTf) THEN
            !           fill in valid values
            i = 1
            DO j = lpos, lpos + ilen - 1
               strin1(i) = RSpstr(j)
               i = i + 1
            END DO

            IF (strin1(1) == "?") THEN
               !              global values, get them
               i = 0
               CALL ggtglv(FLen(CFld), i, strin1, ilen)
               icnt = ilen / FLen(CFld)
            ELSE
               icnt = CCnt(CFld)
            END IF
         END IF

         !        show matching valid responses if user has entered something
         IF (ZDtyp == 4) THEN
            !           parm2 field, offset includes header and data row number
            llin = NMhdrw + CRow
         ELSE
            !           other type field, offset is highlight line
            llin = ZHllin
         END IF
         tlen = 0
         IF (ZCrcol - 1/=SCol(CFld)) THEN
            !           user not at start of field, anything entered?
            tlen = zlntxt(ZMntxt(llin)(SCol(CFld):ZCrcol - 2))
            IF (tlen > 0 .AND. FTyp(CFld)/=FTf) THEN
               !              something entered
               CALL chrchr(tlen, ZMntx1(SCol(CFld), llin), istr)
               !              check for matches to valid responses
               i = 0
               opos = 1
               Loop_2_1: DO
                  !                 look through valid responses for matches to whats been entered
                  i = i + 1
                  lpos = FLen(CFld) * (i - 1) + 1
                  CALL chkanq(i1, FLen(CFld), tlen, FLen(CFld), strin1(lpos), istr, tresp, cresp)
                  IF (tresp > 0) THEN
                     !                    a match, put in valid string
                     CALL chrchr(FLen(CFld), strin1(lpos), strmat(opos))
                     opos = opos + FLen(CFld)
                  END IF
                  IF (i >= icnt) THEN
                     ilen = opos - 1
                     icnt = ilen / FLen(CFld)
                     EXIT Loop_2_1
                  END IF
               END DO Loop_2_1
            END IF
         END IF
         IF (FTyp(CFld) == FTf) THEN
            !           file type field
            IF (namlen > 0 .OR. tlen > 0) THEN
               !              compare user entry w/program specs, show available file names
               tmpstr = ZMntxt(llin)(SCol(CFld):SCol(CFld) + FLen(CFld) - 1)
               CALL ckfspc(tlen, tmpstr, namlen, names, MXRSLN, FLen(CFld), ilen, icnt, strmat)
            ELSE
               !              nothing entered/no specs to match (or status is new)
               icnt = 0
            END IF
         ELSE IF (tlen == 0) THEN
            !           nothing entered in field yet, display all valid responses
            CALL chrchr(ilen, strin1, strmat)
         END IF
         IF (icnt > 0) THEN
            !           matching responses, display them
            IF (ilin == 1) THEN
               !              at top of limits, how long are valid responses
               i = icnt * (FLen(CFld) + 2)
               IF (i > 200) THEN
                  !                 lots of valid values, determine total lines needed
                  CALL zvalps(ilen, strmat, FLen(CFld), icnt, ipos, tlin)
                  IF (hlin == 2) THEN
                     !                    use all available lines
                     IF (FTyp(CFld)/=FTf) THEN
                        !                       start at top
                        hlin = 1
                     ELSE
                        !                       move existing file text up one line
                        ZHltxt(hlin - 1) = ZHltxt(hlin)
                        ZHltxt(hlin) = " "
                     END IF
                  END IF
               ELSE IF (FTyp(CFld) == FTf) THEN
                  !                 down one line
                  hlin = hlin + 1
               END IF
               !              get "Valid" strings header from message file
               tlen = 9
               lgrp = 79
               CALL gettxt(ZMesfl, ZSclu, lgrp, tlen, ZHltx1(1, hlin))
               hpos = 11
            ELSE
               !              at some point in midst of valid responses
               ilen = ilen - ipos(ilin) + 1
               icnt = ilen / FLen(CFld)
               hlin = 1
               ZHltxt(hlin)(1:4) = "...,"
               hpos = 6
            END IF
            IF (ilen > 0) THEN
               !              valid strings to parse
               CALL zstrpr(ilen, strmat(ipos(ilin)), FLen(CFld), icnt, hpos, hlin, ZHltx1)
            ELSE
               !              no responses match current input string
               ZHltxt(hlin)(hpos:hpos + 31) = "No responses match input string."
            END IF
         END IF
         !           room for more
         IF (hlin < 4) hlin = hlin + 1
      END IF
      IF (FDinv(CFld) > 0 .AND. hlin <= 4) THEN
         !        invalid resps exist
         hpos = 11
         ilen = 9
         lgrp = 80
         CALL gettxt(ZMesfl, ZSclu, lgrp, ilen, ZHltx1(1, hlin))
         CALL wmspis(FDinv(CFld), lpos, ilen)
         i = 1
         DO j = lpos, lpos + ilen - 1
            strin1(i) = RSpstr(j)
            i = i + 1
         END DO

         IF (strin1(1) == "?") THEN
            !           global values, get them
            i = 0
            CALL ggtglv(FLen(CFld), i, strin1, ilen)
            icnt = ilen / FLen(CFld)
         ELSE
            icnt = CCnt(CFld)
         END IF
         CALL zstrpr(ilen, strin1, FLen(CFld), icnt, hpos, hlin, ZHltx1)
      END IF

      IF (hlin == 2 .AND. FTyp(CFld)/=FTf) THEN
         !        anything allowed
         IF (FTyp(CFld) == FTi) THEN
            lgrp = 81
         ELSE IF (FTyp(CFld) == FTr .OR. FTyp(CFld) == FTd) THEN
            lgrp = 82
         ELSE
            lgrp = 83
         END IF
         ilen = 78
         CALL gettxt(ZMesfl, ZSclu, lgrp, ilen, ZHltx1(1, hlin))
      END IF

      DO i = 1, 4
         !        set help lengths
         ZHlpln(i) = zlntxt(ZHltxt(i))
      END DO

      IF (qflg/=0) THEN
         !        just display one page
         lgrp = 0
         !        more than a page?
      ELSE IF (ilin > 1) THEN
         !        multiple screen of limits available
         IF (ilin + ZB2n > tlin) THEN
            !           at the bottom, none below
            lgrp = 72
         ELSE
            !           can back up or go down
            lgrp = 73
         END IF
      ELSE IF (hlin > 4) THEN
         !        multiple screens, but only only below
         lgrp = 71
      ELSE
         !        only single page of status
         lgrp = 0
      END IF

      !     write a page of limits
      CALL zwrtb2(ZHltxt, ZHlpln)

      IF (lgrp > 0) THEN
         !        erase valid commands
         i = -1
         CALL zcmdis(i, j)
         !        user needs to tell what to do
         igky = 1
         !        assume no error
         ZErr = 0
         ZEscst = 0
         !        id for instruction box
         lwndid = 12
         Loop_2_2: DO
            !             error box instead of instruction
            IF (igky == 0) lwndid = 13
            !           display instruction
            CALL zwrtb3(lwndid, lgrp)
            !           wait for keyboard interrupt
            CALL sccumv(ZCrlin, ZCrcol)
            CALL zgtkey(i, j)
            !           assume invalid key
            igky = 0
            IF (i == 4 .AND. j == 3) THEN
               !              f3, all done
               lgrp = 0
               igky = 1
               ZErr = 0
               ZEscst = 0
            ELSE IF (i == 2 .AND. j == 27) THEN
               !              escape, all done
               lgrp = 0
               igky = 1
               ZErr = 0
               ZEscst = 0
            ELSE IF (i == 3) THEN
               !              arrow or page
               IF (j == 1 .AND. ilin > 1) THEN
                  !                 up a line
                  igky = 1
                  ilin = ilin - 1
               ELSE IF (j == 2 .AND. ilin + ZB2n <= tlin) THEN
                  !                 down a line
                  igky = 1
                  ilin = ilin + 1
               ELSE IF (j == 7 .AND. ilin > 1) THEN
                  !                 up a page
                  igky = 1
                  ilin = ilin - ZB2n
                  IF (ilin < 1) ilin = 1
               ELSE IF (j == 8 .AND. ilin + ZB2n <= tlin) THEN
                  !                 down a page
                  igky = 1
                  ilin = ilin + ZB2n
                  !                 dont go past bottom
                  IF (ilin + ZB2n > tlin) ilin = ilin - ZB2n + 1
               END IF
            END IF
            IF (igky/=0) THEN
               hlin = ilin
               EXIT Loop_2_2
            END IF
         END DO Loop_2_2
      END IF
      IF (lgrp == 0) EXIT Loop_1_3
   END DO Loop_1_3

   !  + + + OUTPUT FORMATS + + +
   99001 FORMAT(i10)

END SUBROUTINE zlimit


SUBROUTINE zstrpr(Ilen, Istr, Flen, Ccnt, Hpos, Hlin, Ostr)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  parse string of responses into string with commas
   !  seperating the responses

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ilen
   CHARACTER(1), DIMENSION(Ilen), INTENT(IN) :: Istr
   INTEGER, INTENT(IN) :: Flen
   INTEGER, INTENT(IN) :: Ccnt
   INTEGER, INTENT(INOUT) :: Hpos
   INTEGER, INTENT(INOUT) :: Hlin
   CHARACTER(1), INTENT(INOUT), DIMENSION(78, 4) :: Ostr

   !  + + + ARGUMENT DEFINITIONS + + +
   !  ILEN   - length of input string
   !  ISTR   - input string of responses to parse
   !  FLEN   - max length for responses
   !  CCNT   - count of valid responses
   !  HPOS   - starting position in output string
   !  HLIN   - current output line in buffer from calling routine
   !  OSTR   - output string of parsed responses

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(3), SAVE :: chcont

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bpos, donfg, i, lcnt, llen, lpos, spos

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA chcont/".", ".", "."/

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   lpos = 0
   spos = 0
   bpos = 0
   lcnt = 0
   donfg = 0
   Loop_1_1: DO

      !     put commas in valid responses
      lpos = lpos + 1
      spos = spos + 1
      IF (Istr(lpos)/=" ") THEN
         !        put into output string
         Ostr(Hpos, Hlin) = Istr(lpos)
         Hpos = Hpos + 1
         !           done this string
         IF (spos == Flen) donfg = 1
      ELSE
         !        blank, done this string
         donfg = 1
      END IF
      IF (donfg == 1) THEN
         !        add comma, blank
         lcnt = lcnt + 1
         IF (lcnt < Ccnt) THEN
            !           not on last response
            Ostr(Hpos, Hlin) = ","
            Hpos = Hpos + 1
            IF (Hpos <= 76) THEN
               !              room to insert blank character
               Ostr(Hpos, Hlin) = " "
               Hpos = Hpos + 1
            END IF
            spos = 0
            bpos = bpos + Flen
            lpos = bpos
            donfg = 0
            llen = lenstr(Flen, Istr(lpos + 1))
            IF (Hpos + llen > 76) THEN
               !              start filling in next line
               Hlin = Hlin + 1
               IF (Hlin == 5) THEN
                  !                 out of room
                  lpos = Ilen + 1
                  !                 more responses left, indicate so with continuation marks
                  IF (Hpos <= 76) THEN
                     !                    enough room for 3 dots
                     i = 3
                     CALL chrchr(i, chcont, Ostr(Hpos, Hlin - 1))
                  ELSE
                     !                    may not be enough room for 3 dots
                     IF (Ostr(76, Hlin - 1) == " ") THEN
                        !                       use blank for 1st of 3 dots
                        i = 3
                        Hpos = 76
                     ELSE
                        !                       not enough room for 3 dots
                        i = 78 - Hpos + 1
                     END IF
                     CALL chrchr(i, chcont, Ostr(Hpos, Hlin - 1))
                  END IF
               ELSE
                  !                 reset position on next line
                  Hpos = 6
               END IF
            END IF
         ELSE
            !           all done
            lpos = Ilen + 1
         END IF
      END IF
      IF (lpos > Ilen) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE zstrpr


SUBROUTINE zcurmv(Group, Code, Zhlcol, Zhllen, Zcrlin, Zcrcol, Iswi, Icha, Zmntxt, Zmnlen)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  move cursor position based on keyboard input

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Group
   INTEGER, INTENT(IN) :: Code
   INTEGER, INTENT(IN) :: Zhlcol
   INTEGER, INTENT(IN) :: Zhllen
   INTEGER, INTENT(IN) :: Zcrlin
   INTEGER, INTENT(INOUT) :: Zcrcol
   INTEGER, INTENT(OUT) :: Iswi
   INTEGER, INTENT(OUT) :: Icha
   CHARACTER(78), INTENT(INOUT) :: Zmntxt
   INTEGER, INTENT(OUT) :: Zmnlen

   !  + + + ARGUMENT DEFINITIONS + + +
   !  GROUP  - specifies type of keyboard input
   !  CODE   - code specifying which key used for group type
   !  ZHLCOL - beginning highlight column for this field
   !  ZHLLEN - highlight length for this field
   !  ZCRLIN - current cursor line
   !  ZCRCOL - current cursor column
   !  ISWI   - flag indicating to switch to another field
   !  ICHA   - flag indicating field value has been changed
   !  ZMNTXT - text containing current field
   !  ZMNLEN - length of text in ZMNTXT

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL sccumv, zbeep, zwrvdr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Group == 2) THEN
      !     special character
      IF (Code == 13) THEN
         !        carriage return
         Iswi = 1
      ELSE IF (Code == 9) THEN
         !        tab
         Iswi = 1
      ELSE IF (Code == 8) THEN
         !        backspace
         Icha = 1
         i = Zhlcol + 1
         IF (Zcrcol <= i) THEN
            !           at beginning of field
            CALL zbeep
         ELSE
            !           move back a character
            Zcrcol = Zcrcol - 1
            CALL zwrvdr(" ", Zcrlin, Zcrcol)
            Zmntxt(Zcrcol - 1:Zcrcol - 1) = " "
            Zmnlen = zlntxt(Zmntxt)
         END IF
      END IF
      !     cursor movement keys
   ELSE IF (Code >= 1 .AND. Code <= 4) THEN
      !     arrows
      IF (Code == 3) THEN
         !        right arrow
         IF (Zcrcol < Zhlcol + Zhllen) THEN
            !           move within field
            Zcrcol = Zcrcol + 1
            CALL sccumv(Zcrlin, Zcrcol)
         ELSE
            !           switch fields
            Iswi = 1
         END IF
      ELSE IF (Code == 4) THEN
         !        left arrow
         IF (Zcrcol > Zhlcol + 1) THEN
            !           move within field
            Zcrcol = Zcrcol - 1
            CALL sccumv(Zcrlin, Zcrcol)
         ELSE
            !           switch fields
            Iswi = 1
         END IF
      ELSE
         !        always switch up or down
         Iswi = 1
      END IF
   ELSE IF (Code == 5) THEN
      !     home
      Zcrcol = Zhlcol + 1
      CALL sccumv(Zcrlin, Zcrcol)
   ELSE IF (Code == 6) THEN
      !     end
      i = zlntxt(Zmntxt(Zhlcol:Zhlcol + Zhllen - 1)) + 1
      !           at end of field
      IF (i > Zhllen) i = Zhllen
      Zcrcol = Zhlcol + i
   ELSE IF (Code == 7) THEN
      !     page up
      Iswi = 1
   ELSE IF (Code == 8) THEN
      !     page down
      Iswi = 1
   ELSE IF (Code == 9) THEN
      !     delete
      Icha = 1
      i = Zhlcol + Zhllen - 1
      !           move later characters
      IF (Zcrcol < i) Zmntxt(Zcrcol - 1:i - 1) = Zmntxt(Zcrcol:i)
      Zmntxt(i:i) = " "
      CALL zwrvdr(Zmntxt(Zhlcol:i), Zcrlin, Zhlcol + 1)
   END IF

END SUBROUTINE zcurmv


SUBROUTINE ztxini
   USE hspf_zcntrl_state, ONLY: gptr, &
         hptr, &
         zscnam, &
         zwnflg
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  initialize parameters for start of a text screen

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zipi, zstcma

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  set help to not available (both general and specific)
   GPtr = 0
   i = 64
   j = 0
   CALL zipi(i, j, HPtr)
   CALL zstcma(1, 0)
   !       initialize screen name
   IF (ZWnflg == 0) ZScnam = " "

END SUBROUTINE ztxini


SUBROUTINE zquiet
   USE hspf_zcntrl_state, ONLY: zdtyp, &
         zqufg, &
         zmnlen, &
         zwn2id, &
         zmntxt, &
         zb1f, &
         zb1n, &
         zb2n, &
         zmncsl
   IMPLICIT NONE(TYPE, EXTERNAL)
   EXTERNAL zdrwsc, zstcma, zwrmn1, zwrtmn

   !  + + + PURPOSE + + +
   !  turn on quiet mode

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (ZQufg/=1) THEN
      !     quiet flag on
      ZQufg = 1
      !     no middle window id
      ZWn2id = 0
      !     quiet option not now available
      CALL zstcma(20, 0)
      !     resize boxes
      ZB1n = ZB1n + ZB2n + 2
      ZB2n = 0
      !     redraw boxes
      CALL zdrwsc
      IF (ZDtyp/=4) THEN
         !        write a page of text
         CALL zwrtmn(ZB1f, ZB1n, 1, ZMntxt(ZMncsl), ZMnlen(ZMncsl))
      ELSE
         !        rewrite 2-d data screen
         CALL zwrmn1
      END IF
   END IF

END SUBROUTINE zquiet


SUBROUTINE zwindo
   USE hspf_screen_field_state, ONLY: crow, &
         cfld, &
         winflg, &
         wrow, &
         wfld
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  turn on window

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: lgrp, lwndid

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zstcma, zwrtb3

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  window flag on
   WInflg = 1
   !  set window row/field to current row/field
   WRow = CRow
   WFld = CFld
   !  write window instructions
   lwndid = 12
   lgrp = 86
   CALL zwrtb3(lwndid, lgrp)
   !  make window command unavailable
   CALL zstcma(9, 0)

END SUBROUTINE zwindo


SUBROUTINE zchrch(Len, Sptr, Cval, Rsplen, Rspstr, Ostr)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  copy a string, using a global value if needed

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   INTEGER, INTENT(IN) :: Sptr
   INTEGER, INTENT(IN) :: Cval
   INTEGER, INTENT(IN) :: Rsplen
   CHARACTER(1), DIMENSION(Rsplen), INTENT(IN) :: Rspstr
   CHARACTER(1), DIMENSION(Len), INTENT(INOUT) :: Ostr

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ilen, ipos

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, ggtglv, wmspis

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL wmspis(Sptr, ipos, ilen)

   IF (Rspstr(ipos) == "?") THEN
      !     global value, make temp copy
      CALL chrchr(Len, Rspstr(ipos), Ostr)
      !     get the global value
      CALL ggtglv(Len, Cval, Ostr, ilen)
   ELSE
      !     put current local value in field
      ipos = ipos + (Cval - 1) * Len
      CALL chrchr(Len, Rspstr(ipos), Ostr)
   END IF

END SUBROUTINE zchrch


SUBROUTINE zvalps(Ilen, Istr, Flen, Icnt, Istpos, Tlin)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Given a set of valid responses, determine the starting
   !  positions for each line as it will be displayed in the
   !  Limits window and determine the total number of lines needed.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ilen
   CHARACTER(1), DIMENSION(Ilen), INTENT(IN) :: Istr
   INTEGER, INTENT(IN) :: Flen
   INTEGER, INTENT(IN) :: Icnt
   INTEGER, DIMENSION(50), INTENT(OUT) :: Istpos
   INTEGER, INTENT(INOUT) :: Tlin

   !  + + + ARGUMENT DEFINITIONS + + +
   !  ILEN   - total length of valid responses
   !  ISTR   - character array of matching valid responses
   !  FLEN   - length of field for which limits are being displayed
   !  ICNT   - count of valid responses
   !  ISTPOS - position in input string of start of each output line
   !  TLIN   - total number of lines needed to display responses

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bpos, donfg, i, j, lcnt, llen, lpos, opos, spos

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   lpos = 0
   spos = 0
   bpos = 0
   opos = 11
   lcnt = 0
   donfg = 0
   i = 5
   j = 0
   CALL zipi(i, j, Istpos)
   Tlin = 1
   Istpos(Tlin) = 1
   Loop_1_1: DO

      !     put commas in valid responses
      lpos = lpos + 1
      spos = spos + 1
      IF (Istr(lpos)/=" ") THEN
         !        process this character
         opos = opos + 1
         !           done this string
         IF (spos == Flen) donfg = 1
      ELSE
         !        blank, done this string
         donfg = 1
      END IF
      IF (donfg == 1) THEN
         !        add comma, blank
         lcnt = lcnt + 1
         IF (lcnt < Icnt) THEN
            !           not on last response
            opos = opos + 1
            !             room to insert blank character
            IF (opos <= 76) opos = opos + 1
            spos = 0
            bpos = bpos + Flen
            lpos = bpos
            donfg = 0
            llen = lenstr(Flen, Istr(lpos + 1))
            IF (opos + llen > 76) THEN
               !              start filling in next line
               opos = 6
               Tlin = Tlin + 1
               Istpos(Tlin) = bpos + 1
            END IF
         ELSE
            !           all done
            lpos = Ilen + 1
         END IF
      END IF
      IF (lpos > Ilen) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE zvalps

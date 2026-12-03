!

SUBROUTINE ztutor(Terifl, Iback, Group, Code, Scrcnt, Errflg, Donlog, Ilen, Inbuff)
   USE hspf_zcntrl_state, ONLY: zitype
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  tutorial handling

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Terifl
   INTEGER, INTENT(IN) :: Iback
   INTEGER, INTENT(INOUT) :: Group
   INTEGER, INTENT(INOUT) :: Code
   INTEGER, INTENT(INOUT) :: Scrcnt
   INTEGER, INTENT(OUT) :: Errflg
   INTEGER, INTENT(INOUT) :: Donlog
   INTEGER, INTENT(OUT) :: Ilen
   CHARACTER(1), INTENT(INOUT), DIMENSION(80) :: Inbuff

   !  + + + ARGUMENT DEFINITIONS + + +
   !  TERIFL - file tutorial being read from
   !  IBACK  - integer equivalent for character indicating move back
   !  GROUP  - current character group type
   !  CODE   - current character code
   !  SCRCNT - count of screens allowed to move back
   !  ERRFLG - flag to stay in ZGTKEY
   !  DONLOG - user wants out of log file flag
   !  ILEN   - length of current input record
   !  INBUFF - current input record

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: i0, xlen, xpos, ylen, ypos

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bckscr, bcol, donfg, fcol, i, j, oxlen, oxpos, oylen, oypos, pcode, pgroup, tbcol, &
         tfcol
   CHARACTER(1), DIMENSION(80) :: lnbuff
   CHARACTER(78) :: tbuff
   CHARACTER(21) :: wndnam

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(tbuff, lnbuff)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chrint, lenstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA xpos, ypos, xlen, ylen, i0/5*0/

   !  + + + EXTERNALS + + +
   EXTERNAL colget, colset, getkey, zdrwdw, zrfrsh, zwrscr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Scrcnt == 0) THEN
      !     no current box
      xpos = 0
      ypos = 0
      xlen = 0
      ylen = 0
   END IF

   !  loop back to here on screen backup
   100 bckscr = 0
   i = 1
   pgroup = chrint(i, Inbuff(3))
   i = 2
   pcode = chrint(i, Inbuff(4))
   !  is this a tutor box
   IF (Group == 6) THEN
      !     yes, save current box
      oxpos = xpos
      oypos = ypos
      oxlen = xlen
      oylen = ylen
      !     get other parameters
      xpos = chrint(i, Inbuff(6))
      ypos = chrint(i, Inbuff(8))
      xlen = chrint(i, Inbuff(10))
      ylen = chrint(i, Inbuff(12))
      fcol = chrint(i, Inbuff(14))
      bcol = chrint(i, Inbuff(16))
      WRITE(wndnam, 99001)(Inbuff(i), i = 18, 38)

      !           tutor box moved, refresh
      IF (oxlen > 0 .AND. (xpos/=oxpos .OR. ypos/=oypos .OR. xlen/=oxlen .OR. ylen/=oylen)) THEN
         CALL zrfrsh(i0)
      END IF
      CALL colget(tfcol, tbcol)
      CALL colset(fcol, bcol)
      CALL zdrwdw(ZItype, wndnam, ypos - 1, xpos - 1, ylen + 2, xlen + 2, " ")
      DO i = 1, ylen
         !        get YLEN lines of text and put 'em in the window
         READ(Terifl, 99001)(lnbuff(j), j = 1, xlen)
         CALL zwrscr(tbuff(1:xlen), ypos + i - 1, xpos)
      END DO
      CALL colset(tfcol, tbcol)
   END IF
   donfg = 0
   Loop_1_2: DO
      !     get keyboard response until desired response is entered
      CALL getkey(Group, Code)
      !           convert character to upper case
      IF (Group == 1 .AND. (Code >= 97 .AND. Code <= 122)) Code = Code - 32

      IF (Group == 2 .AND. Code == 27 .AND. pgroup/=Group .AND. pcode/=Code) THEN
         !        user wants out
         Donlog = 1
         donfg = 1
         Errflg = 1
         !        refresh screen
         CALL zrfrsh(i0)
      ELSE IF (pgroup == 0 .OR. (pgroup == Group .AND. pcode == Code) .OR. (Code == Iback .AND. &
               Scrcnt > 0) &
               ) THEN
         !        met desired response or backing up when allowed
         donfg = 1
      END IF
      IF (donfg/=0) THEN

         IF (Donlog == 0) THEN
            !           how about backing up?
            IF (Code == Iback .AND. Scrcnt > 0) THEN
               !              turn on back up flag
               bckscr = 1
               !              decrement number of screens allowed to back up
               Scrcnt = Scrcnt - 1
               !              back up in log file number of lines for this screen
               DO j = 1, ylen
                  BACKSPACE(Terifl)
               END DO
               Loop_2_1: DO

                  !                 back up through file until # directive found
                  BACKSPACE(Terifl)
                  BACKSPACE(Terifl)
                  i = 80
                  READ(Terifl, 99001)(Inbuff(j), j = 1, i)
                  Ilen = lenstr(i, Inbuff)
                  IF (Inbuff(1) == "#" .AND. Inbuff(2) == "6") THEN
                     Group = 6
                     !                    stay in this loop
                     Errflg = 1
                     EXIT Loop_2_1
                  END IF
               END DO Loop_2_1
            ELSE IF (pgroup == 0) THEN
               !              increment number of screens allowed to back up
               Scrcnt = Scrcnt + 1
               !              stay in this loop
               Errflg = 1
            ELSE
               !              reset flag and screens allowed to back up
               Errflg = 0
               Scrcnt = 0
            END IF
            Ilen = 0
         ELSE
            !           dont want to backup, want out
            bckscr = 0
            Scrcnt = 0
         END IF
         IF (bckscr == 0) EXIT Loop_1_2
         GOTO 100
      END IF
   END DO Loop_1_2

   !  + + + INPUT FORMATS + + +
   99001 FORMAT(80A1)

END SUBROUTINE ztutor


SUBROUTINE zrfrsh(Refopt)
   USE hspf_zcntrl_state, ONLY: &
         zmnlen, &
         zmslen, &
         zwn2id, &
         zwn3id, &
         zhlpln, &
         zstlen, &
         zstcsl, &
         zxplen, &
         zxpcsl, &
         zmntxt, &
         zhltxt, &
         zmstxt, &
         zsttxt, &
         zxptxt, &
         zapnam, &
         zscnam, &
         zwnnam, &
         zitype, &
         zb1f, &
         zb2f, &
         zb3f, &
         zb1n, &
         zb2n, &
         zb3n, &
         zmncsl
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  refresh all or part of screen

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Refopt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  REFOPT - what to refresh - 0:all, 1:box1, 2:box2, 3:box3

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zdrwdw, zwrtb2, zwrtmn

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Refopt == 0 .OR. Refopt == 1) THEN
      !     top window (box 1)
      CALL zdrwdw(ZItype, ZScnam, ZB1f - 1, 1, ZB1n + 2, 80, ZApnam)
      !     write text
      CALL zwrtmn(ZB1f, ZB1n, 1, ZMntxt(ZMncsl), ZMnlen(ZMncsl))
   END IF

   IF ((Refopt == 0 .OR. Refopt == 2) .AND. ZWn2id/=0) THEN
      !     redraw middle window (box2)
      CALL zdrwdw(ZItype, ZWnnam(ZWn2id), ZB2f - 1, 1, ZB2n + 2, 80, " ")
      !     write the text
      IF (ZWn2id == 7 .OR. ZWn2id == 8 .OR. ZWn2id == 10) THEN
         !        help or limits or command
         CALL zwrtb2(ZHltxt, ZHlpln)
      ELSE IF (ZWn2id == 11) THEN
         !        xpad
         CALL zwrtb2(ZXptxt(ZXpcsl), ZXplen(ZXpcsl))
      ELSE IF (ZWn2id == 6) THEN
         !        status
         CALL zwrtb2(ZSttxt(ZStcsl), ZStlen(ZStcsl))
      END IF
   END IF

   IF (Refopt == 0 .OR. Refopt == 3) THEN
      !     redraw bottom window (box 3)
      CALL zdrwdw(ZItype, ZWnnam(ZWn3id), ZB3f - 1, 1, ZB3n + 2, 80, " ")
      !     write the text
      CALL zwrtmn(ZB3f, ZB3n, 0, ZMstxt, ZMslen)
   END IF

END SUBROUTINE zrfrsh


SUBROUTINE zmvmse(Mrow, Mcol, Nfld)
   USE hspf_response_state, ONLY: &
         nans, &
         zoplin, &
         zopcol, &
         zoplen
   USE hspf_screen_field_state, ONLY: nflds, &
         scol, &
         flen, &
         flin
   USE hspf_zcntrl_state, ONLY: zdtyp, &
         zclen, &
         zcwid
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  find field based on input from mouse

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Mrow
   INTEGER, INTENT(IN) :: Mcol
   INTEGER, INTENT(INOUT) :: Nfld

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MROW   - row where mouse was clicked
   !  MCOL   - column where mouse was clicked
   !  NFLD   - 0:no match, > 0: matched live field - current changed

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   !  control parameters
   !  screen control parameters

   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ians, ilc, irc, irw

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Nfld = 0

   WRITE(99, *) "ZMVMSE:", ZDtyp, Mrow, Mcol

   IF (ZDtyp == 2) THEN
      ians = 0
      Loop_1_1: DO
         ians = ians + 1
         irw = ZOplin(ians) + ZClen + 1
         ilc = ZOpcol(ians) + ZCwid + 1
         irc = ilc + ZOplen(ians) - 1
         IF (irw == Mrow) THEN
            !           correct row
            !             correct column
            IF (ilc <= Mcol .AND. irc >= Mcol) Nfld = ians
         END IF
         IF (Nfld/=0 .OR. ians >= NAns) EXIT Loop_1_1
      END DO Loop_1_1
   ELSE IF (ZDtyp >= 3) THEN
      !     parm1 or 2
      ians = 0
      Loop_1_2: DO
         ians = ians + 1
         !        offset because mouse counts frame
         irw = FLin(ians) + 1
         ilc = SCol(ians) + 1
         irc = ilc + FLen(ians) - 1
         WRITE(99, *) "       ", ians, irw, ilc, irc, NFlds
         IF (irw == Mrow .OR. ZDtyp == 4) THEN
            !           correct row
            !             correct column
            IF (ilc <= Mcol .AND. irc >= Mcol) Nfld = ians
         END IF
         IF (Nfld/=0 .OR. ians >= NFlds) EXIT Loop_1_2
      END DO Loop_1_2
   END IF

END SUBROUTINE zmvmse


SUBROUTINE zcmmse(Mcol, Ncmd)
   USE hspf_zcntrl_state, ONLY: zcmdav, &
         zfkey, &
         zcmdna
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  find command based on input from mouse

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Mcol
   INTEGER, INTENT(INOUT) :: Ncmd

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MCOL   - column where mouse was clicked
   !  NCMD   - 0:no match, > 0: matched live command

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(26) :: cmdisp
   INTEGER :: icmd, icol, ifun, ilen, imax, iopt

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Ncmd = 0
   icmd = 0
   icol = 0
   imax = 26
   CALL zipi(imax, Ncmd, cmdisp)
   !  loop
   iopt = 0
   Loop_1_2: DO
      icmd = icmd + 1
      IF (ZCmdav(icmd) > 0) THEN
         !        command available
         IF (cmdisp(icmd) == 0) THEN
            !           not yet acct for, assigned to a function key?
            ifun = 0
            ilen = 0
            Loop_2_1: DO
               !              check associated function key
               ifun = ifun + 1
               IF (ZFkey(ifun) == icmd) THEN
                  WRITE(99, *) "ZCMMSE:funky match", icmd
                  !                 command assigned to function key
                  ilen = 3
                  IF (ifun >= 10) ilen = ilen + 1
                  ifun = 13
                  cmdisp(icmd) = 1
               END IF
               IF (ifun >= 12) EXIT Loop_2_1
            END DO Loop_2_1
         ELSE
            WRITE(99, *) "ZCMMSE:other match", icmd, cmdisp(icmd), iopt
         END IF
         IF ((iopt == 1 .AND. cmdisp(icmd) == 0) .OR. (iopt == 0 .AND. cmdisp(icmd) == 1)) THEN
            ilen = zlntxt(ZCmdna(icmd)) + ilen
            IF (Mcol > icol .AND. Mcol <= icol + ilen) THEN
               Ncmd = icmd
               WRITE(99, *) "ZCMMSE:", Mcol, Ncmd, iopt, cmdisp(icmd)
            ELSE
               icol = icol + ilen + 2
            END IF
         END IF
      END IF
      IF (icmd == imax .AND. iopt == 0) THEN
         !        check commands without associated function keys
         iopt = 1
         icmd = 0
      END IF
      IF (Ncmd/=0 .OR. icmd >= imax) EXIT Loop_1_2
   END DO Loop_1_2

END SUBROUTINE zcmmse

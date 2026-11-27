!

SUBROUTINE zgtkey(Group, Code)
   USE hspf_terminal_file_state, ONLY: terifl, &
         tempfl, &
         logfl
   USE hspf_screen_field_state
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  calls system specific routine to get keyboard response
   !  and performs macro/input log functions

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Group
   INTEGER, INTENT(INOUT) :: Code

   !  + + + ARGUMENT DEFINITIONS + + +
   !  GROUP  - key group number:
   !  =1 printable character
   !  =2 unprintable character
   !  =3 arrow key
   !  CODE= 1 - up,  2 - down,  3 - right, 4 - left, 5 - home,
   !  6 - end, 7 - pg up, 8 - pg dn, 9 - del,  10 - ins
   !  =4 function keys
   !  CODE   - ASCII code, arrow key code or function key number

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +
   INTEGER, SAVE :: i0, i1, i80, iback, ilen, logcnt, logflg, logmax, olen, scrcnt, winfg
   INTEGER, SAVE :: iesc, ilogfl, messfl, sclu
   CHARACTER(1), DIMENSION(80), SAVE :: inbuff, obuff
   INTEGER, DIMENSION(3), SAVE :: logifl

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: crlf, donfg, donlog, errflg, i, ios, ipause, j, jlen
   CHARACTER(1), DIMENSION(1) :: ctmp
   CHARACTER(64) :: lgflnm
   LOGICAL :: lopen
   INTEGER, DIMENSION(2) :: sgrp
   CHARACTER(78) :: tbuff
   CHARACTER(21) :: wndnam

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(tbuff, inbuff)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chrint, lenstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA inbuff, obuff/80*" ", 80*" "/
   DATA i0, i1, i80, ilen, iback, olen/0, 1, 80, 0, 60, 0/
   DATA logcnt, logmax, logflg, winfg, scrcnt/0, 3, -1, 0, 0/

   !  + + + EXTERNALS + + +
   EXTERNAL anprgt, carvar, chrdel, getfun, getkey, intchr, macwin, qfclos, sccumv, scprbf, zbeep, &
         & zipc, ztutor, zwrmn1, zwrscr, zwrvdr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   BLnk = " "
   errflg = 0

   IF (logflg <= 0) THEN
      !     get character for indicating log file
      i = 6
      CALL anprgt(i, ilogfl)
      !     get character for indicating escape
      i = 7
      CALL anprgt(i, iesc)
      !     get character for indicating pause
      i = 8
      CALL anprgt(i, ipause)
      !     get message file unit number
      i = -1
      CALL anprgt(i, messfl)
      sclu = 4
      !     is the log file open for use?
      INQUIRE(UNIT = LOgfl, OPENED=lopen)
      IF (lopen .EQV. .TRUE.) THEN
         !        yes, its open
         logflg = 1
         WRITE(99, *) "* output log file is open on", LOgfl
      ELSE
         !        no log file in use
         logflg = 0
         WRITE(99, *) "* no output log file is open on", LOgfl
      END IF
   ELSE IF (LOgfl == 0) THEN
      !     no output log file, turn the log flag off
      logflg = 0
      WRITE(99, *) "* no output log file is open 2"
   END IF

   IF (TErifl/=TEmpfl .AND. logcnt == 0) THEN
      !     log file was opened externally, set to first LOGIFL
      logcnt = logcnt + 1
      logifl(logcnt) = TErifl
      WRITE(99, *) "* using external input log file", TErifl
   END IF
   donlog = 0
   Loop_1_2: DO
      !     loop to get input
      IF (donlog == 1) THEN
         !        end of input from log file
         IF (TErifl == TEmpfl) THEN
            !           at end of input file from terminal
            STOP "*** FATAL ERROR - END OF INPUT FILE FROM KEYBOARD"
         ELSE
            !           flush input buffer
            ilen = 0
            !           close current input log file
            WRITE(99, *) "* close input log file", logcnt, logifl(logcnt)
            j = 0
            CALL qfclos(logifl(logcnt), j)
            !           decrement number of log files open
            logcnt = logcnt - 1

            IF (logcnt == 0) THEN
               !              end of all log files, signal read from terminal
               TErifl = TEmpfl
               wndnam = "Macro end"
               sgrp(1) = 5
               sgrp(2) = 6
               CALL macwin(messfl, sclu, sgrp, ZItype, wndnam)
               !              set window overwrote part of screen flag to yes
               winfg = 1
               WRITE(99, *) "* back to keyboard input"
            ELSE
               !              back to log file
               TErifl = logifl(logcnt)
               WRITE(99, *) "* use input log file", logcnt, logifl(logcnt)
            END IF
         END IF

         IF (TErifl == TEmpfl) THEN
         END IF
         !        not at end of log file
         donlog = 0
      END IF
      !     time to get input
      !         returned here from bad log file name, reset and try again
      IF (errflg < 0) ilen = 0
      errflg = 0
      IF (ilen == 0) THEN
         !        nothing in the type ahead buffer, read from user now
         IF (TErifl/=TEmpfl) THEN
            !           read a string from log file
            READ(TErifl, 99001, END=10)(inbuff(j), j = 1, i80)
            ilen = lenstr(i80, inbuff)
            GOTO 20
            !           nothing more in log file
            10 donlog = 1
            ilen = 0
            !           force more input
            errflg = 1
         ELSE
            !           get keyboard input from system specific call
            ilen = 1
            CALL getkey(Group, Code)
            IF (Group == 1 .AND. Code == iesc) THEN
               !              alternative escape
               Group = 2
               Code = 27
            END IF
            IF (Code == ilogfl) THEN
               !              a log file has been specificd
               !              clear current highlight
               IF (ZDtyp == 4) THEN
                  !                 parm2 field highlight
                  j = NMhdrw + CRow
               ELSE
                  !                 other highlight
                  j = ZHllin
               END IF
               !               highlight available to clear, do it
               IF (j > 0) CALL zwrscr(ZMntxt(j)(ZHlcol:ZHlcol + ZHllen - 1), ZHllin + 1, ZHlcol + 1)
               wndnam = "Macro name"
               sgrp(1) = 8
               sgrp(2) = -1
               CALL macwin(messfl, sclu, sgrp, ZItype, wndnam)
               !              move cursor to first position
               i = 4
               j = 11
               CALL sccumv(i, j)
               !              use dummy write to get cursor to move
               crlf = 2
               jlen = 0
               ctmp(1) = " "
               CALL scprbf(jlen, jlen, crlf, ctmp)
               !              read name of log file a character at a time from keyboard
               donfg = 0
               Loop_2_1: DO
                  CALL getkey(Group, Code)
                  IF (Group == 1 .AND. Code == iesc) THEN
                     !                    alternative escape
                     Group = 2
                     Code = 27
                  END IF
                  IF (Group == 1) THEN
                     !                    printable character
                     ilen = ilen + 1
                     inbuff(ilen) = char(Code)
                     !                    be sure cursor in right spot
                     CALL sccumv(i, j)
                     !                    echo character
                     crlf = 1
                     jlen = 1
                     CALL scprbf(jlen, i1, crlf, inbuff(ilen))
                     !                    move cursor
                     j = j + 1
                     CALL sccumv(i, j)
                  ELSE IF (Group == 2 .AND. Code == 8) THEN
                     !                    backspace
                     IF (ilen > 1) THEN
                        !                       move cursor back
                        j = j - 1
                        CALL sccumv(i, j)
                        inbuff(ilen) = BLnk
                        !                       echo highlighted blank
                        CALL zwrvdr(inbuff(ilen), i, j)
                        ilen = ilen - 1
                     ELSE
                        !                       cant go back further
                        CALL zbeep
                     END IF
                     !                    be sure cursor in right spot
                     CALL sccumv(i, j)
                  ELSE IF (Group == 2 .AND. Code == 27) THEN
                     !                    escape
                     donfg = 1
                     ilen = 0
                     winfg = 1
                     errflg = -1
                  ELSE IF (Group == 2 .AND. Code == 13) THEN
                     !                    enter, try name
                     donfg = 1
                  END IF
                  IF (donfg/=0) THEN

                     IF (ilen > 0) THEN
                        !                       reset code for new logfile
                        Code = ilogfl
                        Group = 1
                     END IF
                     !                    rehighlight current field
                     IF (ZDtyp == 4) THEN
                        !                       parm2 field highlight
                        j = NMhdrw + CRow
                     ELSE
                        !                       other highlight
                        j = ZHllin
                     END IF
                     !               highlight available to relight, do it
                     IF (j > 0) CALL zwrvdr(ZMntxt(j)(ZHlcol:ZHlcol + ZHllen - 1), ZHllin + 1, &
                           ZHlcol + 1)
                     EXIT Loop_2_1
                  END IF
               END DO Loop_2_1
            ELSE
               !              normal keyboard input
               ilen = 0
            END IF
         END IF

         20 IF (winfg > 0) THEN
            !           rewrite top part of screen
            IF (ZDtyp == 4) THEN
               !              special rewrite for parm2 screen
               CALL zwrmn1
            ELSE
               !              just rewrite first five lines of menu text
               DO i = 1, 5
                  CALL zwrscr(ZMntxt(i), i + 1, 2)
               END DO
            END IF
            !           reset window overwrote part of screen flag to no
            winfg = 0
         END IF
      END IF

      IF (TErifl/=TEmpfl .AND. donlog == 0) THEN
         !        convert log file input to group/code
         IF (inbuff(1) == "#") THEN
            !           unprintable, need to convert
            Group = chrint(i1, inbuff(2))
            IF (Group < 5) THEN
               !              not pause or tutor display, continue to read input
               j = 2
               Code = chrint(j, inbuff(3))
               CALL zipc(ilen, BLnk, inbuff)
               ilen = 0
            ELSE
               !              set code to not be processed
               Code = -1
            END IF
         ELSE
            !           standard text, take next character
            Group = 1
            Code = ichar(inbuff(1))
            IF (Code/=ilogfl .AND. ilen > 0) THEN
               !              remove a character from buffer
               CALL chrdel(ilen, i1, inbuff)
               ilen = ilen - 1
            END IF
         END IF
      END IF

      IF (Code == ilogfl .AND. donlog == 0) THEN
         !        input now to come from a log file
         IF (logcnt >= logmax) THEN
            !           log files are all busy right now, try again later please
            WRITE(99, *) "* sorry, too many input log files open", logcnt
            wndnam = "Macro opening problem"
            sgrp(1) = 9
            sgrp(2) = 7
            CALL macwin(messfl, sclu, sgrp, ZItype, wndnam)
            !           set window overwrote part of screen flag to yes
            winfg = 1
         ELSE
            !           go ahead try to start using a new log file
            logcnt = logcnt + 1
            IF (ilen > 0) THEN
               !              delete leading @ sign
               CALL chrdel(ilen, i1, inbuff)
               jlen = ilen - 1
            ELSE
               jlen = 0
            END IF
            IF (jlen > 0) THEN
               !              log file name was entered
               WRITE(99, *) "* open input logfile, name length is", jlen
               j = 64
               CALL carvar(jlen, inbuff, j, lgflnm)
               CALL getfun(i1, logifl(logcnt))
               OPEN(UNIT = logifl(logcnt), FILE=lgflnm, STATUS="OLD", IOSTAT=ios, ERR=25)
               WRITE(99, *) "  ok open of logfile", logcnt
               WRITE(99, *) "  on unit           ", logifl(logcnt)
               WRITE(99, *) "  other units       ", TErifl, TEmpfl, LOgfl
               GOTO 30

               !              get here on log file open error
               25 WRITE(99, *) "** log file open error", ios
               errflg = -1

            ELSE
               !              blank name after @
               WRITE(99, *) "** no name of log file to open"
               errflg = -1
            END IF

            30 IF (errflg == 0) THEN
               !              ok open of log file
               TErifl = logifl(logcnt)
               !              read first record of log file
               READ(TErifl, 99001, END=35)(inbuff(j), j = 1, i80)
               ilen = lenstr(i80, inbuff)
               GOTO 40
               !              nothing in log file
               35 donlog = 1
               ilen = 0
               !              force more input
               40 errflg = 1
            ELSE
               !              problem opening log file
               wndnam = "Macro opening problem"
               sgrp(1) = 9
               sgrp(2) = 0
               CALL macwin(messfl, sclu, sgrp, ZItype, wndnam)
               !              dont add log file
               logcnt = logcnt - 1
            END IF
            !           set window overwrote part of screen flag to yes
            winfg = 1
         END IF
      END IF

      IF ((Group == 5 .OR. Group == 6) .AND. donlog == 0) THEN
         !        tutorial
         CALL ztutor(TErifl, iback, Group, Code, scrcnt, errflg, donlog, ilen, inbuff)
      ELSE
         !        reset number of screens to back up if not a tutor directive
         scrcnt = 0
      END IF

      !     need to read more?
      IF (errflg == 0) THEN

         !        LRNFG= 0
         !        IF (INBUFF(1).EQ.LEARN) THEN
         !        learn flag found
         !        IF (TERIFL.NE.TEMPFL) THEN
         !        LRNFG= 1
         !        write a bell to tell user to type
         !        CBELL(1)= CHAR(7)
         !        CALL SCPRST(I1,CBELL)
         !        read from user
         !        READ (TEMPFL,1000) (INBUFF(J),J=1,I80)
         !        ILEN= LENSTR(I80,INBUFF)
         !        ELSE
         !        LRNFG= 2
         !        CALL CHRDEL (LEN,I1,INBUFF)
         !        IF (LOGFLG.NE.0) WRITE (LOGFL,1000) LEARN
         !        END IF
         !        END IF

         IF (logflg/=0) THEN
            !           output log file in use, put input to output log file with buffer
            IF (Group/=1) THEN
               !              unprintable character, convert to group/code
               IF (olen > 0) THEN
                  !                 output existing buffer
                  WRITE(LOgfl, 99001)(obuff(i), i = 1, olen)
                  !                 clear out buffer
                  CALL zipc(olen, BLnk, obuff)
               END IF
               obuff(1) = "#"
               CALL intchr(Group, i1, i0, j, obuff(2))
               IF (Group == 7) THEN
                  i = 5
               ELSE
                  i = 2
               END IF
               CALL intchr(Code, i, i0, j, obuff(3))
               !           get rid of blank
               IF (obuff(3) == BLnk) obuff(3) = "0"
               olen = i + 2
               WRITE(LOgfl, 99001)(obuff(i), i = 1, olen)
               !              clear out buffer
               CALL zipc(olen, BLnk, obuff)
               olen = 0
               !              standard text
            ELSE IF (Code/=ilogfl) THEN
               !              character is not @, ok to put to log file
               olen = olen + 1
               obuff(olen) = char(Code)
               IF (olen > 79) THEN
                  !                 buffer full, write to log file
                  WRITE(LOgfl, 99001)(obuff(i), i = 1, olen)
                  !                 clear out buffer
                  CALL zipc(ilen, BLnk, obuff)
                  olen = 0
               END IF
            END IF
         END IF
         EXIT Loop_1_2
      END IF
   END DO Loop_1_2

   !  + + + INPUT FORMATS + + +
   99001 FORMAT(80A1)

END SUBROUTINE zgtkey


SUBROUTINE macwin(Messfl, Sclu, Sgrp, Itype, Wndnam)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  perform pull down window tasks related to macros

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, DIMENSION(2), INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: Itype
   CHARACTER(*), INTENT(IN) :: Wndnam

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number for message file
   !  SCLU   - clustern number on message file
   !  SGRP   - array of group numbers for text to appear in window
   !  ITYPE  - type of line to draw for window
   !  WNDNAM - window name

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, icol, ilen, ilin, ncol, nlin
   CHARACTER(1), DIMENSION(64) :: tbuf1
   CHARACTER(64) :: tbuff

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(tbuf1, tbuff)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL gettxt, zdrwdw, zwrscr, zwrvdr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  draw pull down window
   ilin = 2
   icol = 10
   nlin = 4
   ncol = 66
   CALL zdrwdw(Itype, Wndnam, ilin, icol, nlin, ncol, " ")
   DO i = 1, 2
      !     display two lines of text
      tbuff = " "
      IF (Sgrp(i) > 0) THEN
         !        get text off message file
         ilen = 64
         CALL gettxt(Messfl, Sclu, Sgrp(i), ilen, tbuf1)
      END IF
      IF (Sgrp(i) < 0) THEN
         !        write this line in inverse video
         CALL zwrvdr(tbuff, ilin + i, icol + 1)
      ELSE
         !        normal display
         CALL zwrscr(tbuff, ilin + i, icol + 1)
      END IF
   END DO

END SUBROUTINE macwin


SUBROUTINE arrinp(Messfl, Group, Nval, Obuff)
   USE hspf_terminal_file_state, ONLY: terifl, &
         logfl
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine gets a set of real numbers from the user from the
   !  terminal.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Group
   INTEGER, INTENT(IN) :: Nval
   REAL, INTENT(INOUT), DIMENSION(Nval) :: Obuff

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number of ANNIE message file
   !  GROUP  - group number in the message file
   !  NVAL   - number of values to get
   !  OBUFF  - array of the values

   !  + + + COMMON BLOCKS + + +
   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: bvflg, i, qnum

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL prntxt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   100 bvflg = 0
   !  fill array ( enter values seperated by commas or blanks.)
   qnum = 12
   CALL prntxt(Messfl, Group, qnum)
   READ(TErifl, *, ERR=200)(Obuff(i), i = 1, Nval)
   IF (LOgfl > 0) WRITE(LOgfl, *)(Obuff(i), i = 1, Nval)
   !  input complete.
   qnum = 14
   CALL prntxt(Messfl, Group, qnum)
   GOTO 300
   !  bad input value, try again from start.
   200 bvflg = 1
   qnum = 13
   CALL prntxt(Messfl, Group, qnum)
   300 IF (bvflg == 1) GOTO 100

END SUBROUTINE arrinp


SUBROUTINE trminl(Trmi, Temp, Log)
   USE hspf_terminal_file_state, ONLY: terifl, &
         tempfl, &
         logfl
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine set Fortran unit numbers for the log file and the
   !  terminal.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Trmi
   INTEGER, INTENT(IN) :: Temp
   INTEGER, INTENT(IN) :: Log

   !  + + + ARGUMENT DEFINITIONS + + +
   !  TRMI   - Fortran unit number for terminal input
   !  TEMP   - Fortran unit number of temporary file for terminal input
   !  LOG    - Fortran unit number of log file of user responses

   !  + + + COMMON BLOCKS + + +
   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   TErifl = Trmi
   TEmpfl = Temp
   LOgfl = Log

END SUBROUTINE trminl

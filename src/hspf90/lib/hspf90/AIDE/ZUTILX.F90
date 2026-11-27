!     zutilx.f 2.1 9/4/91

SUBROUTINE zb2on
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  turn on the middle box, move upper text to make it fill whats
   !  available

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !  control parameters

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: lmxscb

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zcnter, zdrwsc, zstcma, zuncnt, zwrmn1, zwrtmn

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  set local version of max screen buffer to remove
   !  any chance of parameter MXSCBF being modified
   lmxscb = MXSCBF

   !       uncenter existing text
   IF (ZMncsl == 1 .AND. ZDtyp <= 2) CALL zuncnt(ZClen, ZCwid, ZHllen, lmxscb, ZMnnli, ZMntxt, &
         & ZMnlen, ZHllin, ZHlcol)
   !  turn off quiet
   ZQufg = 0
   !  may turn back on later
   CALL zstcma(20, 1)
   !  resize boxes
   ZB1n = 10
   ZB2n = 4
   !       try to center again
   IF (ZMncsl == 1 .AND. ZDtyp <= 2) CALL zcnter(ZB1n, ZHllen, ZMnnli, ZMntxt, ZMnlen, ZHllin, &
         & ZHlcol, ZClen, ZCwid)
   IF (ZDtyp/=0) THEN
      !     redraw boxes (if not at very beginning)
      CALL zdrwsc
      IF (ZDtyp/=4) THEN
         !        refill in text
         CALL zwrtmn(ZB1f, ZB1n, 1, ZMntxt(ZMncsl), ZMnlen(ZMncsl))
      ELSE
         !        rewrite 2-d data screen
         CALL zwrmn1
      END IF
   END IF

END SUBROUTINE zb2on


SUBROUTINE zcolor(Itype, Bord, Fcol, Bcol, Rfcol, Rbcol)
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  control screen colors in normal and reverse video

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Itype
   INTEGER, INTENT(IN) :: Bord
   INTEGER, INTENT(IN) :: Fcol
   INTEGER, INTENT(IN) :: Bcol
   INTEGER, INTENT(IN) :: Rfcol
   INTEGER, INTENT(IN) :: Rbcol

   !  + + + ARGUMENT DEFINITIONS + + +
   !  ITYPE  - defines terminal type
   !  FCOL   - foreground text color
   !  BCOL   - background text color
   !  RFCOL  - foreground reverse video color
   !  RBCOL  - background reverse video color
   !  BORD   - border color code

   !  + + + COMMON BLOCKS + + +
   !  control parameters

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ZNfcol = 37
   ZNbcol = 40
   ZRfcol = 30
   ZRbcol = 47
   ZBord = Bord
   IF (Itype/=0) ZItype = Itype
   IF (Itype == 2) THEN
      ZNfcol = Fcol
      ZNbcol = Bcol
      ZRfcol = Rfcol
      ZRbcol = Rbcol
      ZBord = Bord
   END IF

END SUBROUTINE zcolor


FUNCTION zckint(String, Ival)
   USE hspf_numeric_constant_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  validate an integer character string

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(*), INTENT(INOUT) :: String
   INTEGER, INTENT(INOUT) :: Ival

   !  + + + ARGUMENT DEFINITIONS + + +
   !  STRING  - string containing integer
   !  IVAL    - converted integer

   !  + + + COMMON BLOCKS + + +
   !  numeric constants

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: err, i, j, k
   CHARACTER(1), DIMENSION(78) :: strin1

   !  + + + FUNCTIONS + + +
   LOGICAL :: zckint
   INTEGER, EXTERNAL :: crinte, zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL cvarar

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  subroutine CRINTE requires a right-justified string
   i = len(String)
   j = zlntxt(String)
   k = i
   IF (j/=k) THEN
      Loop_1_1: DO
         IF (j > 0) THEN
            String(k:k) = String(j:j)
            k = k - 1
            j = j - 1
            CYCLE
         END IF
         String(1:k) = " "
         EXIT Loop_1_1
      END DO Loop_1_1
   END IF

   CALL cvarar(i, String, i, strin1)
   !  use CRINTE to determine if there is an error
   zckint = .TRUE.
   err = -1
   Ival = crinte(err, i, strin1)
   IF (Ival == err) THEN
      !     CRINTE returned -1, but the string may have been '-1'!
      err = 0
      Ival = crinte(err, i, strin1)
      !           the string couldn't have been both '-1' and '0'!
      IF (Ival == err) zckint = .FALSE.
   END IF

END FUNCTION zckint


SUBROUTINE zdelet(File)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  delete a file using FORTRAN OPEN statement

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(*), INTENT(IN) :: File

   !  + + + ARGUMENT DEFINITIONS + + +
   !  FILE   - name of file to be deleted

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, lun

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL getfun, qfclos

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i = 1
   CALL getfun(i, lun)
   OPEN(UNIT = lun, FILE=File, STATUS="OLD", ERR=99999)
   !  close with delete opion on (I=1)
   CALL qfclos(lun, i)
   !  skip to here if open fails

   99999 END SUBROUTINE zdelet


SUBROUTINE zdrwdw(Itype, Wndonm, Lin1, Col1, Nlin, Ncol, Appnam)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  draw a window on the monitor screen for given upper left
   !  corner coordinates and window size

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Itype
   CHARACTER(*), INTENT(IN) :: Wndonm
   INTEGER, INTENT(IN) :: Lin1
   INTEGER, INTENT(IN) :: Col1
   INTEGER, INTENT(IN) :: Nlin
   INTEGER, INTENT(IN) :: Ncol
   CHARACTER(*), INTENT(IN) :: Appnam

   !  + + + ARGUMENT DEFINITIONS + + +
   !  ITYPE  - window type: =1 horizontal/vertical dashes
   !  =2 IBM PC line graphics
   !  =3 VT100 line graphics
   !  WNDONM - name to appear at top of window
   !  LIN1   - upper left corner line number
   !  COL1   - upper left corner column number
   !  NLIN   - number of lines of window
   !  NCOL   - number of columns of window
   !  APPNAM - application name

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: esc, h, ll, lr, so, ul, ur, v
   INTEGER :: i, j, k, scol, wncol
   CHARACTER(80) :: string

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zfmtwr, zwrscr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  set graphics mode
   IF (Itype == 3) THEN
      !     VT100 line graphics
      esc = char(27)
      h = char(113)
      v = char(120)
      so = char(15)
      ul = char(108)
      ur = char(107)
      ll = char(109)
      lr = char(106)
      CALL zfmtwr(esc // so // "(0")
   ELSE IF (Itype == 2) THEN
      !     IBM PC line graphics
      h = char(196)
      v = char(179)
      ul = char(218)
      ur = char(191)
      ll = char(192)
      lr = char(217)
   ELSE
      !     horizontal/vertical dashes
      h = "-"
      v = "|"
      ul = "+"
      ur = "+"
      ll = "+"
      lr = "+"
   END IF

   !  write window
   string(1:1) = ul
   DO i = 2, Ncol - 1
      string(i:i) = h
   END DO
   string(Ncol:Ncol) = ur
   CALL zwrscr(string(1:Ncol), Lin1, Col1)
   j = Col1 + Ncol - 1
   k = Lin1 + Nlin - 1
   DO i = Lin1 + 1, k - 1
      CALL zwrscr(v, i, Col1)
      CALL zwrscr(v, i, j)
   END DO
   string(1:1) = ll
   string(Ncol:Ncol) = lr
   CALL zwrscr(string(1:Ncol), k, Col1)

   !       exit vt100 graphics mode
   IF (Itype == 3) CALL zfmtwr(esc // so // "(B")
   !  see if window name exists
   j = zlntxt(Wndonm)
   IF (j > 0) THEN
      !     put window name in top left of border
      CALL zwrscr(Wndonm(1:j), Lin1, Col1 + 2)
      !     determine where name on right side could start
      wncol = Col1 + j + 4
   ELSE
      !     no screen name, plenty of room for name on right side
      wncol = Col1 + 2
   END IF
   j = zlntxt(Appnam)
   IF (j > 0) THEN
      !     put application name in top right of border
      !     determine where name needs to start (right justified)
      scol = Ncol - j - 1
      IF (scol < wncol) THEN
         !        name needs to be truncated
         j = Ncol - wncol - 1
         scol = wncol
      END IF
      CALL zwrscr(Appnam(1:j), Lin1, scol)
   END IF

END SUBROUTINE zdrwdw


SUBROUTINE zdrwsc
   USE hspf_response_state, ONLY: &
         dans
   USE hspf_screen_field_state
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  draw EMIFE screen for user interaction.  The EMIFE screen
   !  includes data window, message window, and command list.
   !  (instructions are not written here)

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   !  control parameters

   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, lfld, qflg

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL scclal, zdrwdw, zlimit, zstcma, zstwrt, zwrhlp, zwrtcm, zxpad

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  clear screen
   CALL scclal
   !  always display commands
   ZCmdst = 1
   !  determine field for help
   IF (ZDtyp >= 3) THEN
      !     use current data field
      lfld = CFld
   ELSE IF (ZDtyp == 2) THEN
      !     use current menu option
      lfld = DAns
   ELSE
      !     just use 1st field
      lfld = 1
   END IF

   !       limits not possible, try help
   IF (ZWn2id == 8 .AND. ZDtyp <= 2) ZWn2id = 7
   IF (ZWn2id == 7 .AND. GPtr == 0 .AND. HPtr(lfld) == 0) THEN
      !     no help, set to quiet mode
      ZQufg = 1
      !     no middle window id
      ZWn2id = 0
      !     quiet option now not available
      CALL zstcma(20, 0)
      !     resize boxes
      ZB1n = ZB1n + ZB2n + 2
      ZB2n = 0
   END IF

   !  draw menu window with screen name
   CALL zdrwdw(ZItype, ZScnam, ZB1f - 1, 1, ZB1n + 2, 80, ZApnam)

   qflg = 1
   IF (ZWn2id == 6) THEN
      !     display status
      ZWn2id = 0
      CALL zstwrt(qflg)
   ELSE IF (ZWn2id == 7) THEN
      !     display help
      ZWn2id = 0
      i = 7
      CALL zwrhlp(ZMesfl, GPtr, HPtr(lfld), i, qflg)
      ZWn2id = 7
   ELSE IF (ZWn2id == 8) THEN
      !     display limits
      ZWn2id = 0
      CALL zlimit
   ELSE IF (ZWn2id == 9) THEN
      !     display tutor
      ZWn2id = 0
      i = 9
      CALL zwrhlp(ZMesfl, GPtr, HPtr(lfld), i, qflg)
      ZWn2id = i
   ELSE IF (ZWn2id == 10) THEN
      !     display commands
      ZWn2id = 0
      CALL zwrtcm(qflg)
   ELSE IF (ZWn2id == 11) THEN
      !     display scratch pad
      ZWn2id = 0
      CALL zxpad(qflg)
   END IF
   !  reset error and instruction
   ZErr = 0
   ZWn3id = 0
   ZGp3 = 0

   IF (ZMncsl + ZB1n <= ZMnnli) THEN
      !     page down available
      CALL zstcma(14, 1)
   ELSE
      !     page down not available
      CALL zstcma(14, 0)
   END IF

   IF (ZB1n >= ZMnnli) THEN
      !     always start at top and display everything
      CALL zstcma(15, 0)
      ZMncsl = 1
   END IF

   !       system status available
   IF (ZStnln > 0) CALL zstcma(7, 1)

END SUBROUTINE zdrwsc


SUBROUTINE zemstp
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  save xpad to a file

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !  control parameters

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(8) :: aidpth
   CHARACTER(64) :: filnam
   INTEGER :: fun, i, pthlen
   CHARACTER(12) :: iflnam
   CHARACTER(52) :: pthnam

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL bldfnm, getfun, getpth, qfclos

   !  + + + STATEMENT INCLUDES + + +
   INCLUDE 'FAIDEP.INC'

   !  + + + END SPECIFICATIONS + + +

   i = 1
   CALL getfun(i, fun)
   !  first get path for file
   CALL getpth(aidpth, pthnam, pthlen)
   iflnam = "XPAD.DAT"
   CALL bldfnm(pthlen, pthnam, iflnam, filnam)
   OPEN(UNIT = fun, FILE=filnam, STATUS="OLD", ERR=100)
   GOTO 200
   100 OPEN(UNIT = fun, FILE=filnam, STATUS="NEW")
   200 Loop_1_1: DO
      !     xpad file open
      !     write records to xpad file
      WRITE(fun, 99001) ZXptxt(i)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(a78)
      i = i + 1
      IF (i > 10) THEN
         !        close the xpad file
         i = 0
         CALL qfclos(fun, i)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE zemstp


SUBROUTINE zgtret(Iret)
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  get return code from last screen

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(OUT) :: Iret

   !  + + + ARGUMENT DEFINITIONS + + +
   !  IRET   - return code from last screen

   !  + + + COMMON BLOCKS + + +
   !  control parameters

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Iret = ZRet

END SUBROUTINE zgtret


FUNCTION zlnstr(String)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  determine length of first word in a character string

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(*), INTENT(IN) :: String

   !  + + + ARGUMENT DEFINITIONS + + +
   !  STRING - character string

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, l
   CHARACTER(1) :: null

   !  + + + FUNCTIONS + + +
   INTEGER :: zlnstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   null = char(0)
   l = len(String)
   i = 1
   IF (l > 0) THEN
      Loop_1_1: DO
         !        string is not all blanks
         !        look until blank or null is found
         IF (String(i:i) == " " .OR. String(i:i) == null) THEN
            !           found one
            l = i - 1
         ELSE
            !           check next one
            i = i + 1
         END IF
         IF (i > l) EXIT Loop_1_1
      END DO Loop_1_1
   END IF
   i = i - 1

   zlnstr = i

END FUNCTION zlnstr


SUBROUTINE zmnsst
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  set menu save flag

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +
   !  control parameters

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ZMnsav = 1

END SUBROUTINE zmnsst


SUBROUTINE zstadd(Stpos, Sttxt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  add to system status buffer

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Stpos
   CHARACTER(78), INTENT(IN) :: Sttxt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  STPOS  - position in status buffer to add
   !  STTXT  - text to put in status buffer

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: stdifg

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zstadq

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   stdifg = 1
   CALL zstadq(Stpos, Sttxt, stdifg)

END SUBROUTINE zstadd


SUBROUTINE zstadq(Stpos, Sttxt, Stdifg)
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  add to system status buffer

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Stpos
   CHARACTER(78), INTENT(IN) :: Sttxt
   INTEGER, INTENT(IN) :: Stdifg

   !  + + + ARGUMENT DEFINITIONS + + +
   !  STPOS  - position in status buffer to add
   !  STTXT  - text to put in status buffer
   !  STDIFG - status display flag (0 - dont display, 1 - display now)

   !  + + + COMMON BLOCKS + + +
   !  control parameters

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: qflg

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zstcma, zstwrt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Stpos <= 10) THEN
      !     ok to add
      ZSttxt(Stpos) = Sttxt
      ZStlen(Stpos) = zlntxt(Sttxt)

      IF (Stpos > ZStnln .AND. ZStlen(Stpos) > 0) THEN
         !        new rec of text at end
         ZStnln = Stpos
      ELSE IF (Stpos == ZStnln .AND. ZStlen(Stpos) == 0) THEN
         !        delete last record
         IF (ZStnln > 1) THEN
            Loop_1_1: DO
               !              loop to delete unused records
               ZStnln = ZStnln - 1
               IF (ZStlen(ZStnln)/=0 .OR. ZStnln <= 1) EXIT Loop_1_1
            END DO Loop_1_1
         END IF
         IF (ZStlen(ZStnln) == 0) THEN
            !           no status left
            CALL zstcma(7, 0)
            ZStnln = 0
         END IF
      END IF
      !     update current line to show change at bottom of box
      ZStcsl = Stpos - 3
      !         show whole small box
      IF (ZStcsl < 1) ZStcsl = 1
      IF (Stdifg == 1) THEN
         !        display revised status
         qflg = 1
         CALL zstwrt(qflg)
      END IF
   END IF

END SUBROUTINE zstadq


SUBROUTINE zstore(Value, Dtyp, Fmt, Pos, String)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE hspf_numeric_constant_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  store data in a buffer in specific format

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(*), INTENT(INOUT) :: Value
   CHARACTER(1), INTENT(IN) :: Dtyp
   CHARACTER(*), INTENT(IN) :: Fmt
   INTEGER, INTENT(IN) :: Pos
   CHARACTER(*), INTENT(OUT) :: String

   !  + + + ARGUMENT DEFINITIONS + + +
   !  VALUE  - data value in text form
   !  DTYP   - data type (I,R,D,C)
   !  FMT    - output format
   !  POS    - starting byte in buffer to receive data
   !  STRING - buffer to store data

   !  + + + COMMON BLOCKS + + +
   !  numeric constants

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(80) :: cval
   REAL(KIND=REAL64) :: derr, dval
   INTEGER :: ival, l, m, n
   REAL :: rerr, rval
   CHARACTER(1), DIMENSION(80) :: str1

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(str1, cval)

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: chrdec
   REAL(KIND=REAL64), EXTERNAL :: chrdpr
   INTEGER, EXTERNAL :: zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   rerr = -R0max
   derr = -D0max
   cval = Value
   m = Pos / 1000
   n = Pos - 1000 * m
   IF (Dtyp == "I") THEN
      !     integer
      READ(Value, 99001, ERR=99999) ival

      !     + + + DATA INITIALIZATIONS + + +
      !hnb  DATA RERR,DERR/-1.0E29,-1.0E29/

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(i10)
      WRITE(String(m:n), Fmt, ERR=99999) ival
   ELSE IF (Dtyp == "R") THEN
      !     real
      l = zlntxt(Value)
      rval = chrdec(l, str1)
      IF (rval > rerr) WRITE(String(m:n), Fmt, ERR=99999) rval
   ELSE IF (Dtyp == "D") THEN
      !     double precision
      l = zlntxt(Value)
      dval = chrdpr(l, str1)
      IF (dval > derr) WRITE(String(m:n), Fmt, ERR=99999) dval
   ELSE
      !     character
      l = n - m + 1
      String(m:n) = Value(1:l)
   END IF

   99999 END SUBROUTINE zstore


SUBROUTINE zstwrt(Qflg)
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  display system status

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Qflg

   !  + + + ARGUMENT DEFINITIONS + + +
   !  QFLG   - quick flag (0- stay in status mode if more than 4 lines,
   !  1- just display current 4 lines)

   !  + + + COMMON BLOCKS + + +
   !  control parameters

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, igky, j, lgrp, lwndid

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL sccumv, zb2on, zcmdis, zdrwdw, zgtkey, zwrtb2, zwrtb3

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !       turn on middle box
   IF (ZQufg == 1) CALL zb2on
   IF (ZWn2id/=6) THEN
      !     set window id
      ZWn2id = 6
      !     draw the status box
      CALL zdrwdw(ZItype, ZWnnam(ZWn2id), ZB2f - 1, 1, ZB2n + 2, 80, " ")
   END IF
   !  loop to write all or part of status
   100 IF (Qflg/=0) THEN
      !     just display one page
      lgrp = 0
      !     more than a page?
   ELSE IF (ZStnln - ZStcsl >= ZB2n) THEN
      !     more status available
      IF (ZStcsl > 1) THEN
         !        not at top, may review also
         lgrp = 73
      ELSE
         !        only below
         lgrp = 71
      END IF
   ELSE IF (ZStcsl > 1) THEN
      !     none below, may review above
      lgrp = 72
   ELSE
      !     no more pages of status
      lgrp = 0
   END IF
   !  write out the status text
   CALL zwrtb2(ZSttxt(ZStcsl), ZStlen(ZStcsl))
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
      Loop_1_1: DO
         !             error box instead of instruction
         IF (igky == 0) lwndid = 13
         !        display instruction
         CALL zwrtb3(lwndid, lgrp)
         !        wait for keyboard interrupt
         CALL sccumv(ZCrlin, ZCrcol)
         CALL zgtkey(i, j)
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
            !           arrow or page
            IF (j == 1 .AND. ZStcsl > 1) THEN
               !              up a line
               igky = 1
               ZStcsl = ZStcsl - 1
            ELSE IF (j == 2 .AND. ZStcsl + ZB2n <= ZStnln) THEN
               !              down a line
               igky = 1
               ZStcsl = ZStcsl + 1
            ELSE IF (j == 7 .AND. ZStcsl > 1) THEN
               !              up a page
               igky = 1
               ZStcsl = ZStcsl - ZB2n
               IF (ZStcsl < 1) ZStcsl = 1
            ELSE IF (j == 8 .AND. ZStcsl + ZB2n <= ZStnln) THEN
               !              down a page
               igky = 1
               ZStcsl = ZStcsl + ZB2n
               !                 dont go past bottom
               IF (ZStcsl + ZB2n > ZStnln) ZStcsl = ZStnln - ZB2n + 1
            END IF
         END IF
         IF (igky/=0) EXIT Loop_1_1
      END DO Loop_1_1
   END IF
   IF (lgrp/=0) GOTO 100

END SUBROUTINE zstwrt


SUBROUTINE zuncnt(Zclen, Zcwid, Zhllen, Lmxscb, Zmnnli, Zmntxt, Zmnlen, Zhllin, Zhlcol)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  uncenter menu text

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Zclen
   INTEGER, INTENT(IN) :: Zcwid
   INTEGER, INTENT(IN) :: Zhllen
   INTEGER, INTENT(IN) :: Lmxscb
   INTEGER, INTENT(INOUT) :: Zmnnli
   CHARACTER(78), INTENT(INOUT), DIMENSION(Lmxscb) :: Zmntxt
   INTEGER, INTENT(INOUT), DIMENSION(Lmxscb) :: Zmnlen
   INTEGER, INTENT(INOUT) :: Zhllin
   INTEGER, INTENT(INOUT) :: Zhlcol

   !  + + + ARGUMENT DEFINITIONS + + +
   !  ZCLEN  - number of lines moved to center
   !  ZCWID  - number of characters moved to center
   !  ZHLLEN - length of highlighted field
   !  LMXSCB - max number of lines in screen text buffer
   !  ZMNNLI - number of lines in menu
   !  ZMNTXT - text of menu
   !  ZMNLEN - length of text lines
   !  ZHLLIN - highlighted line number
   !  ZHLCOL - highlighted column number

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, ilen
   CHARACTER(78) :: zdmtxt

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  adding to existing text which is now displayed, uncenter
   DO i = Zclen + 1, Zmnnli
      IF (Zmnlen(i) > 0) THEN
         !        text to move
         zdmtxt = Zmntxt(i)(Zcwid + 1:Zmnlen(i))
      ELSE
         !        move a blank line
         zdmtxt = " "
      END IF
      Zmntxt(i - Zclen) = zdmtxt
      ilen = zlntxt(Zmntxt(i - Zclen))
      !         write more than currently on screen
      IF (ilen > Zmnlen(i - Zclen)) Zmnlen(i - Zclen) = ilen
   END DO
   IF (Zclen > 0) THEN
      !     clear last lines
      DO i = Zmnnli - Zclen + 1, Zmnnli
         !        length with be converted when written
         Zmntxt(i) = " "
      END DO
      !     change the number of text lines
      Zmnnli = Zmnnli - Zclen
   END IF
   IF (Zhllen > 0) THEN
      !     move highlight back
      Zhllin = Zhllin - Zclen
      Zhlcol = Zhlcol - Zcwid
   END IF

END SUBROUTINE zuncnt


SUBROUTINE zwrtcm(Qflg)
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  display a list of command descriptions

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Qflg

   !  + + + ARGUMENT DEFINITIONS + + +
   !  QFLG   - quick flag (0- stay in commands mode if more than 4 lines,
   !  1- just display current 4 lines)

   !  + + + COMMON BLOCKS + + +
   !  contains control parameters

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cmdcnt, cmdpos, i, igky, j, l, lgrp, lwndid, tgrp
   INTEGER, DIMENSION(26) :: cmdptr

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL gettxt, sccumv, zb2on, zcmdis, zdrwdw, zgtkey, zwrtb2, zwrtb3

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !       turn off quiet
   IF (ZQufg == 1) CALL zb2on
   IF (ZWn2id/=10) THEN
      !     set window id
      ZWn2id = 10
      !     draw the command window
      CALL zdrwdw(ZItype, ZWnnam(ZWn2id), ZB2f - 1, 1, ZB2n + 2, 80, " ")
   END IF

   !  how many commands are available
   cmdcnt = 0
   cmdpos = 1
   i = 0
   Loop_1_1: DO
      i = i + 1
      IF (ZCmdav(i) > 0) THEN
         !        this command is available
         cmdcnt = cmdcnt + 1
         cmdptr(cmdcnt) = i
      END IF
      IF (i >= 26) THEN

         i = 0
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1
   100 IF (Qflg/=0) THEN
      !     only one page of commands
      lgrp = 0
      !     how may commands
   ELSE IF (cmdcnt - cmdpos >= ZB2n) THEN
      !     more commands available
      IF (cmdpos > 1) THEN
         !        not at top, may review also
         lgrp = 73
      ELSE
         !        only below
         lgrp = 71
      END IF
   ELSE IF (cmdpos > 1) THEN
      !     none below, may review above
      lgrp = 72
   ELSE
      !     only one page of commands
      lgrp = 0
   END IF
   !  fill in command window
   DO i = 1, 4
      j = i + cmdpos - 1
      IF (j <= cmdcnt) THEN
         !        command is available, get definition
         tgrp = cmdptr(j) + 10
         l = 78
         CALL gettxt(ZMesfl, ZSclu, tgrp, l, ZHltx1(1, i))
         ZHlpln(i) = l
      ELSE
         !        no more commands  to write
         ZHltxt(i) = " "
         ZHlpln(i) = 0
      END IF
   END DO

   !  write a page of commands
   CALL zwrtb2(ZHltxt, ZHlpln)
   IF (lgrp > 0) THEN
      !     erase valid commands
      i = -1
      CALL zcmdis(i, j)
      !     user needs to tell what to do
      igky = 1
      !     assume no error
      ZErr = 0
      ZEscst = 0
      !     instruction id
      lwndid = 12
      Loop_1_2: DO
         !             error box instead of instruction
         IF (igky == 0) lwndid = 13
         !        display instruction
         CALL zwrtb3(lwndid, lgrp)
         !        wait for keyboard interrupt
         CALL sccumv(ZCrlin, ZCrcol)
         CALL zgtkey(i, j)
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
            !           arrow or page
            IF (j == 1 .AND. cmdpos > 1) THEN
               !              up a line
               igky = 1
               cmdpos = cmdpos - 1
            ELSE IF (j == 2 .AND. cmdpos + ZB2n <= cmdcnt) THEN
               !              down a line
               igky = 1
               cmdpos = cmdpos + 1
            ELSE IF (j == 7 .AND. cmdpos > 1) THEN
               !              up a page
               igky = 1
               cmdpos = cmdpos - ZB2n
               IF (cmdpos < 1) cmdpos = 1
            ELSE IF (j == 8 .AND. cmdpos + ZB2n <= cmdcnt) THEN
               !              down a page
               igky = 1
               cmdpos = cmdpos + ZB2n
               !                 dont go past bottom
               IF (cmdpos + ZB2n > cmdcnt) cmdpos = cmdcnt - ZB2n + 1
            END IF
         END IF
         IF (igky/=0) EXIT Loop_1_2
      END DO Loop_1_2
   END IF
   IF (lgrp/=0) GOTO 100

END SUBROUTINE zwrtcm


SUBROUTINE zwrtmn(Frow, Nrow, Flag, Ztxt, Zlen)
   USE hspf_option_field_state, ONLY: &
         opbox
   USE hspf_hidden_field_state, ONLY: &
         numhid, &
         hidbox, &
         hidflg
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  write menu to menu window

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Frow
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Flag
   CHARACTER(78), DIMENSION(Nrow), INTENT(IN) :: Ztxt
   INTEGER, INTENT(INOUT), DIMENSION(Nrow) :: Zlen

   !  + + + ARGUMENT DEFINITIONS + + +
   !  FROW   - starting line number to write
   !  NROW   - number of lines to write
   !  FLAG   - flag to write highlight: 0 - no highlight,
   !  1 - write highlight
   !  ZTXT   - text to write
   !  ZLEN   - length of each text line

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   !  control parameters
   !  option field parameters
   !  hidden field parameters

   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(78) :: cblnk
   INTEGER :: cmptyp, col, hidclh, hidcll, hidrwh, hidrwl, i, j, line, llen

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL anprgt, sccumv, wdptsp, wopwds, zwrscr, zwrvdr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   cblnk = " "

   !  determine computer type
   i = 1
   CALL anprgt(i, cmptyp)

   DO i = 1, Nrow
      j = Frow + i - 1
      IF (cmptyp == 1) THEN
         !        fill in full length for color on PC
         llen = 78
      ELSE
         !        just use current length
         llen = Zlen(i)
      END IF
      !         something to write
      IF (llen > 0) CALL zwrscr(Ztxt(i)(1:llen), j, 2)
      Zlen(i) = zlntxt(Ztxt(i))
   END DO

   IF (Flag == 1) THEN
      !     data window, may need to do some special stuff for option fields
      DO i = 1, MXFLD
         !        see if any boxes need to be drawn next to option fields
         IF (OPbox(i) > 0) THEN
            !           need box next to this field
            CALL wdptsp(OPbox(i), line, col)
            !           check for duplicating inverse video
            !             use inverse video to simulate box
            IF (line/=ZHllin .OR. (col < ZHlcol .OR. col > ZHlcol + ZHllen - 1)) THEN
               CALL zwrvdr(ZMntxt(line)(col:col), line + 1, col + 1)
            END IF
         END IF
      END DO

      IF (NUmhid > 0) THEN
         !        hidden fields exist, may need to hide them
         DO i = 1, NUmhid
            IF (HIdflg(i) == 1) THEN
               !              this field is currently hidden
               CALL wopwds(HIdbox(i), hidrwl, hidcll, hidrwh, hidclh)
               DO j = hidrwl, hidrwh
                  !                 blank out area on screen
                  CALL zwrscr(cblnk(hidcll:hidclh), j + 1, hidcll + 1)
               END DO
            END IF
         END DO
      END IF
   END IF

   IF (Flag/=0 .AND. ZHllin > 0) THEN
      !     write in reverse video
      j = ZHllin + 1
      i = ZHlcol + ZHllen - 1
      CALL zwrvdr(ZMntxt(ZHllin)(ZHlcol:i), j, ZHlcol + 1)
   END IF
   CALL sccumv(ZCrlin, ZCrcol)

END SUBROUTINE zwrtmn


SUBROUTINE zwtrea(Rval, String)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  convert floating point number to numeric string

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Rval
   CHARACTER(*), INTENT(INOUT) :: String

   !  + + + ARGUMENT DEFINITIONS + + +
   !  RVAL   - floating point number
   !  STRING - numeric string

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(7) :: fmt
   INTEGER :: i, l, n

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zljust

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF ((Rval - 0) < 1.0E-5) THEN
      String = "0"
   ELSE
      n = INT(log10(abs(Rval)), KIND=KIND(n))
      IF (n > 6 .OR. n < -4) THEN
         WRITE(String, "(E10.4)") Rval
      ELSE
         fmt = "(F10. )"
         IF (n >= 0) THEN
            l = 7 - n
         ELSE
            l = iabs(n) + 4
         END IF
         WRITE(fmt(6:6), "(I1)") l
         WRITE(String, fmt) Rval
         i = 0
         Loop_1_1: DO
            l = zlntxt(String)
            IF (String(l:l) == "0") THEN
               String(l:l) = " "
               i = 0
            ELSE
               i = 1
            END IF
            IF (i/=0) EXIT Loop_1_1
         END DO Loop_1_1
      END IF
   END IF
   CALL zljust(String)

END SUBROUTINE zwtrea


SUBROUTINE zwnset(Wnname)
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  set window name for a screen

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(*), INTENT(IN) :: Wnname

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WNNAME - name to be displayed in upper left of screen

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ZScnam = " "
   i = len(Wnname)
   IF (i > 48) i = 48
   ZScnam = Wnname(1:i)
   ZWnflg = 1

END SUBROUTINE zwnset


FUNCTION zcmdon(Icmd)
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  returns whether or not a command is available

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Icmd

   !  + + + ARGUMENT DEFINITIONS + + +
   !  ICMD   - command number being checked

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +
   INTEGER :: zcmdon

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (ZCmdav(Icmd) == 1) THEN
      !     command is available
      i = 1
   ELSE
      !     command is not available
      i = 0
   END IF

   zcmdon = i

END FUNCTION zcmdon


SUBROUTINE zckrea(Rmin, Rmax, Rval, Rchk)
   USE hspf_numeric_constant_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine checks the real RVAL against the minimum (RMIN)
   !  and maximum (RMAX) values.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Rmin
   REAL, INTENT(IN) :: Rmax
   REAL, INTENT(IN) :: Rval
   INTEGER, INTENT(OUT) :: Rchk

   !  + + + ARGUMENT DEFINITIONS + + +
   !  RMIN   - minimum allowable value, -999. if there is no minimum
   !  RMAX   - maximum allowable value, -999. if there is no maximum
   !  RVAL   - value to be checked
   !  RCHK   - indicator flag for valid RVAL
   !  0 - invalid RVAL
   !  1 - valid RVAL

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: fact
   INTEGER :: maxchk, minchk

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Rchk = 0
   fact = RP1min

   minchk = 0
   IF ((abs(Rmin + 999.0) < (RP1min - 1.0)) .OR. ((Rval >= 0.0) .AND. (Rval >= Rmin / fact)) .OR. &
         & ((Rval < 0.0) .AND. (Rval > Rmin * fact))) minchk = 1

   maxchk = 0
   IF ((abs(Rmax + 999.0) < (RP1min - 1.0)) .OR. ((Rval >= 0.0) .AND. (Rval <= Rmax * fact)) .OR. &
         & ((Rval < 0.0) .AND. (Rval < Rmax / fact))) maxchk = 1

   IF (minchk == 1 .AND. maxchk == 1) Rchk = 1

END SUBROUTINE zckrea


SUBROUTINE zanset(Appnam)
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  set application name to appear in upper right corner of screens

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(*), INTENT(IN) :: Appnam

   !  + + + ARGUMENT DEFINITIONS + + +
   !  APPNAM - application name

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ZApnam = " "
   i = len(Appnam)
   IF (i > 78) i = 78
   ZApnam = Appnam(1:i)

END SUBROUTINE zanset


SUBROUTINE zwnsop(Cnum, Cval)
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set variable text strings which will fill in
   !  screen names in the defined locations.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cnum
   CHARACTER(8), INTENT(IN), DIMENSION(Cnum) :: Cval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CNUM   - number of variable strings to be filled in screen name
   !  CVAL   - array of text strings to fill in screen name

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, Cnum
      ZScnop(i) = Cval(i)
   END DO

END SUBROUTINE zwnsop

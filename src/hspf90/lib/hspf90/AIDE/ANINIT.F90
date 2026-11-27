!     aninit.f 2.1 9/4/91

SUBROUTINE aninit(Wdmsfl)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Initialize environment for ANNIE application and open the
   !  WDM message file.   Uses MESSAGE.WDM for the name of the
   !  message file.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM message file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(64) :: wdname, versn

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL aninix

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  version info for what on unix
   INCLUDE 'FVERSN.INC'

   INCLUDE 'FMSGWD.INC'
   CALL aninix(Wdmsfl, wdname)

END SUBROUTINE aninit


SUBROUTINE aninix(Wdmsfl, Wdname)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Initialize environment for ANNIE application and open the
   !  WDM message file.  Uses programmer supplied name (WDNAME)
   !  for the message file.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   CHARACTER(64), INTENT(INOUT) :: Wdname

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM message file
   !  WDNAME - name of WDM message file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(8) :: appnam

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL aniniz

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   appnam = "APPLIC  "
   CALL aniniz(Wdmsfl, Wdname, appnam)

END SUBROUTINE aninix


SUBROUTINE aniniz(Wdmsfl, Wdname, Appnam)
   USE hspf_terminal_file_state, ONLY: terifl, &
         tempfl, &
         logfl
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Initialize environment for ANNIE application and open the
   !  WDM message file.  Uses programmer supplied name (WDNAME)
   !  for the message file.  Uses programmer supplied name (APPNAM)
   !  for the base name of the log file.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   CHARACTER(64), INTENT(INOUT) :: Wdname
   CHARACTER(8), INTENT(IN) :: Appnam

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM message file
   !  WDNAME - name of WDM message file
   !  APPNAM - base name for log file

   !  + + + COMMON BLOCKS + + +
   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(8) :: aidpth
   INTEGER :: applen, ctyp, errflg, fe, i0, oorc, prmind, pthlen, rdoflg
   CHARACTER(64) :: filnam
   CHARACTER(12) :: iflnam
   LOGICAL :: ltf
   CHARACTER(52) :: pthnam

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL anprgt, bldfnm, colini, getfun, getpth, numini, wdbopn, xosvar, zemife

   !  + + + STATEMENT INCLUDES + + +
   INCLUDE 'FAIDEP.INC'

   !  + + + END SPECIFICATIONS + + +

   i0 = 0

   !  get path for files opened here
   CALL getpth(aidpth, pthnam, pthlen)
   !  open the error file, if not already opened by ANNIE graphics routines
   fe = 99
   !JK   LTF= .FALSE.
   INQUIRE(UNIT = fe, OPENED=ltf)
   IF (.NOT.ltf) THEN
      !     file not already open
      iflnam = "ERROR.FIL"
      !     build full file name using path
      CALL bldfnm(pthlen, pthnam, iflnam, filnam)
      OPEN(UNIT = fe, FILE=filnam)
   END IF

   !  see if environment var for message file
   CALL xosvar(Wdname, filnam)

   !  open the old WDM message file (read only if possible)
   rdoflg = 1
   CALL wdbopn(Wdmsfl, filnam, rdoflg, errflg)
   IF (errflg/=0) THEN
      !     bad wdm file
      WRITE(fe, *) "Bad WDM file:", errflg, Wdname, filnam
      WRITE(*, *) "Bad WDM file:", errflg, Wdname, filnam
      STOP
   END IF

   !  get standard input and output units from users 'TERM.DAT' file
   prmind = 3
   CALL anprgt(prmind, TErifl)
   TEmpfl = TErifl
   oorc = 1
   CALL getfun(oorc, LOgfl)
   !PRHC     initialize the common block of unit numbers
   !PRH      CALL TRMINL (TERIFL, TEMPFL, LOGFL)
   !  set default colors
   CALL colini

   !  initialize EMIFE stuff
   CALL zemife(Wdmsfl, i0, i0)

   !  set up log file, build full file name using path
   applen = zlntxt(Appnam)
   iflnam = Appnam(1:applen) // ".LOG"
   CALL bldfnm(pthlen, pthnam, iflnam, filnam)
   OPEN(UNIT = LOgfl, FILE=filnam, STATUS="UNKNOWN", ERR=100)
   GOTO 300
   !  get here on problem opening log file, try different name
   100 iflnam = "ANNIE1.LOG"
   CALL bldfnm(pthlen, pthnam, iflnam, filnam)
   OPEN(UNIT = LOgfl, FILE=filnam, STATUS="UNKNOWN", ERR=200)
   WRITE(99, *) "Using file ANNIE1.LOG for logging responses"
   GOTO 300
   !  couldn't open different named log file either
   200 WRITE(99, *) "Could not open a file for logging responses"
   !PRHC
   !PRH      CALL TRMINL (TERIFL,TEMPFL,LOGFL)

   300 prmind = 1
   CALL anprgt(prmind, ctyp)
   IF (ctyp > 3) THEN
      !     enable mouse
      WRITE(*, 99001) char(27), "s"
      WRITE(*, 99001) char(27), "h"
      WRITE(*, *) "MOUSE ENABLED"
   END IF

   !  initialize machine dependent min and max numbers
   CALL numini

   !  + + + OUTPUT FORMATS + + +
   99001 FORMAT(1X, a1, "[?9", a1)

END SUBROUTINE aniniz


SUBROUTINE anclos(Messfl)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  close message file and scratch pad file,
   !  write out scratch pad file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Messfl

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number for message file

   !  + + + COMMON BLOCKS + + +
   !  INCLUDE 'CTERIF.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   !  INTEGER     J,NLOGFL,ERRFLG,DONFG,TLOGFL,FSCLU,SGRP,RESP
   !  CHARACTER*1 TBUFF(80)

   CHARACTER(1), DIMENSION(1) :: blnk
   INTEGER :: ctyp, i, i1, prmind

   !  + + + FUNCTIONS + + +
   !  INTEGER     LENSTR

   INTEGER, EXTERNAL :: zcmdon

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL anprgt, colset, qfclos, scclal, scprbf, zemstp

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  save log file unit number
   !  TLOGFL= LOGFL
   !  turn off log file
   !  LOGFL= 0

   !  does user want to save log file(1-N,2-Y)
   !  FSCLU= 2
   !  SGRP = 61
   !  CALL QRESP (MESSFL,FSCLU,SGRP,RESP)
   !  IF (RESP.EQ.2) THEN
   !  yes, save log file as new file name
   !  SGRP= 62
   !  CALL QFOPEN (MESSFL,FSCLU,SGRP,NLOGFL,ERRFLG)
   !  IF (ERRFLG.EQ.0) THEN
   !  new file opened ok, end of file log file and rewind it
   !  ENDFILE(TLOGFL)
   !  REWIND(TLOGFL)
   !  DONFG= 0
   !  J= 80
   !10       CONTINUE
   !  read from TLOGFL and write to NLOGFL
   !  READ (TLOGFL,1000,END=20) TBUFF
   !  WRITE (NLOGFL,1000) (TBUFF(I),I=1,LENSTR(J,TBUFF))
   !  GO TO 30

   !20         CONTINUE
   !  get here on end of file
   !  CALL QFCLOS(NLOGFL,DONFG)
   !  DONFG= 1

   !30         CONTINUE
   !  IF (DONFG.EQ.0) GO TO 10
   !  END IF
   !  END IF

   !  reset to standard colors (grey on black)
   CALL colset(7, 0)
   !  clear the screen
   CALL scclal
   i1 = 1
   blnk(1) = " "
   i = 0
   CALL scprbf(i1, i, i1, blnk)
   !  close down message file and log file
   i = 0
   CALL qfclos(Messfl, i)
   !  CALL QFCLOS(TLOGFL,I)
   i = 21
   !       write and close scratch pad file (if it is being used)
   IF (zcmdon(i) == 1) CALL zemstp

   prmind = 1
   CALL anprgt(prmind, ctyp)
   IF (ctyp > 3) THEN
      !     enable mouse
      WRITE(*, 99001) char(27)
      !     EXTERNAL    LENSTR, QRESP, QFOPEN

      !     + + + FORMATS + + +
      !1000 FORMAT (80A1)
      99001 FORMAT(1X, a1, "[?9r")
      WRITE(*, *) "MOUSE DISABLED"
   END IF

END SUBROUTINE anclos


SUBROUTINE getpth(Pthtyp, Pthnam, Pthlen)
   IMPLICIT NONE(TYPE, EXTERNAL)
   ! PARAMETER definitions
   INTEGER, PARAMETER :: MAXSAV = 5

   !  + + + PURPOSE + + +
   !  Determine the path to files related to a given
   !  type of information (WDM, AIDE, Save).

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(8), INTENT(IN) :: Pthtyp
   CHARACTER(52), INTENT(INOUT) :: Pthnam
   INTEGER, INTENT(INOUT) :: Pthlen

   !  + + + ARGUMENT DEFINITIONS + + +
   !  PTHTYP - type of information for which path is needed
   !  PTHNAM - character string containing path name to files
   !  PTHLEN - length of path name

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: sptcnt
   INTEGER, DIMENSION(MAXSAV), SAVE :: sptlen
   CHARACTER(52), DIMENSION(MAXSAV), SAVE :: sptnam
   CHARACTER(8), DIMENSION(MAXSAV), SAVE :: spttyp

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(11) :: filnam
   INTEGER :: i, pthflg
   LOGICAL :: lexist

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA sptcnt, sptlen/0, 5*0/
   DATA spttyp, sptnam/5*" ", 5*" "/

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   pthflg = 0
   IF (sptcnt > 0) THEN
      !     see if path name already found for this type of info
      i = 0
      Loop_1_1: DO
         !        search through paths already defined
         i = i + 1
         IF (spttyp(i) == Pthtyp) THEN
            !           this type already defined
            pthflg = 1
            Pthnam = sptnam(i)
            Pthlen = sptlen(i)
         END IF
         IF (i >= sptcnt .OR. pthflg/=0) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

   IF (pthflg == 0) THEN
      !     need to define path for this type of info
      i = 0
      !     check three places for file containing path
      50 i = i + 1
      IF (i == 1) THEN
         !        try current directory under C drive
         filnam = "C:" // Pthtyp
      ELSE IF (i == 2) THEN
         !        try root directory under C drive
         filnam = "C:" // char(92) // Pthtyp
      ELSE
         !        try current directory under current drive
         filnam = Pthtyp
      END IF
      INQUIRE(FILE=filnam, EXIST=lexist, ERR=100)
      GOTO 150
      !     get here on inquire error
      100 lexist = .FALSE.
      150 IF (.NOT.lexist .AND. i < 3) GOTO 50
      IF (lexist) THEN
         !        file containing path name found
         OPEN(UNIT = 98, FILE=filnam, STATUS="OLD", ERR=200)
         READ(98, 99001, ERR=200) Pthnam

         !        + + + INPUT FORMATS + + +
         99001 FORMAT(a52)
         Pthlen = zlntxt(Pthnam)
         !        path name and length defined
         pthflg = 1
         IF (sptcnt < MAXSAV) THEN
            !           increment count of paths defined
            sptcnt = sptcnt + 1
            spttyp(sptcnt) = Pthtyp
            sptnam(sptcnt) = Pthnam
            sptlen(sptcnt) = Pthlen
         END IF
      END IF
   END IF

   200 IF (pthflg == 0) THEN
      !     file containing path not found
      Pthnam = " "
      Pthlen = 0
   END IF

END SUBROUTINE getpth


SUBROUTINE bldfnm(Pthlen, Pthnam, Iflnam, Filnam)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Given a path and an input file name,
   !  build a complete file name including the path.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Pthlen
   CHARACTER(52), INTENT(IN) :: Pthnam
   CHARACTER(12), INTENT(IN) :: Iflnam
   CHARACTER(64), INTENT(OUT) :: Filnam

   !  + + + ARGUMENT DEFINITIONS + + +
   !  PTHLEN - length of path name
   !  PTHNAM - path name
   !  IFLNAM - input base file name
   !  FILNAM - complete output file name

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Pthlen > 0) THEN
      !     use path name
      Filnam = Pthnam(1:Pthlen) // Iflnam
   ELSE
      !     just use base name
      Filnam = Iflnam
   END IF

END SUBROUTINE bldfnm

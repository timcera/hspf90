!

SUBROUTINE optout(Messfl, Wndnam, Torf, Lines, Width, Fout, Retc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   CHARACTER(*), INTENT(IN) :: Wndnam
   INTEGER, INTENT(OUT) :: Torf
   INTEGER, INTENT(OUT) :: Lines
   INTEGER, INTENT(OUT) :: Width
   INTEGER, INTENT(OUT) :: Fout
   INTEGER, INTENT(OUT) :: Retc
   !
   ! Local variable declarations
   !
   INTEGER, SAVE :: cnum, ind, inum, rnum
   INTEGER :: err, fsclu, sgrp
   INTEGER, DIMENSION(2) :: ival
   INTEGER, DIMENSION(1, 3) :: opt
   REAL, DIMENSION(1) :: rval
   CHARACTER(1), DIMENSION(80) :: tbuff
   EXTERNAL anprgt, qfopen, qrespm, zwnset
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine asks if output is to go to the terminal or a file.
   !     For the terminal option the user specifies the width and number
   !     of lines for the terminal.  for file the user specifies the width
   !     and the number of lines per page for printout.  For a flat file
   !     the user should specify a value greater than the expected output.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     WNDNAM - data window screen name
   !     TORF   - output option
   !              1 - terminal
   !              2 - file, flat or printed
   !     LINES  - number of lines for page or terminal screen
   !     WIDTH  - number of characters wide
   !     FOUT   - Fortran unit number for output
   !     RETC   - return code
   !              0 - successful
   !              1 - could not open output file

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA rnum, inum, cnum, ind/1, 2, 1, 4/

   !     + + + END SPECIFICATIONS + + +

   fsclu = 2
   Retc = 0
   err = 0

   !     set programmer specified defaults
   ival(1) = -999
   ival(2) = -999
   opt(1, 1) = 1
   !       valid number of lines
   IF (Lines > 5 .AND. Lines < 200000) ival(1) = Lines
   !       valid number of characters
   IF (Width > 40 .AND. Width < 250) ival(2) = Width
   !       set output target to file (instead of default of screen)
   IF (Torf/=1) opt(1, 1) = Torf

   !     get user specifications
   CALL zwnset(Wndnam)
   sgrp = 57
   CALL qrespm(Messfl, fsclu, sgrp, inum, rnum, cnum, ival, rval, opt, tbuff)
   IF (opt(1, 1) == 1) THEN
      !       terminal output, get unit number
      CALL anprgt(ind, Fout)
   ELSE
      !       file output, open file and get unit number
      CALL zwnset(Wndnam)
      sgrp = 12
      CALL qfopen(Messfl, fsclu, sgrp, Fout, err)
   END IF

   Torf = opt(1, 1)
   Lines = ival(1)
   Width = ival(2)
   !       problem opening file
   IF (err/=0) Retc = 1

END SUBROUTINE optout


SUBROUTINE reopen(Messfl, Sclu, Sgrp1, Sgrp2, Fout)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Sgrp1
   INTEGER :: Sgrp2
   INTEGER :: Fout
   !
   ! Local variable declarations
   !
   CHARACTER(64) :: fname
   INTEGER, SAVE :: keep, len1, len64, off, on, prev
   INTEGER :: rtcmnd
   EXTERNAL q1edit, q1init, qfclos, qfstat, qgetf, qstctf, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Open an output file.  If a file is already open, the
   !     name is displayed on the screen, and the user has the
   !     opportunity to use it.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - cluster group in message file
   !     SGRP1  - group number for case where no file is open
   !     SGRP2  - group number for case where file is open
   !     FOUT   - Fortran unit number of file

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA len1, len64, keep, prev, on, off/1, 64, 0, 4, 1, 0/

   !     + + + END SPECIFICATIONS + + +

   !     turn on Prev
   CALL zstcma(prev, on)

   IF (Fout <= 0) THEN
      Loop_1_1: DO
         !       no file open
         CALL q1init(Messfl, Sclu, Sgrp1)
         CALL q1edit(rtcmnd)
         !           file opened
         IF (rtcmnd == 1) CALL qgetf(len1, Fout)
         IF (rtcmnd/=-1) THEN

            !     turn Prev off
            CALL zstcma(prev, off)
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   ELSE
      !       a file is already open, get name
      CALL qfstat(Fout, fname)
      Loop_1_2: DO
         CALL q1init(Messfl, Sclu, Sgrp2)
         CALL qstctf(len1, len64, fname)
         CALL q1edit(rtcmnd)
         IF (rtcmnd == 1) THEN
            !           close old file and retrieve unit number of new file
            CALL qfclos(Fout, keep)
            CALL qgetf(len1, Fout)
            WRITE(99, *) " old file closed, new file opened"
         ELSE IF (rtcmnd == 2) THEN
            !           Prev, use old file, new file not opened
            WRITE(99, *) " using file already opened"
         END IF
         IF (rtcmnd/=-1) THEN
            CALL zstcma(prev, off)
            EXIT Loop_1_2
         END IF
      END DO Loop_1_2
   END IF

END SUBROUTINE reopen


SUBROUTINE stflop(Messfl, Sclu, Sgrp, Fout, Newfil, Retc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Sgrp
   INTEGER, INTENT(INOUT) :: Fout
   CHARACTER(64) :: Newfil
   INTEGER, INTENT(INOUT) :: Retc
   !
   ! Local variable declarations
   !
   INTEGER, SAVE :: fixyes, keep
   INTEGER :: inqerr, newf, opnflg
   LOGICAL :: od
   EXTERNAL qfclos, qfopfn
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Open a file for output.  If a file is already open, it checks
   !     to see if it is the requested file.  If the requested file is
   !     the same as the already open file, no action is taken.  If
   !     the requested file is different from the already open file,
   !     the open file is closed and the new file is opened.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of message file
   !     SCLU   - cluster number on message file
   !     SGRP   - group in SCLU containing file open message
   !     FOUT   - Fortran unit number of print output file
   !     NEWFIL - name of file for print output
   !     RETC   - return code
   !               0 - everything ok
   !              <0 - return code from file open

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     FIXYES - indicator for action to take when problem with file open
   !              2 - called subroutine should try to handle it
   !              0 - calling routine will print message
   !              1 - called routine will print message but not try to fix
   !     KEEP   - indicator for action to take when closing file
   !              0 - keep file
   !              1 - delete file

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA fixyes, keep/2, 0/

   !     + + + END SPECIFICATIONS + + +

   Retc = 0

   IF (Fout <= 0) THEN
      !       no file open, set flag to open this file
      opnflg = 1
   ELSE
      !       a file is already open, is it the requested file?
      INQUIRE(FILE=Newfil, NUMBER=newf, OPENED=od, IOSTAT=inqerr)
      !     write (99,*) '**** <-- inquire:  file = ', newfil
      !     write (99,*) '****             opened = ', od
      !     write (99,*) '****             iostat = ', inqerr
      !     write (99,*) '****               newf = ', newf
      !     write (99,*) '****               fout = ', fout
      IF (inqerr/=0) THEN
         !         error condition, assume new output file, close old one
         CALL qfclos(Fout, keep)
         opnflg = 1
         !         no error condition, what about the file
         !         Changed by Tim Cera, P.E. 06/06/16
         !         Boolean comparisons required .EQV. in g77
      ELSE IF (od .EQV. .TRUE.) THEN
         !           file is open
         opnflg = 0
         IF (newf/=Fout) THEN
            !             unxepected unit, close expected unit & renumber
            CALL qfclos(Fout, keep)
            Fout = newf
         END IF
      ELSE
         !           file is not open, open it
         opnflg = 1
      END IF
   END IF

   IF (opnflg == 1) THEN
      !       open the file
      CALL qfopfn(Messfl, Sclu, Sgrp, Newfil, fixyes, Fout, Retc)
      IF (Retc/=0) Fout = 0
   END IF

END SUBROUTINE stflop

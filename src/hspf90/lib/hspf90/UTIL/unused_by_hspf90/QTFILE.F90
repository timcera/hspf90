! SUBROUTINE qfstat was moved from '../QTFILE.F90'
SUBROUTINE qfstat(Funit, Fname)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     routine to return a file name if the file is open
   !     or blanks if it is not open

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Funit
   CHARACTER(1), INTENT(OUT), DIMENSION(64) :: Fname

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FUNIT - unit number of file being inquired
   !     FNAME - name of file being inquired

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(64) :: flname
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   flname = " "
   INQUIRE(UNIT = Funit, NAME=flname, ERR=100)
   100 READ(flname, 99001)(Fname(i), i = 1, 64)

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(64A1)

END SUBROUTINE qfstat


! SUBROUTINE ckname was moved from '../QTFILE.F90'
SUBROUTINE ckname(Path, Filnam, Rwflg, Funit)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Check a file name for validity, and open the file if valid.
   !     Returns 0 for the file unit number if the file is not valid.

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(20), INTENT(IN) :: Path
   CHARACTER(64), INTENT(IN) :: Filnam
   INTEGER, INTENT(IN) :: Rwflg
   INTEGER, INTENT(OUT) :: Funit

   !  + + + ARGUMENT DEFINITIONS + + +
   !     PATH   - screen name path
   !     FILNAM - file name
   !     RWFLG  - read/write flag, 1 - read, 2 - write
   !     FUNIT  - file unit number, 0 if file name not valid

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMESFL.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   LOGICAL :: flexst
   INTEGER :: i, i0, i1, i2, ioerr, msgfg, resp, sclu, sgrp
   CHARACTER(28) :: scname

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL getfun, prntxi, prntxt, qfclos, qresp, zwnset

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   sclu = 2
   msgfg = 0

   i = zlntxt(Path)
   scname = Path(1:i) // " Problem"

   ioerr = 0
   IF (Filnam == " ") THEN
      !       file name is blanks
      CALL zwnset(scname)
      sgrp = 28
      CALL prntxt(MESSFL, sclu, sgrp)
      Funit = 0
      ioerr = 1
      msgfg = 1
   END IF

   IF (ioerr == 0) THEN
      !       check if file exists w/ same name as FILNAM
      INQUIRE(FILE=Filnam, EXIST=flexst, IOSTAT=ioerr)
      IF (ioerr/=0) THEN
         !         error occurred during INQUIRE
         CALL zwnset(scname)
         sgrp = 51
         CALL prntxi(MESSFL, sclu, sgrp, ioerr)
         Funit = 0
         msgfg = 1
      END IF
   END IF
   IF (ioerr == 0) THEN
      !       ok so far, get unit number to work with
      CALL getfun(i1, Funit)
      IF (flexst) THEN
         !         file exists w/ same name
         IF (Rwflg == 1) THEN
            !           reading file, open as old
            OPEN(UNIT = Funit, FILE=Filnam, STATUS="OLD", IOSTAT=ioerr)
         ELSE
            !           writing to existing file, want to overwrite
            CALL zwnset(scname)
            sgrp = 17
            CALL qresp(MESSFL, sclu, sgrp, resp)
            IF (resp == 1) THEN
               !             user wants to overwrite
               OPEN(UNIT = Funit, FILE=Filnam, IOSTAT=ioerr)
            ELSE
               !             user does not want to overwrite, don't open file
               ioerr = 1
               msgfg = 1
            END IF
         END IF
         !         file does not exist
      ELSE IF (Rwflg == 1) THEN
         !           trying to open a file for reading, but does not exist
         CALL zwnset(scname)
         sgrp = 59
         CALL prntxt(MESSFL, sclu, sgrp)
         ioerr = 2
         msgfg = 1
      ELSE
         !           try to open file for writing
         OPEN(UNIT = Funit, FILE=Filnam, IOSTAT=ioerr)
      END IF
      IF (ioerr/=0) THEN
         !         problem opening file
         IF (msgfg == 0) THEN
            !           need a problem message
            CALL zwnset(scname)
            sgrp = 51
            CALL prntxi(MESSFL, sclu, sgrp, ioerr)
         END IF
         CALL getfun(i2, Funit)
         Funit = 0
      ELSE IF (Rwflg == 2) THEN
         !         check for write access
         WRITE(Funit, *, ERR=20, IOSTAT=ioerr) i1
         BACKSPACE(Funit)
         RETURN
         !           get here on write error
         20 CALL zwnset(scname)
         sgrp = 27
         CALL prntxi(MESSFL, sclu, sgrp, ioerr)
         CALL qfclos(Funit, i0)
         Funit = 0
      END IF
   END IF

END SUBROUTINE ckname

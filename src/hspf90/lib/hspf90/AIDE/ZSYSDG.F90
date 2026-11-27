!

SUBROUTINE zwrvdr(String, Line, Column)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  To write a string to a given screen position in the video
   !  reverse mode.

   !  ***  System specific for PRIME/VAX, calls to COLSET
   !  ***  replaced with calls to ZFMTWR,
   !  ***  thus ZCNTRL.INC not needed in this version

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(*), INTENT(IN) :: String
   INTEGER, INTENT(IN) :: Line
   INTEGER, INTENT(IN) :: Column

   !  + + + ARGUMENT DEFINITIONS + + +
   !  STRING - character string to write
   !  LINE   - starting line number to write
   !  COLUMN - starting column number to write

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zfmtwr, zwrscr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  set to inverse colors
   !  CALL COLSET (ZRFCOL,ZRBCOL)
   CALL zfmtwr(char(27) // "[7m")

   CALL zwrscr(String, Line, Column)

   !  set back to normal colors
   !  CALL COLSET (ZNFCOL,ZNBCOL)
   CALL zfmtwr(char(27) // "[0m")

END SUBROUTINE zwrvdr


SUBROUTINE gt1st(Pat, Attr, Ftime, Fdate, Fsize, Err)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT16
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  dummy routine to get first file name from directory

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(64), INTENT(IN) :: Pat
   INTEGER(KIND=INT16), INTENT(OUT) :: Attr
   INTEGER(KIND=INT16), INTENT(OUT) :: Ftime
   INTEGER(KIND=INT16), INTENT(OUT) :: Fdate
   INTEGER, INTENT(OUT) :: Fsize
   INTEGER(KIND=INT16), INTENT(OUT) :: Err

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

   Err = 1

END SUBROUTINE gt1st


SUBROUTINE gtnxt(Pat, Attr, Ftime, Fdate, Fsize, Err)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT16
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  dummy routine to get file names from directory

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(64), INTENT(IN) :: Pat
   INTEGER(KIND=INT16), INTENT(OUT) :: Attr
   INTEGER(KIND=INT16), INTENT(OUT) :: Ftime
   INTEGER(KIND=INT16), INTENT(OUT) :: Fdate
   INTEGER, INTENT(OUT) :: Fsize
   INTEGER(KIND=INT16), INTENT(OUT) :: Err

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

   Err = 1

END SUBROUTINE gtnxt

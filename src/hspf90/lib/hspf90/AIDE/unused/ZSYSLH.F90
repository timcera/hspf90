!

SUBROUTINE zwrvdr(String, Line, Column)
   IMPLICIT NONE
   INCLUDE 'ZCNTRL.INC'
   !
   ! Dummy argument declarations
   !
   CHARACTER(*) :: String
   INTEGER :: Line
   INTEGER :: Column
   EXTERNAL colset, zwrscr
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  To write a string to a given screen position in the video
   !  reverse mode.

   !  *** System specific for PC, calls to COLSET
   !  *** only valid on PC

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  STRING - character string to write
   !  LINE   - starting line number to write
   !  COLUMN - starting column number to write

   !  + + + COMMON BLOCKS + + +
   !  COMMON AREAS: ZCNTRL.INC contains control parameters

   !  + + + EXTERNALS + + +

   !  + + + END SPECIFICATIONS + + +

   !  set to inverse colors
   CALL colset(ZRfcol, ZRbcol)

   CALL zwrscr(String, Line, Column)

   !  set back to normal colors
   CALL colset(ZNfcol, ZNbcol)

END SUBROUTINE zwrvdr


SUBROUTINE gt1st(Pat, Attr, Ftime, Fdate, Fsize, Err)
   USE iso_fortran_env, ONLY: INT16
   IMPLICIT NONE
   !
   ! Dummy argument declarations
   !
   CHARACTER(64) :: Pat
   INTEGER(KIND=INT16) :: Attr
   INTEGER(KIND=INT16) :: Ftime
   INTEGER(KIND=INT16) :: Fdate
   INTEGER :: Fsize
   INTEGER(KIND=INT16), INTENT(OUT) :: Err
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  dummy routine to get first file name from directory

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + END SPECIFICATIONS + + +

   Err = 1

END SUBROUTINE gt1st


SUBROUTINE gtnxt(Pat, Attr, Ftime, Fdate, Fsize, Err)
   USE iso_fortran_env, ONLY: INT16
   IMPLICIT NONE
   !
   ! Dummy argument declarations
   !
   CHARACTER(64) :: Pat
   INTEGER(KIND=INT16) :: Attr
   INTEGER(KIND=INT16) :: Ftime
   INTEGER(KIND=INT16) :: Fdate
   INTEGER :: Fsize
   INTEGER(KIND=INT16), INTENT(OUT) :: Err
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  dummy routine to get file names from directory

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + END SPECIFICATIONS + + +

   Err = 1

END SUBROUTINE gtnxt

!

SUBROUTINE zwrvdr(String, Line, Column)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'ZCNTRL.INC'
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: String
   INTEGER, INTENT(IN) :: Line
   INTEGER, INTENT(IN) :: Column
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
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT16
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(64), INTENT(IN) :: Pat
   INTEGER(KIND=INT16), INTENT(OUT) :: Attr
   INTEGER(KIND=INT16), INTENT(OUT) :: Ftime
   INTEGER(KIND=INT16), INTENT(OUT) :: Fdate
   INTEGER, INTENT(OUT) :: Fsize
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
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT16
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(64), INTENT(IN) :: Pat
   INTEGER(KIND=INT16), INTENT(OUT) :: Attr
   INTEGER(KIND=INT16), INTENT(OUT) :: Ftime
   INTEGER(KIND=INT16), INTENT(OUT) :: Fdate
   INTEGER, INTENT(OUT) :: Fsize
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

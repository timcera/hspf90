! SUBROUTINE c1int was moved from '../UTSC90.F90'
SUBROUTINE c1int(I2char)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT16
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Standard Fortran input cannot poll without waiting; read the next
   !     line-buffered character just as c1in does.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER(KIND=INT16), INTENT(OUT) :: I2char

   !  + + + ARGUMENT DEFINITIONS + + +
   !     I2CHAR - integer*2 equivalent of keyboard response

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL c1in

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL c1in(I2char)

END SUBROUTINE c1int

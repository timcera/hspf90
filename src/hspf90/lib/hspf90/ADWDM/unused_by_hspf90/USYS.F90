! SUBROUTINE xclrsc was moved from '../USYS.F90'
SUBROUTINE xclrsc
   IMPLICIT NONE(TYPE, EXTERNAL)
   !  + + + END SPECIFICATIONS + + +
   WRITE(*, 99001)

   !  + + + PURPOSE + + +
   !  clear screen for hspf run
   !  pc specific

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + OUTPUT FORMATS + + +
   99001 FORMAT(1X, "[2J")

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

END SUBROUTINE xclrsc

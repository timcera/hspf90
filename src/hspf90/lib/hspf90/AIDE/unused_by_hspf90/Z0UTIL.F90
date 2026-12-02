! SUBROUTINE q1edsc was moved from '../Z0UTIL.F90'
SUBROUTINE q1edsc(Iret)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Edit screen of 1-dimensional data with control being
   !  returned to the application after each keystroke.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Iret

   !  + + + ARGUMENT DEFINITIONS + + +
   !  IRET   - value of user exit command

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: sglchr

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zedt0m

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  perform data screen editing with single character exit
   sglchr = 1
   CALL zedt0m(sglchr, Iret)

END SUBROUTINE q1edsc

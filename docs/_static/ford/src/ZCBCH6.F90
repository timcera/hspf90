!

SUBROUTINE zcbch6(Cfld, Zerr)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  dummy field call backs

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cfld
   INTEGER, INTENT(OUT) :: Zerr

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CFLD   - current field
   !  ZERR   - error code from call back - set to mean dummy used

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Zerr = -1

END SUBROUTINE zcbch6

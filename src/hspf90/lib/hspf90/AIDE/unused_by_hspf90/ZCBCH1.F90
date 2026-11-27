!

SUBROUTINE zcbch1(Cfld, Zerr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Cfld
   INTEGER, INTENT(OUT) :: Zerr
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  dummy field call backs

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CFLD   - current field
   !  ZERR   - error code from call back - set to mean dummy used

   !  + + + END SPECIFICATIONS + + +

   Zerr = -1

END SUBROUTINE zcbch1

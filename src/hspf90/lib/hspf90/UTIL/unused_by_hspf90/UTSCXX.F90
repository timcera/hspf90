! SUBROUTINE sccuhm was moved from '../UTSCXX.F90'
SUBROUTINE sccuhm(Crow, Ccol)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     moves the cursor home (1,1)

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(OUT) :: Crow
   INTEGER, INTENT(OUT) :: Ccol

   !  + + + ARGUMENT DEFINITIONS + + +
   !     CROW   - cursor ending row=1
   !     CCOL   - cursor ending column=1

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL sccumv

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Crow = 1
   Ccol = 1

   CALL sccumv(Crow, Ccol)

END SUBROUTINE sccuhm

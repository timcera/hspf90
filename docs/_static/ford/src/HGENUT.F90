FUNCTION celsus(Ftemp)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert temperature in Fahrenheit to Celsius.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Ftemp

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FTEMP  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +
   REAL :: celsus

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   celsus = (Ftemp - 32.0) * 0.5555

END FUNCTION celsus

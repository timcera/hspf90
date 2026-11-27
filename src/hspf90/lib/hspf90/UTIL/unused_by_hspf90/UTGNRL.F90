!

FUNCTION cnvtdg(Latlng)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   REAL :: cnvtdg
   INTEGER, INTENT(IN) :: Latlng
   !
   ! Local variable declarations
   !
   INTEGER :: deg, min, sec
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine computes latitude or longitude in degrees
   !     from an integer representation of degrees-minutes-seconds.
   !     Examples:
   !               593000 is converted to 59.5
   !              -723015 is converted to -72.5042

   !     + + + HISTORY + + +
   !     kmf - Nov 26, 1996, corrected computation

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     LATLNG - latitude or longitude in degrees, minutes, seconds

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + END SPECIFICATIONS + + +

   deg = Latlng / 10000
   min = (Latlng - deg * 10000) / 100
   sec = Latlng - deg * 10000 - min * 100

   cnvtdg = real(deg) + real(min) / 60.0 + real(sec) / 3600.0

END FUNCTION cnvtdg

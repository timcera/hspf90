! SUBROUTINE sydate was moved from '../DTTM90.F90'
SUBROUTINE sydate(Yr, Mo, Da)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This subroutine is used to retrieve the system date.
   !     Uses the Fortran 90 intrinsic date_and_time.
   !y2k  Note:  Returns a 2-digit year for backwords compatability
   !y2k  with older code.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Yr
   INTEGER, INTENT(OUT) :: Mo
   INTEGER, INTENT(OUT) :: Da

   !  + + + ARGUMENT DEFINITIONS + + +
   !     YR     - year (2-digit)
   !     MO     - month
   !     DA     - day

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(10) :: date, time, zone
   INTEGER, DIMENSION(8) :: values

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL date_and_time(date, time, zone, values)
   Yr = values(1)
   Yr = mod(Yr, 100)
   Mo = values(2)
   Da = values(3)

END SUBROUTINE sydate


! SUBROUTINE sytime was moved from '../DTTM90.F90'
SUBROUTINE sytime(Hr, Mn, Sc)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This subroutine is used to retrieve the system time.
   !     Uses the Fortran 90 intrinsic date_and_time.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(OUT) :: Hr
   INTEGER, INTENT(OUT) :: Mn
   INTEGER, INTENT(OUT) :: Sc

   !  + + + ARGUMENT DEFINITIONS + + +
   !     HR     - Number of hours since midnight
   !     MN     - Number of minutes since hour
   !     SC     - Number of seconds since minute

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(10) :: date, time, zone
   INTEGER, DIMENSION(8) :: values

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL date_and_time(date, time, zone, values)
   Hr = values(5)
   Mn = values(6)
   Sc = values(7)

END SUBROUTINE sytime

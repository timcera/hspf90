!

SUBROUTINE wdsysd(Idate)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Fetch system date and time for DSN creation/modification
   !     attributes.  *** FORTRAN 90 ONLY ***

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(OUT), DIMENSION(4) :: Idate

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IDATE  - integer array containing character representation of date
   !              (1) - 4-digit year
   !              (2) - 2-digit month and 2-digit day
   !              (3) - 2-digit hour and 2-digit month
   !              (4) - 2-digit second and 2 blanks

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
   READ(date(1:8), 99001) Idate(1), Idate(2)

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(2A4)
   READ(time(1:6), 99002) Idate(3), Idate(4)
   99002 FORMAT(a4, a2, 2X)

END SUBROUTINE wdsysd


SUBROUTINE sydatm(Yr, Mo, Dy, Hr, Mn, Sc)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Returns the current date and time.  Calls the Fortran 90
   !     intrinsic date_and_time for the date and time.
   !y2k  Note:  Returns a 2-digit year for backwords compatability
   !y2k  with older code.

   !  + + + DUMMY ARGUMENTS + + +
   !     + + + ARGUMENT DEFINITIONS
   !     YR     - year (2-digit)
   !     MO     - month
   !     DY     - day
   !     HR     - hour
   !     MN     - minute
   !     SC     - second

   INTEGER, INTENT(INOUT) :: Yr
   INTEGER, INTENT(OUT) :: Mo
   INTEGER, INTENT(OUT) :: Dy
   INTEGER, INTENT(OUT) :: Hr
   INTEGER, INTENT(OUT) :: Mn
   INTEGER, INTENT(OUT) :: Sc

   !  + + + ARGUMENT DEFINITIONS + + +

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
   Dy = values(3)
   Hr = values(5)
   Mn = values(6)
   Sc = values(7)

END SUBROUTINE sydatm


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

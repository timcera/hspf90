SUBROUTINE zr2min(Idates, Dates, Jdate, Nvals)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(OUT), DIMENSION(*) :: Idates
   REAL, INTENT(IN), DIMENSION(*) :: Dates
   INTEGER(KIND=INT32), INTENT(IN) :: Jdate
   INTEGER, INTENT(IN) :: Nvals
   !
   ! Local variable declarations
   !
   INTEGER :: i
   INTEGER(KIND=INT32) :: i1440, idiff, jul, min
   REAL :: rmin
   !
   ! End of declarations
   !

   !     Real Dates to Minutes for irregular interval time series data

   !     Converts a Date array in fractions of a day since a base date
   !     to minutes past midnight since the base date
   !     The compiler should show a type mismatch for IDATES

   !     Written by Bill Charley, HEC,  Jan 1990

   !     INTEGER*6 IDATES(*)

   !     INTEGER IDATES(*)

   i1440 = 1440

   DO i = 1, Nvals
      jul = INT(Dates(i), KIND=KIND(jul))
      rmin = Dates(i) - float(jul)
      rmin = (rmin * 1440.0) + 0.7
      min = int(rmin)
      idiff = jul - Jdate
      Idates(i) = (idiff * i1440) + min
   END DO

END SUBROUTINE zr2min

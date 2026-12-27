SUBROUTINE zmin2r(Idates, Dates, Bdate, Nvals)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Idates
   REAL, INTENT(OUT), DIMENSION(*) :: Dates
   REAL, INTENT(IN) :: Bdate
   INTEGER, INTENT(IN) :: Nvals
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     Minutes to Real Date for irregular interval time series data

   !     Converts a Date array in minutes past midnight of a base date
   !     to fractions of a day since the base date
   !     The compiler should show a type mismatch for IDATES

   !     Written by Bill Charley, HEC,  Jan 1990

   !     INTEGER*6 IDATES(*)

   !     INTEGER IDATES(*)

   IF (Nvals > 0) THEN
      DO i = 1, Nvals
         Dates(i) = real(Idates(i)) / 1440.0 + Bdate
      END DO
   END IF

END SUBROUTINE zmin2r

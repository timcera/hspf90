SUBROUTINE datjul(Cdate, Jul, Ierr)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*) :: Cdate
   INTEGER(KIND=INT32), INTENT(OUT) :: Jul
   INTEGER, INTENT(INOUT) :: Ierr
   !
   ! Local variable declarations
   !
   INTEGER :: iday, imon, iyr
   INTEGER(KIND=INT32), EXTERNAL :: iymdjl
   EXTERNAL datymd
   !
   ! End of declarations
   !

   !     This subroutine takes a date, in a variety of styles,
   !     and converts it into a julian date in days since Dec 31, 1899.
   !     If no year is provided, the current year is assumed.
   !     If no day is provided, the first of the month is assumed.

   !     Valid style dates include:
   !         March 21, 1982
   !         21 MAR 82
   !         21MAR82
   !         March 21, 1882
   !         March 82  (return julian date for March 21, 1982)
   !         21 March  (return julian date for March 21 of the current year
   !         [Note: March 21 will return julian date for March 1, 1921, not
   !          the 21st of March]
   !         3/21/82  or  3-21-82

   !     See the subroutine YMDDAT for a complete list

   !     CONVERT THE DATE TO YEAR, MONTH, DAY
   CALL datymd(Cdate, iyr, imon, iday, Ierr)

   !     CONVERT THIS FORM INTO JULIAN
   IF (Ierr == 0) THEN
      Jul = iymdjl(iyr, imon, iday)
   ELSE
      Jul = -777777
   END IF

END SUBROUTINE datjul

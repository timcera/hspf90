SUBROUTINE zincbk(Iblock, Jul, Iyr, Imon, Iday)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Iblock
   INTEGER(KIND=INT32), INTENT(OUT) :: Jul
   INTEGER, INTENT(INOUT) :: Iyr
   INTEGER, INTENT(INOUT) :: Imon
   INTEGER, INTENT(INOUT) :: Iday
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32), EXTERNAL :: iymdjl
   INTEGER, EXTERNAL :: jliymd
   INTEGER :: k
   !
   ! End of declarations
   !

   !     Increments to the next time block for
   !     all time-seires data

   !     Written by Bill Charley at HEC, 1989

   IF (Iblock == 1) THEN
      !     Increment by day
      Jul = iymdjl(Iyr, Imon, Iday) + 1
      k = jliymd(Jul, Iyr, Imon, Iday)

   ELSE IF (Iblock == 2) THEN
      !     Increment by month
      Imon = Imon + 1
      IF (Imon > 12) THEN
         Iyr = Iyr + 1
         Imon = Imon - 12
      END IF
      Jul = iymdjl(Iyr, Imon, Iday)

   ELSE IF (Iblock == 3) THEN
      !     Increment by year
      Iyr = Iyr + 1
      Jul = iymdjl(Iyr, Imon, Iday)

   ELSE IF (Iblock == 4) THEN
      !     Increment by decade
      Iyr = Iyr + 10
      Jul = iymdjl(Iyr, Imon, Iday)

   ELSE IF (Iblock == 5) THEN
      !     Increment by century
      Iyr = Iyr + 100
      Jul = iymdjl(Iyr, Imon, Iday)
   END IF

END SUBROUTINE zincbk

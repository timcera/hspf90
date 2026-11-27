SUBROUTINE zbegdt(Jul, Intl, Iyr, Imon, Iday, Iblock)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT) :: Jul
   INTEGER(KIND=INT32), INTENT(INOUT) :: Intl
   INTEGER, INTENT(INOUT) :: Iyr
   INTEGER, INTENT(INOUT) :: Imon
   INTEGER, INTENT(OUT) :: Iday
   INTEGER, INTENT(OUT) :: Iblock
   !
   ! Local variable declarations
   !
   INTEGER :: i
   INTEGER, EXTERNAL :: jliymd
   INTEGER(KIND=INT32), DIMENSION(4), SAVE :: kvals
   !
   ! End of declarations
   !

   !     For Regular interval time-series data, determine
   !     the standard start date and block length, given the
   !     time interval

   !       JUL  - JULIAN DATE SINCE 31DEC1899
   !       INTL - TIME INTERVAL IN MINUTES
   !       JULB - DATE OF START OF BLOCK

   !     INTEGER KVALS(4)
   DATA kvals/60, 1440, 10080, 525600/

   i = jliymd(Jul, Iyr, Imon, Iday)
   IF (Intl < kvals(1)) THEN

      !     USE DAILY BLOCK
      Iblock = 1
   ELSE IF (Intl < kvals(2)) THEN

      !     USE MONTHLY BLOCK - BACKUP TO FIRST DAY OF MONTH
      Iday = 1
      Iblock = 2
   ELSE IF (Intl < kvals(3)) THEN

      !     USE YEARLY BLOCK - BACKUP TO FIRST DAY OF YEAR
      Iday = 1
      Imon = 1
      Iblock = 3
   ELSE IF (Intl < kvals(4)) THEN

      !     USE DECADE BLOCK - BACKUP TO FIRST DAY OF DECADE
      Iday = 1
      Imon = 1
      Iyr = (Iyr / 10) * 10
      Iblock = 4
   ELSE

      !     USE CENTURY BLOCK - BACKUP TO FIRST DAY OF CENTURY
      Iday = 1
      Imon = 1
      Iyr = (Iyr / 100) * 100
      Iblock = 5
   END IF
   !     GO TO 800

END SUBROUTINE zbegdt

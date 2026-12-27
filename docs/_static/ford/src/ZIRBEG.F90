SUBROUTINE zirbeg(Ifltab, Jul, Ce, Iyr, Imon, Iday, Iblock, Minblk, Incblk)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: kitsin, &
         kitsda, &
         kitsmo, &
         kitsye, &
         kitsde, &
         kitsce
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(IN), DIMENSION(*) :: Ifltab
   INTEGER(KIND=INT32), INTENT(INOUT) :: Jul
   CHARACTER(*), INTENT(IN) :: Ce
   INTEGER, INTENT(INOUT) :: Iyr
   INTEGER, INTENT(INOUT) :: Imon
   INTEGER, INTENT(OUT) :: Iday
   INTEGER, INTENT(OUT) :: Iblock
   INTEGER, INTENT(OUT) :: Minblk
   INTEGER, INTENT(OUT) :: Incblk
   !
   ! Local variable declarations
   !
   CHARACTER(10), DIMENSION(5), SAVE :: cintls
   INTEGER :: i
   INTEGER, EXTERNAL :: jliymd
   !
   ! End of declarations
   !

   !     Get the beginning of an irregular block for irregular
   !     interval time series data

   !     GIVEN THE STARTING TIME AND THE TIME INTL, DETERMINE
   !     THE STANDARD START DATE AND BLOCK LENGTH

   !     JUL  - JULIAN DATE SINCE 31DEC1899
   !     CE - E PART OF PATHNAME

   !     INTEGER*6 IFLTAB(*)

   !     INTEGER IFLTAB(*)

   !ADD C.ZDSSKZ

   DATA cintls/"IR-DAY    ", "IR-MONTH  ", "IR-YEAR   ", "IR-DECADE ", "IR-CENTURY"/

   i = jliymd(Jul, Iyr, Imon, Iday)

   DO i = 1, 5
      IF (Ce(1:6) == cintls(i)(1:6)) THEN
         Iblock = i
         GOTO 100
      END IF
   END DO
   Iblock = -1
   RETURN

   100 Incblk = Ifltab(KItsin)

   !     USE DAILY BLOCK
   IF (Iblock == 1) THEN
      Minblk = Ifltab(KItsda)

      !     USE MONTHLY BLOCK - BACKUP TO FIRST DAY OF MONTH
   ELSE IF (Iblock == 2) THEN
      Iday = 1
      Minblk = Ifltab(KItsmo)

      !     USE YEARLY BLOCK - BACKUP TO FIRST DAY OF YEAR
   ELSE IF (Iblock == 3) THEN
      Iday = 1
      Imon = 1
      Minblk = Ifltab(KItsye)

      !     USE DECADE BLOCK - BACKUP TO FIRST DAY OF DECADE
   ELSE IF (Iblock == 4) THEN
      Iday = 1
      Imon = 1
      Iyr = (Iyr / 10) * 10
      Minblk = Ifltab(KItsde)

      !     USE CENTURY BLOCK - BACKUP TO FIRST DAY OF CENTURY
   ELSE IF (Iblock == 5) THEN
      Iday = 1
      Imon = 1
      Iyr = (Iyr / 100) * 100
      Minblk = Ifltab(KItsce)

   END IF

END SUBROUTINE zirbeg

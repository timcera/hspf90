FUNCTION jliymd(Jul, Iyr, Imon, Iday)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: jliymd
   INTEGER(KIND=INT32), INTENT(IN) :: Jul
   INTEGER, INTENT(OUT) :: Iyr
   INTEGER, INTENT(OUT) :: Imon
   INTEGER, INTENT(OUT) :: Iday
   !
   ! Local variable declarations
   !
   INTEGER :: i, ja
   INTEGER(KIND=INT32), SAVE :: ibase
   INTEGER(KIND=INT32), EXTERNAL :: iymdjl
   INTEGER(KIND=INT32) :: jul2, julb, julc
   !
   ! End of declarations
   !

   DATA ibase/693960/

   julc = Jul + ibase
   Iyr = INT(float(julc) / 365.2425, KIND=KIND(Iyr))
   DO i = 1, 20
      jul2 = iymdjl(Iyr, 1, 1)
      IF (jul2 > Jul) GOTO 100
      Iyr = Iyr + 1
   END DO

   jliymd = -1
   RETURN

   100 Iyr = Iyr - 1
   julb = iymdjl(Iyr, 1, 1)
   ja = min0(12, (Jul - julb + 28) / 28)
   DO Imon = ja, 12
      jul2 = iymdjl(Iyr, Imon, 1)
      IF (jul2 > Jul) GOTO 200
   END DO
   Imon = 13
   200 Imon = Imon - 1
   jul2 = iymdjl(Iyr, Imon, 1)
   Iday = Jul - jul2 + 1
   jliymd = 0

END FUNCTION jliymd

SUBROUTINE subdat(Cline)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MX = 14
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(INOUT) :: Cline
   !
   ! Local variable declarations
   !
   CHARACTER(3), DIMENSION(7), SAVE :: cd
   CHARACTER(9) :: cdat
   CHARACTER(1), DIMENSION(7), SAVE :: cday
   CHARACTER(4), DIMENSION(MX) :: cs
   CHARACTER(4), DIMENSION(MX), SAVE :: ct
   CHARACTER(8) :: ctim
   INTEGER :: i, id, iday, idow, imon, iwk, iy, iyr, j, jday, jdow, k, min
   INTEGER, EXTERNAL :: idaywk, jliymd
   INTEGER, DIMENSION(MX), SAVE :: it
   INTEGER(KIND=INT32) :: its, jul, jul001, julwk
   EXTERNAL cdatex, ctimex, curtim, datime
   !
   ! End of declarations
   !

   !     SUBSTITUTE THE DATE/TIME IN CLINE WHERE LOWER CASE APPEAR

   !     ddd - Julian day of current year  023
   !     dd  - Day of current month  03
   !     d   - Day of week as digit 1=Sunday  to  7=Saturday
   !     www - Day of week - SUN, MON, TUE
   !     ww  - Week number of current year 02   01 starts first Sunday
   !     w   - Day of week as a letter S=Sunday,  M T W H F A=Saturday
   !     mmm - Month of year FEB
   !     mm  - Month number of year 04
   !     yyyy- Year 1987
   !     yy  - Year 87
   !     y   - Year 7 for 1987
   !     hh  - Hour   13
   !     nn  - Minute  45
   !     ss  - Second  28

   DATA ct/"ddd ", "dd  ", "www ", "ww  ", "mmm ", "mm  ", "yyyy", "yy  ", "hh  ", "nn  ", "ss  ", &
         &"d", "w", "y"/

   DATA cd/"SUN", "MON", "TUE", "WED", "THU", "FRI", "SAT"/
   DATA cday/"S", "M", "T", "W", "H", "F", "A"/

   DATA it/3, 2, 3, 2, 3, 2, 4, 2, 2, 2, 2, 1, 1, 1/

   !C    WRITE(3,*) CLINE

   CALL cdatex(cdat)
   CALL ctimex(ctim)
   CALL curtim(jul, min)
   CALL datime(iy, jday, its)
   id = jliymd(jul, iyr, imon, iday)
   idow = idaywk(jul)
   jul001 = jul - jday + 1
   jdow = idaywk(jul001)
   julwk = jul001
   IF (jdow > 1) julwk = jul001 + (8 - jdow)
   iwk = (jul - julwk) / 7 + 1

   WRITE(cs(1), 99001) jday

   99001 FORMAT(i3.3, " ")
   cs(2) = cdat(1:2) // "  "
   cs(3) = cd(idow) // " "
   WRITE(cs(4), 99002) iwk
   cs(5) = cdat(4:6) // " "
   WRITE(cs(6), 99002) imon
   cs(7) = "19" // cdat(8:9)
   cs(8) = cdat(8:9) // "  "
   cs(9) = ctim(1:2) // "  "
   cs(10) = ctim(4:5) // "  "
   cs(11) = ctim(7:8) // "  "
   WRITE(cs(12), 99003) idow
   99003 FORMAT(i1, "   ")
   cs(13) = cday(idow)
   cs(14) = cdat(9:9)

   !C    WRITE(3,*) CT
   !C    WRITE(3,*) CS
   DO i = 1, MX
      k = it(i)
      j = index(Cline, ct(i)(1:k))
      !C    WRITE(3,*) I,K,J
      IF (j > 0) Cline(j:j + k - 1) = cs(i)(1:k)
   END DO
   99002 FORMAT(i2.2, "  ")
   !C    WRITE(3,*) CLINE
END SUBROUTINE subdat

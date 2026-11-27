FUNCTION iymdjl(Iyr, Imon, Iday)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER(KIND=INT32) :: iymdjl
   INTEGER, INTENT(IN) :: Iyr
   INTEGER, INTENT(INOUT) :: Imon
   INTEGER, INTENT(IN) :: Iday
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32), SAVE :: ibase
   INTEGER, EXTERNAL :: int4
   INTEGER :: jyr, mleap, nleap, nyr
   INTEGER, DIMENSION(12), SAVE :: nday
   !
   ! End of declarations
   !

   !     CONVERT FROM INTEGER IYR IMON IDAY DATE TO DAY COUNT

   !     ASSUME AT LEAST 20 BIT INTEGER
   !     USE BASE AS  1900 (01 JAN 1900 IS DAY 1)

   DATA nday/0, 31, 59, 90, 120, 151, 181, 212, 243, 273, 304, 334/
   DATA ibase/693960/

   nyr = Iyr
   IF (nyr < 100) nyr = nyr + 1900
   jyr = nyr - 1
   nleap = jyr / 4 + jyr / 400 - jyr / 100

   mleap = 0
   IF (Imon >= 3) THEN
      IF (mod(nyr, 4) == 0 .AND. (mod(nyr, 100)/=0 .OR. (mod(nyr, 100) == 0 .AND. mod(nyr, 400) == &
            0))) &
            & mleap = 1
   END IF
   IF ((Imon <= 0) .OR. (Imon >= 13)) THEN
      iymdjl = -777777
   ELSE
      !     IYMDJL=NYR*365+NLEAP+NDAY(IMON)+IDAY+MLEAP-IBASE
      iymdjl = nyr * int4(365) + nleap + nday(Imon) + Iday + mleap - ibase
   END IF

END FUNCTION iymdjl

FUNCTION nopers(Intrvl, Minday, Juls, Istime, Jule, Ietime)

   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: nopers
   INTEGER(KIND=INT32), INTENT(IN) :: Intrvl
   INTEGER, INTENT(INOUT) :: Minday
   INTEGER(KIND=INT32), INTENT(IN) :: Juls
   INTEGER, INTENT(IN) :: Istime
   INTEGER(KIND=INT32), INTENT(IN) :: Jule
   INTEGER, INTENT(IN) :: Ietime
   !
   ! Local variable declarations
   !
   INTEGER :: i, iday, idays, imins, imon, iyr, jday, jmon, jyr
   INTEGER(KIND=INT32) :: intl
   INTEGER, EXTERNAL :: jliymd
   REAL :: x, x1, xdays, xmins
   !
   ! End of declarations
   !

   !     FUNCTION DETERMINES NUMBER OF PERIODS
   !     BETWEEN TWO POINTS IN TIME, WHERE THE LENGTH OF THE
   !     PERIOD IS INTRVL, AND MINDAY DESIGNATES WHETHER
   !     INTRVL IS IN MINUTES OR DAYS.
   !     IF MINDAY=0, INTRVL IS IN MINUTES
   !     IF MINDAY=1, INTRVL IS IN DAYS
   !     UPDATED AUG82 TO HANDLE YEARLY INTERVALS AND
   !     DETERMINE A NEGATIVE NUMBER OF PERIODS.

   !     FOR PERIODS .GE. 1 MONTH, PROGRAM TAKES
   !     CARE OF UNEQUAL NO OF DAYS PER MONTH, LEAP
   !     DAYS, ETC.  HOWEVER FOR INTRVL .GE. MONTH,
   !     PERIOD MUST BE STANDARD (EG. 6 MONTHS, NOT
   !     6.5 MONTHS).

   !     INTRVL = INTERVAL (MINS, OR DAYS)
   !     MINDAY = 0 FOR MINS, = 1 FOR DAYS
   !     JULS = STARTING JULIAN DATE
   !     ISTIME = STARTING TIME IN MINUTES AFTER MIDNIGHT FROM JULS
   !     JULE, IETIME = ENDING DATE AND TIME.

   !     TESTED FOR THE STANDARD 14 INTERVALS OF NUMBER PERS
   !     BETWEEN -10,000 AND 10,000 ON HARRIS -- FOR YEARLY
   !     INTERVALS GOOD FOR NUMBER PERS OF -1,000 TO 1,000.

   intl = Intrvl
   IF (Minday/=0) THEN
      IF (intl >= 27) GOTO 100

      !     INTRVL IN DAYS, LESS THAN 1 MONTH
      intl = intl * 1440
   END IF
   IF (intl > 40000) THEN

      !     INTERVAL IS MONTHLY OR LARGER
      intl = intl / 1440
   ELSE

      !     INTERVAL LESS THAN 1 MONTH
      idays = Jule - Juls
      imins = Ietime - Istime
      IF (intl == 1440) THEN

         nopers = idays + (imins / intl)
         RETURN
      ELSE
         xdays = float(idays)
         xmins = float(imins)
         x = ((xdays / intl) * 1440.0) + (xmins / intl)
         !     CHECK FOR ROUND OFF ERROR AND (NEGATIVE) TRUNCATION
         x1 = x
         x = abs(x) + 0.001
         nopers = ifix(x)
         IF (x1 < 0) nopers = -nopers
         RETURN
      END IF
   END IF
   100 i = jliymd(Juls, iyr, imon, iday)
   i = jliymd(Jule, jyr, jmon, jday)
   IF (intl > 31) THEN

      intl = intl / 30
      i = (jday - iday) / 27
      i = jmon - imon + i
      nopers = ((jyr - iyr) * 12 + i) / intl
      RETURN
   END IF

   i = (jday - iday) / 27
   nopers = (jyr - iyr) * 12 + (jmon - imon) + i
   RETURN
END FUNCTION nopers

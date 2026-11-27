FUNCTION inctim(Intrvl, Minday, Nper, Juls, Istime, Jule, Ietime)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: inctim
   INTEGER(KIND=INT32), INTENT(IN) :: Intrvl
   INTEGER, INTENT(INOUT) :: Minday
   INTEGER, INTENT(IN) :: Nper
   INTEGER(KIND=INT32), INTENT(IN) :: Juls
   INTEGER, INTENT(IN) :: Istime
   INTEGER(KIND=INT32), INTENT(OUT) :: Jule
   INTEGER, INTENT(OUT) :: Ietime
   !
   ! Local variable declarations
   !
   INTEGER :: i, iday, imon, itemp, iyr, j, jy
   INTEGER(KIND=INT32) :: intl
   INTEGER(KIND=INT32), EXTERNAL :: iymdjl
   INTEGER, EXTERNAL :: jliymd
   REAL :: round, xmin, xtemp
   !
   ! End of declarations
   !

   !     FUNCTION INCREMENTS STARTING DATE AND TIME NPER
   !     NUMBER OF PERIODS,  WHERE THE LENGTH OF THE
   !     PERIOD IS INTRVL, AND MINDAY DESGINATES WHETHER
   !     INTRVL IS IN MINIUTES OR DAYS.
   !     IF MINDAY=0, INTRVL IS IN MINIUTES
   !     IF MINDAY=1, INTRVL IS IN DAYS
   !     UPDATED AUG82, ACCOUNTS FOR YEARLY INTERVALS AND
   !     WILL HANDLE ALL NEGATIVE INCREMENTS

   !     FOR PERIODS .GE. 1 MONTH, PROGRAM TAKES
   !     CARE OF UNEQUAL NO OF DAYS PER MONTH, LEAP
   !     DAYS, ETC.  HOWEVER FOR INTRVL .GE. MONTH,
   !     PERIOD MUST BE STANDARD (EG. 6 MONTHS, NOT
   !     6.5 MONTHS).

   !     INTRVL = INTERVAL (MINS, OR DAYS)
   !     MINDAY = 0 FOR MINS, = 1 FOR DAYS
   !     NPER = NUMBER OF PERIODS TO INCREMENT
   !     JULS = STARTING JULIAN DATE
   !     ISTIME = STARTING TIME IN MINUTES AFTER MIDNIGHT FROM JULS
   !     JULE, IETIME = RETURNED INCREMENTED TIME

   !     TESTED FOR THE STANDARD 14 INTERVALS OF INCREMENTS
   !     BETWEEN -10,000 AND 10,000 ON HARRIS -- FOR YEARLY
   !     INTERVALS GOOD FOR INCREMENTS OF -1,000 TO 1,000.

   intl = Intrvl
   IF (Minday/=0) THEN
      IF (intl >= 27) GOTO 200

      !     INTRVL IN DAYS, LESS THAN 1 MONTH
      intl = intl * 1440
   END IF
   IF (intl > 40000) THEN

      !     INTERVAL IS MONTHLY OR LARGER
      intl = intl / 1440
      GOTO 200
   ELSE IF (intl == 1440) THEN

      Jule = Juls + Nper
      Ietime = Istime
   ELSE

      !     INTERVAL LESS THAN 1 MONTH

      round = 0.00002
      IF (Nper < 0) round = -0.00002

      xtemp = (float(Nper) / 1440.0) * float(intl) + round
      itemp = ifix(xtemp)
      Jule = Juls + itemp
      xmin = (xtemp - float(itemp)) * 1440.0 + round
      !     XMIN = MOD(MOD(NPER,1440)*MOD(INTL,1440),1440)
      Ietime = Istime + ifix(xmin)
   END IF
   100 DO

      !     CLEAN UP ENDING TIME TO BE A VAULE BETWEEN 1 AND 1440 MINS
      IF (Ietime > 1440) THEN
         Ietime = Ietime - 1440
         Jule = Jule + 1
      ELSE IF (Ietime <= 0) THEN

         !     NEGATIVE INCREMENT
         DO WHILE (Ietime <= 0)
            Ietime = 1440 + Ietime
            Jule = Jule - 1
         END DO
      ELSE
         inctim = 0
         RETURN
      END IF
   END DO
   200 i = jliymd(Juls, iyr, imon, iday)
   i = intl / 29
   IF (i == 0) i = 1
   IF (i > 12) THEN
      j = intl / 12
      i = j * 12
   END IF

   i = i * Nper
   imon = imon + i
   jy = imon / 12
   imon = imon - (jy * 12)
   iyr = iyr + jy

   DO WHILE (imon <= 0)
      iyr = iyr - 1
      imon = imon + 12
   END DO

   DO WHILE (imon > 12)
      iyr = iyr + 1
      imon = imon - 12
   END DO

   IF (iday >= 27) THEN

      !     INCREMENT TIME TO LAST DAY OF MONTH
      imon = imon + 1
      iday = 1
      DO WHILE (imon > 12)
         iyr = iyr + 1
         imon = imon - 12
      END DO

      Jule = iymdjl(iyr, imon, iday) - 1
      Ietime = Istime
      inctim = 0
      GOTO 100
   ELSE
      Jule = iymdjl(iyr, imon, iday)
      Ietime = Istime
      inctim = 0
      GOTO 100
   END IF
END FUNCTION inctim

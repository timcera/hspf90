SUBROUTINE datime(Jyr, Nday, J10sec)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Jyr
   INTEGER, INTENT(OUT) :: Nday
   INTEGER(KIND=INT32), INTENT(OUT) :: J10sec
   !
   ! Local variable declarations
   !
   CHARACTER(10) :: ct
   INTEGER :: iday, ierr, imon
   INTEGER(KIND=INT32), EXTERNAL :: iymdjl
   INTEGER(KIND=INT32) :: j100sc, jhr, jmin, jsec, jul
   EXTERNAL datymd
   !
   ! End of declarations
   !

   !     PC VERSION

   !     INTEGER*2 IHR, IMIN, ISEC, I100SC, IYR, IMON, IDAY
   !     INTEGER*4 J10SEC, JDAY, JHR, JMIN, IYMDJL

   !     CALL GETTIM(IHR,IMIN,ISEC,I100SC)
   !     CALL GETDAT(IYR,IMON,IDAY)
   !     JYR = IYR
   !     JMON = IMON
   !     NDAY = IDAY
   !     JDAY = IYMDJL (JYR,JMON,NDAY)
   !     NDAY = JDAY - IYMDJL(JYR,1,1) + 1
   !     JHR = IHR
   !     JMIN = IMIN
   !     J100SC = I100SC
   !     J10SEC = JHR*36000 + JMIN*600 + J100SC/10

   !     Lahey Fortran version
   !      CALL TIME (CT)
   !      READ (CT, '(4(I2,1X))') JHR, JMIN, JSEC, J100SC
   !      J10SEC = (JHR * 36000) + (JMIN * 600) + (JSEC * 10) + (J100SC/10)
   !      CT = ' '
   !      CALL DATE (CT)
   !      CALL DATYMD (CT, JYR, IMON, IDAY, IERR)
   !      JUL = IYMDJL (JYR, IMON, IDAY)
   !      NDAY = JUL - IYMDJL (JYR, 1, 1) + 1

   !     CALL SYSTIM (JUL, ISEC)
   !     J10SEC = ISEC * 10
   !     I =  JLIYMD (JUL, JYR, IMON, IDAY)
   !     NDAY = JUL - IYMDJL (JYR, 1, 1) + 1

   !     FORTRAN 90
   CALL date_and_time(date=ct)
   CALL datymd(ct(5:6) // "/" // ct(7:8) // "/" // ct(1:4), Jyr, imon, iday, ierr)
   jul = iymdjl(Jyr, imon, iday)
   Nday = jul - iymdjl(Jyr, 1, 1) + 1

   CALL date_and_time(time=ct)
   READ(ct, "(3(I2), 1X, I2)") jhr, jmin, jsec, j100sc
   J10sec = (jhr * 36000) + (jmin * 600) + (jsec * 10) + (j100sc / 10)

END SUBROUTINE datime

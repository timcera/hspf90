SUBROUTINE curtim(Jul, Min)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT) :: Jul
   INTEGER, INTENT(OUT) :: Min
   !
   ! Local variable declarations
   !
   CHARACTER(8) :: cdate, ctime
   CHARACTER(4) :: chr
   INTEGER :: i
   INTEGER, EXTERNAL :: ihm2m
   EXTERNAL datjul, when
   !
   ! End of declarations
   !

   !     PROVIDES CURRENT HEC JULIAN DATE AND
   !     TIME IN MINS PAST MIDNIGHT WHEN CALLED

   !     INTEGER*4 JUL, IYMDJL

   !     INTEGER*2 IHR,IMIN,ISEC,I100SC
   !     INTEGER*2 IYR,IMON,IDAY

   !     CALL DATIME ( IYR, IDAY, ITSEC)
   !     JAN1 = IYMDJL ( IYR, 1, 1)
   !     JUL = JAN1 + IDAY - 1
   !     MIN = ITSEC/600

   CALL when(cdate, ctime)
   chr(1:2) = ctime(1:2)
   chr(3:4) = ctime(4:5)
   CALL datjul(cdate, Jul, i)
   Min = ihm2m(chr)

   !     CALL GETTIM(IHR,IMIN,ISEC,I100SC)
   !     JHR = IHR
   !     JMIN = IMIN
   !     MIN = JHR*60 + JMIN
   !     CALL GETDAT(IYR,IMON,IDAY)
   !     JYR = IYR
   !     JMON = IMON
   !     JDAY = IDAY
   !     JUL = IYMDJL(JYR,JMON,JDAY)

   !     CALL SYSTIM (JUL, ISEC)
   !     MIN = ISEC / 60

END SUBROUTINE curtim

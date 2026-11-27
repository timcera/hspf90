SUBROUTINE cdatex(Carray)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(OUT) :: Carray
   !
   ! Local variable declarations
   !
   CHARACTER(11) :: ct
   INTEGER :: ierr, ilen, ndate
   INTEGER(KIND=INT32) :: jul
   EXTERNAL chrfil, datjul, juldat
   !
   ! End of declarations
   !

   !     RETURNS THE CURRENT SYSTEM DATE IN A 9 CHARACTER
   !     MILITARY STYLE FORMAT.  E.G. 07 APR 82

   !     INTEGER IARRAY(3)

   !     INTEGER*2 IYR, IMON, IDAY
   !     INTEGER JYR, JMON, JDAY

   ilen = len(Carray)
   IF (ilen < 9) THEN
      CALL chrfil(Carray, "*")
      RETURN
   END IF

   !     HARRIS DATE ROUTINE
   !     CALL DATE(IARRAY)
   !     CALL HOLCHR (IARRAY,1,9,CARRAY,1)
   !     IF (CARRAY(1:1).EQ.' ') CARRAY(1:1) = '0'

   !     MS FORTRAN DATE ROUTINE
   !     CALL GETDAT (IYR, IMON, IDAY)
   !     JYR = IYR
   !     JMON = IMON
   !     JDAY = IDAY
   !     CALL YMDDAT (JYR, JMON, JDAY, 117, CARRAY, NDATE, IERR)

   !     Lahey Fortran
   !      CALL DATE (CARRAY)
   !      CALL DATJUL (CARRAY, JUL, IERR)
   !      CALL JULDAT (JUL, 117, CARRAY, NDATE)

   !     FORTRAN 90
   CALL date_and_time(date=ct)
   Carray = ct(5:6) // "/" // ct(7:8) // "/" // ct(1:4)
   CALL datjul(Carray, jul, ierr)
   CALL juldat(jul, 117, Carray, ndate)

   !     Unix
   !     CALL SYSTIM (JUL, ISEC)
   !     CARRAY = ' '
   !     CALL JULDAT (JUL, 117, CARRAY, NDATE)

   IF (ierr/=0) CALL chrfil(Carray, "*")

END SUBROUTINE cdatex

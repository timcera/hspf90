SUBROUTINE ctimex(Carray)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(10), INTENT(INOUT) :: Carray
   !
   ! Local variable declarations
   !
   INTEGER :: i
   INTEGER, DIMENSION(8) :: iarray
   EXTERNAL chrfil
   !
   ! End of declarations
   !

   !     INTEGER IARRAY(3)

   !     INTEGER*2 IHR,IMIN,ISEC,I100SC

   i = len(Carray)
   IF (i < 8) THEN
      CALL chrfil(Carray, "*")
      RETURN
   END IF

   !     Fortran 90
   CALL date_and_time(values=iarray)
   WRITE(Carray, 99001) iarray(5), iarray(6), iarray(7)
   99001 FORMAT(i2.2, ":", i2.2, ":", i2.2)

   !     Harris time routine
   !     DO 10 I = 1,3
   !     IARRAY(I) = 3H
   !10   CONTINUE

   !     CALL TIME(IARRAY)
   !     CALL HOLCHR(IARRAY,2,8,CARRAY,1)
   !     IF (CARRAY(1:1).EQ.' ') CARRAY(1:1) = '0'

   !     MS FORTRAN TIME ROUTINE
   !     CALL GETTIM (IHR,IMIN,ISEC,I100SC)
   !     WRITE (CARRAY,20) IHR,IMIN,ISEC
   !20   FORMAT (I2.2,':',I2.2,':',I2.2)

   !     Lahey time routine
   !     CALL TIME (CT)
   !     CT(9:) = ' '
   !     CARRAY = CT

   !     Unix time
   !     CALL SYSTIM (JUL, ISECS)
   !     IHR = ISECS / 3600
   !     IMIN = (ISECS - (IHR * 3600)) / 60
   !     ISEC = ISECS - (IHR * 3600) - (IMIN * 60)
   !     WRITE (CARRAY,20) IHR,IMIN,ISEC
   !20   FORMAT (I2.2,':',I2.2,':',I2.2)

END SUBROUTINE ctimex

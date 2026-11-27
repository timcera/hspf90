FUNCTION m2ihm(Min, Ctime)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: m2ihm
   INTEGER, INTENT(IN) :: Min
   CHARACTER(*), INTENT(INOUT) :: Ctime
   !
   ! Local variable declarations
   !
   CHARACTER(4) :: ctmp
   INTEGER :: ihr, ilen, jmin
   EXTERNAL chrfil
   !
   ! End of declarations
   !

   !     CONVER MINUTES TO MILITARY STYLE TIME (24 HOUR CLOCK TIME)

   ilen = len(Ctime)

   IF ((Min >= 0) .AND. (Min <= 1440)) THEN

      !     COMPUTE MILITARY STYLE TIME AS AN INTEGER
      ihr = Min / 60
      jmin = Min - (ihr * 60)
      m2ihm = (ihr * 100) + jmin

      IF (ilen < 4) RETURN

      WRITE(ctmp(1:2), 99001, ERR=100) ihr
      WRITE(ctmp(3:4), 99001, ERR=100) jmin

      Ctime = ctmp
      RETURN
   END IF

   100 CALL chrfil(Ctime, "*")
   m2ihm = -1
   99001 FORMAT(i2.2)
END FUNCTION m2ihm

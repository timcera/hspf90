FUNCTION ihm2m(Ctime)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: ihm2m
   CHARACTER(*), INTENT(IN) :: Ctime
   !
   ! Local variable declarations
   !
   INTEGER :: ihr, imin
   !
   ! End of declarations
   !

   !     CHANGE FROM CODED MILITARY TIME TO MINUTES SINCE MIDNIGHT

   READ(Ctime, 99001, ERR=100) ihr
   99001 FORMAT(i2)

   READ(Ctime, 99002, ERR=100) imin
   99002 FORMAT(2X, i2)

   ihm2m = (ihr * 60) + imin
   RETURN

   !     ERROR
   100 ihm2m = -1
END FUNCTION ihm2m

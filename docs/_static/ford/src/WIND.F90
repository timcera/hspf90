SUBROUTINE wind(Ilfn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Ilfn
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: ca
   INTEGER :: i
   !
   ! End of declarations
   !

   DO i = 1, 30000
      READ(Ilfn, 99001, ERR=100, END=100) ca
      99001 FORMAT(a)
   END DO

   100 BACKSPACE Ilfn
END SUBROUTINE wind

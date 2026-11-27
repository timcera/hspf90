SUBROUTINE qfclos(Ifl, I)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ifl
   INTEGER, INTENT(IN) :: I
   !
   ! End of declarations
   !

   IF (I >= 0) CLOSE(Ifl, ERR=99999)

   99999 END SUBROUTINE qfclos

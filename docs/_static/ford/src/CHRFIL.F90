SUBROUTINE chrfil(Cline, Chr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(INOUT) :: Cline
   CHARACTER(1), INTENT(IN) :: Chr
   !
   ! Local variable declarations
   !
   INTEGER :: i, nlen
   !
   ! End of declarations
   !

   !     FILE CHARACTER ARRAY CLINE WITH CHARACTER CHR

   nlen = len(Cline)
   DO i = 1, nlen
      Cline(i:i) = Chr
   END DO

END SUBROUTINE chrfil

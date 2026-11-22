SUBROUTINE vatt(Iatt)
   IMPLICIT NONE
   !
   ! COMMON variable declarations
   !
   INTEGER :: IVunit
   LOGICAL :: LAnsi, LCrt, LFirst
   COMMON /lansi / LAnsi, LFirst, LCrt, IVunit
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Iatt
   !
   ! Local variable declarations
   !
   CHARACTER(8) :: c
   EXTERNAL chrwt
   !
   ! End of declarations
   !

   !     SET ATT TO IATT
   !     0 = NORMAL
   !     1 = BOLD
   !     4 = UNDERLINE
   !     5 = BLINKING
   !     7 = REVERSE VIDEO

   IF (LAnsi) THEN
      WRITE(c, 99001) char(27), Iatt
      99001 FORMAT(a1, "[", i2.2, "m")
      CALL chrwt(IVunit, c, 5)
   END IF
END SUBROUTINE vatt

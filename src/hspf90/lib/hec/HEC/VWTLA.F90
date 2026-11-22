SUBROUTINE vwtla(Cl, Iatt, Irow, Icol)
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
   CHARACTER(*) :: Cl
   INTEGER, INTENT(INOUT) :: Iatt
   INTEGER, INTENT(INOUT) :: Irow
   INTEGER, INTENT(INOUT) :: Icol
   !
   ! Local variable declarations
   !
   INTEGER :: n
   EXTERNAL chrwt, vatt, vmovcr
   !
   ! End of declarations
   !

   !      ************************************************************
   !      *                                                          *
   !      *    CONVERTED TO IBM PC:                                  *
   !      *                                                          *
   !      *      CONVERSION BY:  JIM FOSS                            *
   !      *      DATE COMPLETED: MAY 6, 1987                         *
   !      *                                                          *
   !      ************************************************************
   !     WRITE LINE TO SCREEN WITH IATT AT IROW,ICOL

   IF (LAnsi) THEN
      CALL vatt(Iatt)
      CALL vmovcr(Irow, Icol)
      n = len(Cl)
      CALL chrwt(IVunit, Cl, n)
      CALL vatt(0)
   ELSE IF (LCrt) THEN
      CALL vmovcr(Irow, Icol)
      n = len(Cl)
      CALL chrwt(IVunit, Cl, n)
   END IF
END SUBROUTINE vwtla

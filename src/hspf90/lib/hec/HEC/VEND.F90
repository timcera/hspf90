SUBROUTINE vend
   IMPLICIT NONE
   !
   ! COMMON variable declarations
   !
   INTEGER :: IVunit
   LOGICAL :: LAnsi, LCrt, LFirst
   COMMON /lansi / LAnsi, LFirst, LCrt, IVunit
   !
   ! Local variable declarations
   !
   INTEGER :: i
   EXTERNAL chrwt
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
   !     MOVE CURSOR TO BOTTOM LEFT OF SCREEN
   IF (LAnsi) THEN
      CALL chrwt(IVunit, char(27) // "[999D", 6)
      CALL chrwt(IVunit, char(27) // "[99B", 5)
      !     ELSE IF ( LCRT ) THEN
      !     CALL GIOPLW ( IVUNIT, '23, I,23, IST )
   ELSE
      CALL chrwt(IVunit, char(13), 1)
      DO i = 1, 5
         CALL chrwt(IVunit, char(0), 1)
      END DO
      CALL chrwt(IVunit, char(10), 1)
      DO i = 1, 5
         CALL chrwt(IVunit, char(0), 1)
      END DO
   END IF
END SUBROUTINE vend

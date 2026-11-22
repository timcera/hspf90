SUBROUTINE verase
   IMPLICIT NONE
   !
   ! COMMON variable declarations
   !
   INTEGER :: IVunit
   LOGICAL :: LAnsi, LCrt, LFirst, LSpkap
   COMMON /lansi / LAnsi, LFirst, LCrt, IVunit
   COMMON /spkalf/ LSpkap
   EXTERNAL chrwt
   !
   ! End of declarations
   !

   !     ERASE SCREEN FOR ANSI TERMINAL  -  HOME CURSOR

   !     CALL VANSI ( 0 )

   IF (LSpkap) THEN
      CALL chrwt(IVunit, char(10), 1)
      RETURN
   END IF

   !     IF(LANSI) THEN
   CALL chrwt(IVunit, char(27) // "[2J", 4)
   CALL chrwt(IVunit, char(27) // "[01;01H", 8)
   !     CALL CHRWT(IVUNIT,CHAR(27)//'[01;01H',8)
   !     ELSE IF ( LCRT ) THEN
   !     CALL GIOPLW ( IVUNIT, '22, I, I, IST )
   !     ELSE
   !     CALL CHRWT(IVUNIT, CHAR(13),1)
   !     DO 10 I=1,1
   !  10 CALL CHRWT(IVUNIT, CHAR(0), 1)
   !     CALL CHRWT(IVUNIT, CHAR(10),1)
   !     DO 20 I=1,1
   !  20 CALL CHRWT(IVUNIT, CHAR(0), 1)
   !     CALL CHRWT(IVUNIT, ' - - - - - - - - - - - - - - - - - - - -',-1)
   !     CALL CHRWT(IVUNIT, ' - - - - - - - - - - - - - - - - - - -',-1)
   !     CALL CHRWT(IVUNIT, CHAR(13),1)
   !     DO 30 I=1,1
   !  30 CALL CHRWT(IVUNIT, CHAR(0), 1)
   !     CALL CHRWT(IVUNIT, CHAR(10),1)
   !     DO 40 I=1,1
   !  40 CALL CHRWT(IVUNIT, CHAR(0), 1)
   !     ENDIF
END SUBROUTINE verase

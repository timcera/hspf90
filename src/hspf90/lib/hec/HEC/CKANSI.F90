SUBROUTINE ckansi(Iunit, Lansi)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Iunit
   LOGICAL, INTENT(OUT) :: Lansi
   !
   ! Local variable declarations
   !
   CHARACTER(15) :: cbuff
   INTEGER :: i, ich, j, k, nchs
   INTEGER, DIMENSION(5) :: ibuff
   EXTERNAL chrfl1, chrfn1, chrit1, chrri1, chrwt1, wait
   !
   ! End of declarations
   !

   !     CHECKS TO SEE IF THE TERMINAL CONNECTED TO IUNIT
   !     RESPONDS TO ANSI COMMANDS
   !     LANSI IS RETURNED .TRUE. IF AN ANSI RESPONSE
   !     OCCURRED, OTHERWISE .FALSE.

   Lansi = .FALSE.

   !     TURN ON HOT READ
   CALL chrit1(Iunit, ibuff, 5)
   !     FLUSH TYPE-AHEAD BUFFER
   CALL chrfl1

   !     CONSTRUCT A DSR (DATA STATUS REPORT) REQUEST FOR CURSOR POSITION
   CALL chrwt1(char(27) // "[6n", 4)

   !     NOW GO INTO A READ-WAIT LOOP FOR UP TO 2.5 SECONDS,
   !     LOOKING FOR A REPORT CONTAINING THE CURSOR POSITION.
   !     THIS IS RETURNED AS ^[[l;cR
   !     IF THE R IS RETURNED, THEN LANSI = .TRUE.

   DO i = 1, 50
      CALL chrri1(cbuff, nchs)
      IF (nchs > 0) THEN
         !     Remove any parity bit
         DO j = 1, nchs
            ich = ichar(cbuff(j:j))
            !     ICH = ICH.AND.'00000177
            !     ICH = IAND(ICH,8#177)
            ich = iand(ich, 127)
            cbuff(j:j) = char(ich)
         END DO
         k = index(cbuff(1:nchs), "R")
         IF (k > 0) THEN
            Lansi = .TRUE.
            GOTO 100
         END IF
      END IF
      CALL wait(6, 0, j)
   END DO

   !     REPORT NOT FOUND (LANSI REMAINS .FALSE.)
   CALL chrfn1
   RETURN

   !     FLUSH BUFFER
   100 CALL wait(0, 5, j)
   CALL chrri1(cbuff, nchs)
   CALL chrfn1
END SUBROUTINE ckansi

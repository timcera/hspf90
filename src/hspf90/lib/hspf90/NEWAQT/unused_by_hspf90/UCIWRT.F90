!

SUBROUTINE uciwrt(Outfl, Wrtfg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Outfl
   INTEGER, INTENT(IN) :: Wrtfg
   !
   ! Local variable declarations
   !
   INTEGER :: i, j
   CHARACTER(78) :: tbuff
   EXTERNAL qfclos, ucisav, zwrscr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Write out a UCI file to disk.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     OUTFL  - Fortran unit number for output UCI file
   !     WRTFG  - write messages to screen flag

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (Wrtfg == 1) THEN
      !       outputting UCI file
      tbuff = " "
      j = 2
      DO i = 2, 6
         CALL zwrscr(tbuff, i, j)
      END DO
      tbuff = "Writing UCI file to disk"
      i = 6
      j = 26
      CALL zwrscr(tbuff(1:30), i, j)
   END IF

   CALL ucisav(Outfl)

   !     close UCI file
   IF (Wrtfg == 1) THEN
      i = 0
      CALL qfclos(Outfl, i)
   ELSE
      CLOSE(UNIT = Outfl)
   END IF

END SUBROUTINE uciwrt

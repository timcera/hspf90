SUBROUTINE wait(I1, I2, I3)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: I1
   INTEGER, INTENT(INOUT) :: I2
   INTEGER, INTENT(OUT) :: I3
   !
   ! Local variable declarations
   !
   REAL :: tim
   EXTERNAL waits
   !
   ! End of declarations
   !

   !     TEMPORARY SUBROUTINE FOR NON-HARRIS SITES

   I3 = 1
   IF (I2 == 0) THEN
      tim = I1 / 120.0
   ELSE IF (I2 == 1) THEN
      tim = 0.001 * I1
   ELSE IF (I2 == 2) THEN
      tim = I1 * 1.0
   ELSE IF (I2 == 3) THEN
      tim = I1 * 60.0
   ELSE
      I3 = 2
      !     RETURN
   END IF
   CALL waits(tim)
END SUBROUTINE wait

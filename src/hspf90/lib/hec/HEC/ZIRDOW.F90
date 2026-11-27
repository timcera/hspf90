SUBROUTINE zirdow(Icur, Npairs, Ndown, Imult, Buff)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Icur
   INTEGER, INTENT(IN) :: Npairs
   INTEGER, INTENT(IN) :: Ndown
   INTEGER, INTENT(INOUT) :: Imult
   REAL, INTENT(OUT), DIMENSION(*) :: Buff
   !
   ! Local variable declarations
   !
   INTEGER :: i, j, jcur, k
   !
   ! End of declarations
   !

   !     For irregular interval time series data
   !     Moves data in the array Buff down (or up) NDOWN spaces for
   !     insertion (or deletion) of data

   !     Written by Bill Charley

   IF (Ndown > 0) THEN

      !     Enlarge the Buffer
      jcur = Icur + Ndown
      DO i = Npairs, jcur, -1
         k = ((i - 1) * Imult) + 1
         j = ((i - Ndown - 1) * Imult) + 1
         IF (Imult == 3) Buff(k + 2) = Buff(j + 2)
         Buff(k + 1) = Buff(j + 1)
         Buff(k) = Buff(j)
      END DO

   ELSE IF (Ndown < 0) THEN

      !     Shrink the buffer
      DO i = Icur, Npairs
         k = ((i - 1) * Imult) + 1
         j = ((i - Ndown - 1) * Imult) + 1
         Buff(k) = Buff(j)
         Buff(k + 1) = Buff(j + 1)
         IF (Imult == 3) Buff(k + 2) = Buff(j + 2)
      END DO

   END IF

END SUBROUTINE zirdow

SUBROUTINE prtary(Array, Narray)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(INOUT), DIMENSION(*) :: Array
   INTEGER, INTENT(IN) :: Narray
   !
   ! Local variable declarations
   !
   INTEGER :: i, iend, ilines, istart, j
   !
   ! End of declarations
   !

   IF (mod(Narray, 8) == 0) THEN
      ilines = Narray / 8
   ELSE
      ilines = Narray / 8 + 1
   END IF

   DO i = 1, ilines
      istart = 8 * i - 7
      iend = 8 * i
      IF (iend >= Narray) iend = Narray
      WRITE(*, "(1X,8F9.2)")(Array(j), j = istart, iend)
   END DO

   WRITE(*, *) " "

END SUBROUTINE prtary

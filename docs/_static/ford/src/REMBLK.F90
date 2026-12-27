SUBROUTINE remblk(Cin, Cout, Nout)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Cin
   CHARACTER(*) :: Cout
   INTEGER, INTENT(OUT) :: Nout
   !
   ! Local variable declarations
   !
   INTEGER :: i, jin, jout
   !
   ! End of declarations
   !

   !     Remove blank characters from CIN, placeing output in COUT
   !     If CIN contains all blanks, COUT will be zero

   jin = len(Cin)
   jout = len(Cout)

   Nout = 0
   DO i = 1, jin
      IF (Cin(i:i)/=" ") THEN
         IF (Nout >= jout) RETURN
         Nout = Nout + 1
         Cout(Nout:Nout) = Cin(i:i)
      END IF
   END DO

END SUBROUTINE remblk

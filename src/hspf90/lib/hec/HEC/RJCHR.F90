SUBROUTINE rjchr(Cline)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(INOUT) :: Cline
   !
   ! Local variable declarations
   !
   CHARACTER(132) :: ctemp
   INTEGER :: j, n, nline
   EXTERNAL chrlnb
   !
   ! End of declarations
   !

   !     Right Justifies CLINE

   CALL chrlnb(Cline, n)
   IF (n/=0) THEN
      IF (n > 132) n = 132
      nline = len(Cline)
      IF (n < nline) THEN

         ctemp = Cline(1:n)
         j = nline - n + 1
         Cline(j:nline) = ctemp(1:n)
         IF (j > 1) Cline(1:j - 1) = " "
      END IF
   END IF

END SUBROUTINE rjchr

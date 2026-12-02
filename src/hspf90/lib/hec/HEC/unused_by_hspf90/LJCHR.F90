SUBROUTINE ljchr(Cline, Nline)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(INOUT) :: Cline
   INTEGER, INTENT(OUT) :: Nline
   !
   ! Local variable declarations
   !
   CHARACTER(132) :: ctemp
   INTEGER :: n
   INTEGER, EXTERNAL :: nindx
   EXTERNAL chrlnb
   !
   ! End of declarations
   !

   !     Left Justifies CLINE, and adjusts the length, NLINE

   IF (Nline > 0) THEN
      IF (Nline > 132) Nline = 132

      n = nindx(Cline(1:Nline), " ")
      IF (n > 1) THEN

         ctemp = Cline(1:Nline)
         Cline(1:Nline) = ctemp(n:Nline)
         n = Nline
         CALL chrlnb(Cline(1:n), Nline)
      END IF
   END IF

END SUBROUTINE ljchr

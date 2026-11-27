SUBROUTINE cjchr(Cline)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(INOUT) :: Cline
   !
   ! Local variable declarations
   !
   CHARACTER(132) :: ctemp
   INTEGER :: i, ibeg, iend, ilen, nline
   EXTERNAL chrflb
   !
   ! End of declarations
   !

   !     Center Justifies CLINE

   ilen = len(Cline)
   IF (ilen/=0) THEN
      CALL chrflb(Cline, ibeg, iend)
      IF (iend/=0) THEN

         nline = iend - ibeg + 1
         IF (nline > 132) nline = 132

         ctemp(1:nline) = Cline(ibeg:iend)
         Cline(ibeg:iend) = " "

         i = ((ilen - nline) / 2) + 1
         Cline(i:i + nline - 1) = ctemp(1:nline)
      END IF
   END IF

END SUBROUTINE cjchr

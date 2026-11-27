SUBROUTINE chrflb(Cstring, Ibeg, Iend)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*) :: Cstring
   INTEGER, INTENT(OUT) :: Ibeg
   INTEGER, INTENT(INOUT) :: Iend
   !
   ! Local variable declarations
   !
   INTEGER, EXTERNAL :: nindx
   EXTERNAL chrlnb
   !
   ! End of declarations
   !

   !     CHRFLB finds the positions of the first and last non-blank
   !     within a character string.  If the string contains all blanks,
   !     both positions are returned as zero.

   !     Variables:
   !        CSTRING - Input character string
   !        IBEG -    Position of the first non-blank character
   !        IEND -    Position of the last non-blank character

   !     Find the last non-blank
   CALL chrlnb(Cstring, Iend)

   IF (Iend == 0) THEN
      Ibeg = 0
   ELSE
      Ibeg = nindx(Cstring, " ")
   END IF

END SUBROUTINE chrflb

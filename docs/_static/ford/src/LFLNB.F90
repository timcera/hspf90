SUBROUTINE lflnb(Cline, Nbeg, Nlen, Ibegnb, Ilennb)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*) :: Cline
   INTEGER, INTENT(IN) :: Nbeg
   INTEGER, INTENT(IN) :: Nlen
   INTEGER, INTENT(OUT) :: Ibegnb
   INTEGER, INTENT(OUT) :: Ilennb
   !
   ! Local variable declarations
   !
   INTEGER :: j, nend
   INTEGER, EXTERNAL :: nindx, nindxr
   !
   ! End of declarations
   !

   !  PURPOSE:  TO LOCATE THE FIRST AND LAST NON-BLANK CHARACTER POSITION
   !            WITHIN A CHARACTER STING.

   !  INPUTS:  CLINE - CHARACTER STRING TO BE SEARCHED
   !           NBEG - INITIAL POSTION IN LINE OF STRING
   !           NLEN - NUMBER OF CHARACTERS IN STRING

   !  OUTPUTS:  IBEGNB - POSITION OF FIRST NON-BLANK CHARACTER IN LINE
   !            ILENNB - NUMBER OF CHARACTERS IN LINE FROM IBEGNB TO THE
   !                 LAST NON-BLANK CHARACTER

   !     CHECK FOR A NULL LOCATED
   IF (Nlen == 0) THEN
      Ibegnb = 0
      Ilennb = 0
      RETURN
   END IF

   nend = Nbeg + Nlen - 1
   Ibegnb = nindx(Cline(Nbeg:nend), " ")
   IF (Ibegnb > 0) THEN
      j = nindxr(Cline(Nbeg:nend), " ")
      Ilennb = j - Ibegnb + 1
      Ibegnb = Ibegnb + Nbeg - 1
   ELSE
      Ilennb = 0
   END IF

END SUBROUTINE lflnb

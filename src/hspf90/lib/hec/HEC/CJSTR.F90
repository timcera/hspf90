SUBROUTINE cjstr(Cstr1, Nbeg1, Nlen1, Cstr2, Nbeg2)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*) :: Cstr1
   INTEGER, INTENT(INOUT) :: Nbeg1
   INTEGER, INTENT(INOUT) :: Nlen1
   CHARACTER(*), INTENT(OUT) :: Cstr2
   INTEGER, INTENT(IN) :: Nbeg2
   !
   ! Local variable declarations
   !
   INTEGER :: i, j, k1, k2
   EXTERNAL lflnb
   !
   ! End of declarations
   !

   !     CENTER JUSTIFY STRING CSTR1 INTO CSTR2

   CALL lflnb(Cstr1, Nbeg1, Nlen1, k1, k2)
   IF (k1 == 0) THEN

      !     IA IS BLANK - BLANK IB
      Cstr2(Nbeg2:Nbeg2 + Nlen1 - 1) = " "
      RETURN
   END IF
   i = (Nlen1 - k2) / 2 + Nbeg2
   Cstr2(i:i + k2 - 1) = Cstr1(k1:k1 + k2 - 1)
   j = i - Nbeg2
   IF (j > 0) Cstr2(Nbeg2:Nbeg2 + j - 1) = " "
   j = i + k2
   IF (j < Nlen1 + Nbeg2) Cstr2(j:Nbeg2 + Nlen1 - 1) = " "
   RETURN
END SUBROUTINE cjstr

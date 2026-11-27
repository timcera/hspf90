SUBROUTINE ljstr(Cstr1, Nbeg1, Nlen1, Cstr2, Nbeg2)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*) :: Cstr1
   INTEGER, INTENT(INOUT) :: Nbeg1
   INTEGER, INTENT(OUT) :: Nlen1
   CHARACTER(*), INTENT(OUT) :: Cstr2
   INTEGER, INTENT(INOUT) :: Nbeg2
   !
   ! Local variable declarations
   !
   INTEGER :: i, j
   EXTERNAL lflnb
   !
   ! End of declarations
   !

   !     LEFT JUSTIFYS A STRING (CSTR1) INTO CSTR2

   CALL lflnb(Cstr1, Nbeg1, Nlen1, i, j)
   IF (i > 0 .AND. j > 0) THEN
      Cstr2(Nbeg2:j - 1 + Nbeg2) = Cstr1(i:j + i - 1)
      IF (j < Nlen1) Cstr2(j + Nbeg2:Nbeg2 + Nlen1 - 1) = " "
   ELSE
      Cstr2(Nbeg2:Nbeg2 + Nlen1 - 1) = " "
   END IF
END SUBROUTINE ljstr

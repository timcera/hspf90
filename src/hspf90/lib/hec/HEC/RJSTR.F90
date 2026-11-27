SUBROUTINE rjstr(Cstr1, Nbeg1, Nlen1, Cstr2, Nbeg2)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*) :: Cstr1
   INTEGER, INTENT(INOUT) :: Nbeg1
   INTEGER, INTENT(IN) :: Nlen1
   CHARACTER(*) :: Cstr2
   INTEGER, INTENT(IN) :: Nbeg2
   !
   ! Local variable declarations
   !
   INTEGER :: i, j, k, n, nend2
   EXTERNAL chrblk, lflnb
   !
   ! End of declarations
   !

   !     RIGHT JUSTIFYS A STRING (CSTR1) INTO CSTR2

   CALL lflnb(Cstr1, Nbeg1, Nlen1, i, j)

   IF (i <= 0) THEN
      CALL chrblk(Cstr2(Nbeg2:Nbeg2 + Nlen1 - 1))
      RETURN
   END IF

   nend2 = Nbeg2 + Nlen1 - 1
   k = nend2 - j + 1
   n = i + j - 1
   Cstr2(k:nend2) = Cstr1(i:n)
   k = k - 1
   IF (k >= Nbeg2) CALL chrblk(Cstr2(Nbeg2:k))

END SUBROUTINE rjstr

FUNCTION iscan(Cstr1, Nbeg1, Nlen1, Cstr2, Nbeg2, Nlen2, Ipos2)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: iscan
   CHARACTER(*) :: Cstr1
   INTEGER, INTENT(IN) :: Nbeg1
   INTEGER, INTENT(IN) :: Nlen1
   CHARACTER(*) :: Cstr2
   INTEGER, INTENT(IN) :: Nbeg2
   INTEGER, INTENT(IN) :: Nlen2
   INTEGER, INTENT(OUT) :: Ipos2
   !
   ! Local variable declarations
   !
   INTEGER :: i, iloc, nend1, nend2
   INTEGER, EXTERNAL :: indexr
   !
   ! End of declarations
   !

   !     SCAN CHARACTER STRING CSTR1 FOR ANY CHARACTERS IN CSTR2
   !     WHERE CSTR1 BEGINS AT NBEG1 WITH LENGTH NLEN1
   !     AND CSTR2 BEGINS AT NBEG2 WITH LENGTH NLEN2
   !     RETURN THE CHARACTER FOUND IN CSTR2 IN VARIABLE IPOS2

   !     IF NLEN1 IS POSITIVE, SEARCH IS MADE FROM LEFT TO RIGHT
   !     IF NLEN1 IS NEGATIVE, SEARCH IS MADE FROM RIGHT TO LEFT

   !     ISCAN IS ZERO IF NO MATCHES ARE FOUND

   !     YOU SHOULD USE INDEX OR INDEXR IF NLEN IS 1

   iscan = 0
   Ipos2 = 0
   IF (Nlen1 >= 0) THEN
      nend1 = Nbeg1 + Nlen1 - 1
   ELSE
      nend1 = Nbeg1 + Nlen1 + 1
   END IF
   nend2 = Nbeg2 + Nlen2 - 1

   IF (Nlen2 == 1) THEN
      IF (Nlen1 > 0) THEN
         iloc = index(Cstr1(Nbeg1:nend1), Cstr2(Nbeg2:nend2))
      ELSE
         iloc = indexr(Cstr1(nend1:Nbeg1), Cstr2(Nbeg2:nend2))
      END IF
      IF (iloc/=0) THEN
         Ipos2 = Nbeg2
         iscan = iloc + min0(Nbeg1, nend1) - 1
      ELSE
         iscan = 0
         Ipos2 = 0
      END IF
      RETURN
   END IF

   IF (Nlen1 > 0) THEN
      DO i = Nbeg1, nend1, 1
         Ipos2 = index(Cstr2(Nbeg2:nend2), Cstr1(i:i))
         IF (Ipos2 > 0) THEN
            iscan = i
            RETURN
         END IF
      END DO

   ELSE

      DO i = Nbeg1, nend1, -1
         Ipos2 = index(Cstr2(Nbeg2:nend2), Cstr1(i:i))
         IF (Ipos2 > 0) THEN
            iscan = i
            RETURN
         END IF
      END DO

   END IF

END FUNCTION iscan

FUNCTION nscan(Cstr1, Nbeg1, Nlen1, Cstr2, Nbeg2, Nlen2)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: nscan
   CHARACTER(*) :: Cstr1
   INTEGER, INTENT(IN) :: Nbeg1
   INTEGER, INTENT(IN) :: Nlen1
   CHARACTER(*) :: Cstr2
   INTEGER, INTENT(IN) :: Nbeg2
   INTEGER, INTENT(IN) :: Nlen2
   !
   ! Local variable declarations
   !
   INTEGER :: i, ipos, nbeg1m, nend1, nend2
   INTEGER, EXTERNAL :: nindx, nindxr
   !
   ! End of declarations
   !

   !     SCAN CHARACTER STRING CSTR1 FOR FIRST OR LAST NON-OCCURANCE
   !     OF ANY CHARACTERS IN CSTR2
   !     WHERE CSTR1 BEGINS AT NBEG1 WITH LENGTH NLEN1
   !     AND CSTR2 BEGINS AT NBEG2 WITH LENGTH NLEN2

   !     IF NLEN1 IS POSITIVE, SEARCH IS MADE FROM LEFT TO RIGHT
   !     IF NLEN1 IS NEGATIVE, SEARCH IS MADE FROM RIGHT TO LEFT

   !     NSCAN IS ZERO IF ALL MATCHES ARE FOUND

   !     YOU SHOULD USE NINDX OR NINDXR IF NLEN IS 1

   nscan = 0
   nbeg1m = Nbeg1
   IF (Nlen1 > 0) THEN
      nend1 = Nbeg1 + Nlen1 - 1
   ELSE
      nbeg1m = Nbeg1 + Nlen1 + 1
      nend1 = Nbeg1
   END IF
   nend2 = Nbeg2 + Nlen2 - 1

   IF (Nlen2 == 1) THEN
      IF (Nlen1 > 0) THEN
         nscan = nindx(Cstr1(nbeg1m:nend1), Cstr2(Nbeg2:nend2))
      ELSE
         nscan = nindxr(Cstr1(nbeg1m:nend1), Cstr2(Nbeg2:nend2))
      END IF
      IF (nscan > 0) nscan = nscan + nbeg1m - 1
      RETURN
   END IF

   IF (Nlen1 > 0) THEN
      DO i = nbeg1m, nend1, 1
         ipos = index(Cstr2(Nbeg2:nend2), Cstr1(i:i))
         IF (ipos == 0) THEN
            nscan = i
            RETURN
         END IF
      END DO

   ELSE

      DO i = nend1, nbeg1m, -1
         ipos = index(Cstr2(Nbeg2:nend2), Cstr1(i:i))
         IF (ipos == 0) THEN
            nscan = i
            RETURN
         END IF
      END DO

   END IF

END FUNCTION nscan

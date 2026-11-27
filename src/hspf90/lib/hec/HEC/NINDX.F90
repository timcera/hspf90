FUNCTION nindx(Cstr1, Cstr2)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: nindx
   CHARACTER(*), INTENT(IN) :: Cstr1
   CHARACTER(*), INTENT(IN) :: Cstr2
   !
   ! Local variable declarations
   !
   INTEGER :: i, ib, ie, iend1, iend2, n
   !
   ! End of declarations
   !

   !     NON-INDEX
   !     SEARCHES CHARACTER STRING CSTR1 FOR FIRST NON-OCCURANCE
   !     OF STRING CSTR2
   !     NINDX WILL BE THE POSITION OF THE LEFT MOST
   !     CHARACTER IN THE FIRST NON-MATCH OF TCSTR2
   !     IF ALL MATCH, NINDX WILL BE ZERO
   !     ALL MOST ALWAYS, CSTR2 WILL BE ONE CHARACTER LONG

   iend1 = len(Cstr1)
   iend2 = len(Cstr2)

   nindx = 0
   !     IS THE STRING TO MATCH TOO LONG?
   IF ((iend1 <= 0) .OR. (iend2 <= 0)) RETURN
   IF (iend2 > iend1) RETURN

   n = iend1 - iend2 + 1
   ib = 1
   ie = iend2

   DO i = 1, n
      IF (Cstr2(1:iend2)/=Cstr1(ib:ie)) THEN
         nindx = ib
         RETURN
      END IF
      !     NEXT CHARACTER
      ib = ib + 1
      ie = ie + 1
   END DO

END FUNCTION nindx

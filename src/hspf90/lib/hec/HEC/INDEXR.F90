FUNCTION indexr(Cstr1, Cstr2)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: indexr
   CHARACTER(*), INTENT(IN) :: Cstr1
   CHARACTER(*), INTENT(IN) :: Cstr2
   !
   ! Local variable declarations
   !
   INTEGER :: i, ib, ie, iend1, iend2, n
   !
   ! End of declarations
   !

   !     REVERSE INDEX
   !     SEARCHES CHARACTER STRING CSTR1 FOR STRING CSTR2
   !     GOING BACKWARDS (I.E. FROM END OF CSTR1)
   !     IF FOUND, INDEXR WILL BE THE POSITION OF THE LEFT MOST
   !     CHARACTER IN THE MATCH OF THE LAST OCCURANCE OF CSTR2
   !     IF NOT FOUND, INDEXR WILL BE ZERO

   iend1 = len(Cstr1)
   iend2 = len(Cstr2)

   indexr = 0
   !     IS THE STRING TO MATCH TOO LONG?
   IF (iend2 > iend1) RETURN

   n = iend1 - iend2 + 1
   ib = n
   ie = iend1

   DO i = 1, n
      IF (Cstr2(1:iend2) == Cstr1(ib:ie)) THEN
         indexr = ib
         RETURN
      END IF
      !     NEXT CHARACTER BACKWARDS
      ib = ib - 1
      ie = ie - 1
   END DO

END FUNCTION indexr

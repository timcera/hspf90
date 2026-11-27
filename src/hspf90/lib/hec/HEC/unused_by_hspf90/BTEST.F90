FUNCTION btest(Iw, Ibit)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   LOGICAL :: btest
   INTEGER, INTENT(IN) :: Iw
   INTEGER, INTENT(IN) :: Ibit
   !
   ! Local variable declarations
   !
   INTEGER :: ix
   !
   ! End of declarations
   !

   ix = ibits(Iw, Ibit, 1)
   IF (ix == 0) THEN
      btest = .FALSE.
   ELSE
      btest = .TRUE.
   END IF

END FUNCTION btest

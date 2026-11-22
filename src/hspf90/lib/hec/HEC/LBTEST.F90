FUNCTION lbtest(Iw, Ibit)
   IMPLICIT NONE
   !
   ! Function and Dummy argument declarations
   !
   LOGICAL :: lbtest
   INTEGER, INTENT(INOUT) :: Iw
   INTEGER, INTENT(INOUT) :: Ibit
   !
   ! End of declarations
   !

   lbtest = btest(Iw, Ibit)

END FUNCTION lbtest

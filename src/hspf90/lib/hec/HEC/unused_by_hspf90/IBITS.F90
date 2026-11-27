FUNCTION ibits(Iw, Ibit, Nbits)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: ibits
   INTEGER, INTENT(IN) :: Iw
   INTEGER, INTENT(IN) :: Ibit
   INTEGER, INTENT(IN) :: Nbits
   !
   ! Local variable declarations
   !
   INTEGER :: i, ix, iy
   !
   ! End of declarations
   !

   ix = 0
   DO i = 0, Nbits - 1
      ix = ibset(ix, i)
   END DO
   iy = ishft(Iw, -Ibit)
   ibits = iand(ix, iy)

END FUNCTION ibits

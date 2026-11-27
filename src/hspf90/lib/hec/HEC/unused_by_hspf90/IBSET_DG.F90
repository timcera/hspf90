FUNCTION ibset(Iw, Ibit)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: ibset
   INTEGER, INTENT(IN) :: Iw
   INTEGER, INTENT(IN) :: Ibit
   !
   ! Local variable declarations
   !
   INTEGER :: i, ix
   !
   ! End of declarations
   !

   !     SET OF MIL-STD-1753 EXTENTION TO F77

   !     I=MOD(IBIT,24)
   !     I=MOD(IBIT,16)
   i = mod(Ibit, 32)
   ix = 1
   ix = ishft(ix, i)
   ibset = ior(Iw, ix)

END FUNCTION ibset

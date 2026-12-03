MODULE hspf_special_user_variable_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INTEGER, PARAMETER :: mxspuv = 3000, mxspux = 5000
   INTEGER :: spucnt, spupos(mxspuv), sputyp(mxspuv), spusub(3, mxspux), &
         spuadd(mxspux), spuact(mxspux)
   REAL :: spufrc(mxspux)
   CHARACTER(LEN=6) :: spuvnm(mxspuv), spunam(mxspux)
   CHARACTER(LEN=1) :: spuvn1(mxspuv * 6), spuna1(mxspux * 6)
   EQUIVALENCE(spuvnm, spuvn1), (spunam, spuna1)
   PUBLIC :: &
         mxspuv, mxspux, spucnt, spupos, sputyp, spusub, spuadd, spuact, spufrc, spuvnm, spunam, &
         spuvn1
END MODULE hspf_special_user_variable_state

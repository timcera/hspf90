MODULE hspf_special_user_variable_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INTEGER, PARAMETER, PUBLIC :: mxspuv = 3000, mxspux = 5000
   INTEGER, PUBLIC :: spucnt, spupos(mxspuv), sputyp(mxspuv), spusub(3, mxspux), &
         & spuadd(mxspux), spuact(mxspux)
   REAL, PUBLIC :: spufrc(mxspux)
   CHARACTER(LEN=6), PUBLIC :: spuvnm(mxspuv), spunam(mxspux)
   CHARACTER(LEN=1), PUBLIC :: spuvn1(mxspuv * 6), spuna1(mxspux * 6)
   EQUIVALENCE(spuvnm, spuvn1), (spunam, spuna1)
END MODULE hspf_special_user_variable_state

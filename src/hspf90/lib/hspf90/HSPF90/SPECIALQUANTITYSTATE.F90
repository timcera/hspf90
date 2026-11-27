MODULE hspf_special_quantity_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INTEGER, PARAMETER, PUBLIC :: mxspvq = 7500, mxpipe = 20000
   INTEGER, PUBLIC :: nvqd, uvqopn(2, mxspvq), uvqopx(mxspvq), uvqsub(3, mxspvq), &
         & uvqadd(mxspvq), uvqtyp(mxspvq), uvqlag(mxspvq), uvqagg(mxspvq), uvqafg(mxspvq), &
         & uvqpos(mxspvq), uvqlen(mxspvq), ivqpip(mxpipe)
   REAL, PUBLIC :: uvqmul(mxspvq), uvqpip(mxpipe)
   CHARACTER(LEN=6), PUBLIC :: uvqnam(mxspvq), uvqbnm(mxspvq)
   CHARACTER(LEN=1), PUBLIC :: uvqnm1(mxspvq * 6), uvqbn1(mxspvq * 6)
   EQUIVALENCE(ivqpip, uvqpip), (uvqnam, uvqnm1), (uvqbnm, uvqbn1)
END MODULE hspf_special_quantity_state

MODULE hspf_special_quantity_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INTEGER, PARAMETER :: mxspvq = 7500, mxpipe = 20000
   INTEGER :: nvqd, uvqopn(2, mxspvq), uvqopx(mxspvq), uvqsub(3, mxspvq), &
         uvqadd(mxspvq), uvqtyp(mxspvq), uvqlag(mxspvq), uvqagg(mxspvq), uvqafg(mxspvq), &
         uvqpos(mxspvq), uvqlen(mxspvq), ivqpip(mxpipe)
   REAL :: uvqmul(mxspvq), uvqpip(mxpipe)
   CHARACTER(LEN=6) :: uvqnam(mxspvq), uvqbnm(mxspvq)
   CHARACTER(LEN=1) :: uvqnm1(mxspvq * 6), uvqbn1(mxspvq * 6)
   EQUIVALENCE(ivqpip, uvqpip), (uvqnam, uvqnm1), (uvqbnm, uvqbn1)
   PUBLIC :: &
         mxspvq, mxpipe, nvqd, uvqopn, uvqopx, uvqsub, uvqadd, uvqtyp, uvqlag, uvqagg, uvqafg, &
         uvqpos, uvqlen, ivqpip, uvqmul, uvqpip, uvqnam, uvqbnm, uvqnm1
END MODULE hspf_special_quantity_state

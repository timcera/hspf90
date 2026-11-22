!     include file CSPVQD.INC - common block to store special action
!     conditions
COMMON/cspvqd/nvqd, uvqopn, uvqopx, uvqsub, uvqadd, uvqtyp, uvqmul, &
   uvqlag, uvqagg, uvqafg, uvqpos, uvqlen, uvqpip

INTEGER :: nvqd, uvqopn(2, mxspvq), uvqopx(mxspvq), &
           uvqsub(3, mxspvq), uvqadd(mxspvq), &
           uvqagg(mxspvq), uvqafg(mxspvq), uvqpos(mxspvq), &
           uvqtyp(mxspvq), uvqlag(mxspvq), uvqlen(mxspvq)
REAL :: uvqmul(mxspvq), uvqpip(mxpipe)

EQUIVALENCE(ivqpip, uvqpip)
INTEGER :: ivqpip(mxpipe)

COMMON/spuvqc/uvqnam, uvqbnm
CHARACTER(LEN=6) :: uvqnam(mxspvq), uvqbnm(mxspvq)

EQUIVALENCE(uvqnam, uvqnm1), (uvqbnm, uvqbn1)
CHARACTER(LEN=1) :: uvqnm1(mxspvq*6), uvqbn1(mxspvq*6)

!     NVQD   - number of UVQUANs
!     UVQOPN - OMCODE of base operation
!     UVQOPX - index of base operation in OPN-SEQUENCE block
!     UVQSUB - subscripts of base variable
!     UVQADD - address of base variable
!     UVQTYP - type of UVQUAN: 2-integer; 3-real; 4-double precision
!     UVQMUL - multiplier on base variable
!     UVQLAG - number of intervals to lag value(s) of base variable
!     UVQAGG - number of intervals to aggregate value(s) of base variable
!     UVQAFG - aggregation flag: 1-sum; 2-aver (can't be integer); 3-max; 4-min;
!     UVQPOS - starting position of values in pipe
!     UVQLEN - length of (i.e. number of values in) pipe
!     UVQPIP - pipe containing base values
!     UVQNAM - name of UVQUAN
!     UVQBNM - name of base variable

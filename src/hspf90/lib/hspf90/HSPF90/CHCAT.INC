!

!     include file CHCAT.INC

COMMON/chcat/ncat
INTEGER :: ncat

COMMON/chcatc/catnam, cattag
CHARACTER(LEN=16) :: catnam(mxcat)
CHARACTER(LEN=2) :: cattag(mxcat)

EQUIVALENCE(cattag, cattg1)
CHARACTER(LEN=1) :: cattg1(2, mxcat)

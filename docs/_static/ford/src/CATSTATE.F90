MODULE hspf_category_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INTEGER, PARAMETER :: mxcat = 100
   INTEGER, PUBLIC :: ncat
   CHARACTER(LEN=16), PUBLIC :: catnam(mxcat)
   CHARACTER(LEN=2), PUBLIC :: cattag(mxcat)
   CHARACTER(LEN=1), PUBLIC :: cattg1(2, mxcat)
   EQUIVALENCE(cattag, cattg1)
END MODULE hspf_category_state

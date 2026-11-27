MODULE hspf_vname_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INTEGER, PARAMETER :: maxvnm = 1800
   CHARACTER(LEN=6), PUBLIC :: vnamlb(maxvnm), optylb(15)
   CHARACTER(LEN=1), PUBLIC :: vnaml1(maxvnm * 6), optyl1(90)
   EQUIVALENCE(vnamlb, vnaml1), (optylb, optyl1)
END MODULE hspf_vname_state

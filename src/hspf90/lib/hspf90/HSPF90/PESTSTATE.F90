MODULE hspf_pest_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXPST.INC'
   INTEGER :: used, num(maxvec), id(maxvec)
   REAL :: supvar(maxnum, maxvec)
END MODULE hspf_pest_state

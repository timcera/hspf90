!     information from pest supplemental file

!     + + + PARAMETERS + + +
INCLUDE 'PMXPST.INC'

COMMON/cpest/used, num, id, supvar
INTEGER :: used, num(maxvec), id(maxvec)
REAL :: supvar(maxnum, maxvec)

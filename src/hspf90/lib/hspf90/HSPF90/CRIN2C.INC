!     run interpreter common - character variables (see also CRIN3C.INC)

COMMON/crinc/optyp, tabnam
CHARACTER(LEN=6) :: optyp
CHARACTER(LEN=12) :: tabnam(maxttp)

!     + + + EQUIVALENCES + + +
EQUIVALENCE(tabnam, tabnm1), (optyp, optyp1)
CHARACTER(LEN=1) :: tabnm1(12, maxttp), optyp1(6)

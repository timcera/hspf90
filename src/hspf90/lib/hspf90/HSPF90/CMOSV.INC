!    AREA RESERVED FOR OSVS:

!     + + + PARAMETERS + + +
INCLUDE 'PMXOSV.INC'

!     SPECIAL COMMON SCRTCH
COMMON/scrtch/osv
INTEGER :: osv(maxosv)

INTEGER :: asvec(2)
REAL :: osvr(maxosv)
EQUIVALENCE(osv(1), osvr(1)), (osv(1), asvec(1))

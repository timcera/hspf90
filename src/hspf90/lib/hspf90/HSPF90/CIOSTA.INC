!       state variables

!     + + + PARAMETERS + + +
INCLUDE 'PMXSTA.INC'
INCLUDE 'PMXOSV.INC'

INTEGER :: maxos2
PARAMETER(maxos2=25000)

COMMON/ciosta/colcnt, repcod, repstp, repdat, rstdat, &
   coldat, stacnt, opnum, typ, &
   addr, osvrst, osvren, dum1, osv, stval
INTEGER :: colcnt, repcod, repstp, repdat(5), rstdat(5), &
           coldat(5, maxstc), stacnt, opnum(maxsta), typ(maxsta), &
           addr(maxsta), osvrst(maxsta), osvren(maxsta), dum1, &
           osv(maxosv), stval(maxsta, maxstc)

!     + + + EQUIVALENCES + + +
EQUIVALENCE(osv, osvr), (osv, osvd), (stval, stvalr)
REAL :: osvr(maxosv), stvalr(maxsta, maxstc)
REAL(KIND=REAL64) :: osvd(maxos2)

COMMON/ciostc/crcod, stnam, opnam, varnam, sub
CHARACTER(LEN=2) :: crcod
CHARACTER(LEN=6) :: opnam(maxsta), varnam(maxsta), sub(3, maxsta)
CHARACTER(LEN=15) :: stnam

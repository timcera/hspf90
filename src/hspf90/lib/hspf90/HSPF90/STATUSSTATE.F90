MODULE hspf_status_state
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INTEGER, PARAMETER :: maxsta = 15000, maxstc = 75, maxosv = 500000, maxos2 = 25000
   INTEGER :: colcnt, repcod, repstp, repdat(5), rstdat(5), coldat(5, maxstc), &
         stacnt, opnum(maxsta), typ(maxsta), addr(maxsta), osvrst(maxsta), osvren(maxsta), &
         dum1, osv(maxosv), stval(maxsta, maxstc)
   REAL :: stvalr(maxsta, maxstc)
   CHARACTER(LEN=2) :: crcod
   CHARACTER(LEN=6) :: opnam(maxsta), varnam(maxsta), sub(3, maxsta)
   CHARACTER(LEN=15) :: stnam
   REAL :: osvr(maxosv)
   REAL(KIND=REAL64) :: osvd(maxos2)
   EQUIVALENCE(osv, osvr), (osv, osvd), (stval, stvalr)
   PUBLIC :: &
         maxsta, maxstc, maxosv, colcnt, repcod, repstp, repdat, rstdat, coldat, stacnt, opnum, &
         typ, addr, osvrst, osvren, osv, stval, stvalr, crcod, opnam, varnam, sub, stnam, osvr, &
         osvd
END MODULE hspf_status_state

MODULE hspf_status_state
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INTEGER, PARAMETER, PUBLIC :: maxsta = 15000, maxstc = 75, maxosv = 500000, maxos2 = 25000
   INTEGER, PUBLIC :: colcnt, repcod, repstp, repdat(5), rstdat(5), coldat(5, maxstc), &
         & stacnt, opnum(maxsta), typ(maxsta), addr(maxsta), osvrst(maxsta), osvren(maxsta), &
         & dum1, osv(maxosv), stval(maxsta, maxstc)
   REAL, PUBLIC :: stvalr(maxsta, maxstc)
   CHARACTER(LEN=2), PUBLIC :: crcod
   CHARACTER(LEN=6), PUBLIC :: opnam(maxsta), varnam(maxsta), sub(3, maxsta)
   CHARACTER(LEN=15), PUBLIC :: stnam
   REAL, PUBLIC :: osvr(maxosv)
   REAL(KIND=REAL64), PUBLIC :: osvd(maxos2)
   EQUIVALENCE(osv, osvr), (osv, osvd), (stval, stvalr)
END MODULE hspf_status_state

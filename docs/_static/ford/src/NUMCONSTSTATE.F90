MODULE hspf_numeric_constant_state
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32, &
         REAL64
   IMPLICIT NONE
   PRIVATE
   INTEGER(KIND=INT32), PUBLIC :: rprec, dprec
   REAL, PUBLIC :: r0min, rp1min, r0max
   REAL(KIND=REAL64), PUBLIC :: d0min, dp1min, d0max
END MODULE hspf_numeric_constant_state

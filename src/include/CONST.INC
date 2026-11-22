!     These COMMON block allows for the storage of machine dependent
!     numeric constants.

COMMON/iconst/rprec, dprec
INTEGER(KIND=int32) :: rprec, dprec

COMMON/rconst/r0min, rp1min, r0max
REAL :: r0min, rp1min, r0max

COMMON/dconst/d0min, dp1min, d0max
REAL(KIND=REAL64) :: d0min, dp1min, d0max

SAVE/iconst/, /rconst/, /dconst/

!     RPREC  - the number of (decimal) digits of precision of a real number.
!     DPREC  - the number of (decimal) digits of precision of a double.
!     R0MIN  - the smallest (positive) representable real number.
!     RP1MIN - the minimum representable real number greater than (plus) 1.0.
!     R0MAX  - the largest representable real number.
!     D0MIN  - the smallest (positive) representable double.
!     DP1MIN - the minimum representable double greater than (plus) 1.0.
!     D0MAX  - the largest representable double.

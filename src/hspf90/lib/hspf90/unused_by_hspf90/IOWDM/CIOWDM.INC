!
!     time-series arrays, sizes, and pointers
INTEGER :: mxval
PARAMETER(mxval=3660)

COMMON/ciowdm/dates, ipt, iptn, ktrec, kterr, intfg, &
   tsstep, tunits, dtovwr, qflag, val, valq
INTEGER :: dates(6, 3), ipt, iptn, ktrec, kterr, intfg, &
           tsstep, tunits, dtovwr, qflag, valq(mxval)
REAL :: val(mxval)

!     MUTSIN module common

COMMON/scrtch/mutfl, npt, nmn, nlines, missfg, ncurv, messu, msgfl, &
   mutno, filval, duma, uunits, pivl, delt, nday, yr, mon, &
   day, hr, MIN, ivl, ivl1, ndays, pivlno, stfg, val, ptfp, mnfp, dummut

INTEGER :: mutfl, npt, nmn, nlines, missfg, ncurv, messu, msgfl, &
           mutno, duma(18), uunits, pivl, nday(12), yr, mon, day, hr, &
           MIN, ivl, ivl1, ndays, pivlno, stfg, ptfp(20), mnfp(20)

REAL :: filval, delt, val(20)

INTEGER :: dummut(17887)

EQUIVALENCE(asvec, mutfl), (mutinf, mutfl), (datim, yr)

INTEGER :: asvec(1), mutinf(5), datim(5)

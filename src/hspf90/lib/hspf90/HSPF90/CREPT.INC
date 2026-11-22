!     REPORT module common

!     + + + PARAMETERS + + +
INTEGER :: maxsrc, maxcon, maxtim, maxacc
PARAMETER(maxsrc=99)
PARAMETER(maxcon=50)
PARAMETER(maxtim=500)
PARAMETER(maxacc=10000)

COMMON/scrtch/title, reptfl, ncon, nsrc, formfg, cwid, pwid, plin, &
   pcode, pyrend, reptno, msgfl, messu, ndays, uunits, nday, &
   sdate, trnkwd, srched, srctrc, timhed, timtrc, sttrfg, &
   srcid, conid, trncod, sdig, decpla, delt, yr, mon, day, hr, &
   MIN, ivl, ivl1, pivlno, edayfg, emonfg, epyrfg, curtim, mtim, timlab, accum, ifp, dumrep
INTEGER :: title(15), reptfl, ncon, nsrc, formfg, cwid, pwid, plin, &
           pcode, pyrend, reptno, msgfl, messu, ndays, uunits, &
           nday(12), sdate(5), trnkwd(7), srched(5), srctrc, &
           timhed(5), timtrc, sttrfg, srcid(5, maxsrc), &
           conid(5, maxcon), trncod(maxcon), sdig(maxcon), &
           decpla(maxcon), yr, mon, day, hr, MIN, ivl, ivl1, pivlno, &
           edayfg, emonfg, epyrfg, curtim, mtim, timlab(3, maxtim), ifp(maxcon, maxsrc)
REAL :: delt, accum(maxacc)
INTEGER :: dumrep(575)

EQUIVALENCE(asvec, title(1)), (rptinf, reptfl), (datim, yr)
INTEGER :: asvec(1), rptinf(9), datim(5)

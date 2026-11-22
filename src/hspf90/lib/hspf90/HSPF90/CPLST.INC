!     PERLND module common
!            PSTEMP section
COMMON/scrtch/airtfg, snowfg, pwatfg, sedfg, pstfg, pwgfg, pqalfg, &
   mstlfg, pestfg, nitrfg, phosfg, tracfg, agfg, pflag, &
   bflag, pivl, bivl, pyrend, byrend, perpfg, perbfg, &
   uunits, iunits, ounits, punit, bunit, messu, msgfl, lsno, &
   lsid, delt, delt60, delt5, nday, ndays, dumw, hrfg, dayfg, &
   stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, hr, &
   MIN, ivl, ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, &
   spivl, spopno, spout, spnund, dumgen, dum1, airtmp, &
   airts, airtfp, dum2, sltvfg, ultvfg, lgtvfg, tsopfg, &
   asltm, bsltm, ultp1m, ultp2m, lgtp1m, lgtp2m, airtc, &
   sltmp, ultmp, lgtmp, airtcs, aslt, bslt, ultp1, ultp2, &
   lgtp1, lgtp2, airtcx, sltfp, ultfp, lgtfp, dumper
INTEGER :: airtfg, snowfg, pwatfg, sedfg, pstfg, pwgfg, pqalfg, &
           mstlfg, pestfg, nitrfg, phosfg, tracfg, agfg, pflag(12), &
           bflag(12), pivl, bivl, pyrend, byrend, perpfg, perbfg, &
           uunits, iunits, ounits, punit(2), bunit(2), messu, &
           msgfl, lsno, lsid(5), nday(12), ndays, dumw(2), hrfg, &
           dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, &
           hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, &
           spivl, spopno, spout, spnund, dumgen(13), airtfp, &
           sltvfg, ultvfg, lgtvfg, tsopfg, airtcx, sltfp, ultfp, lgtfp
REAL :: delt, delt60, delt5, airtmp, airts, asltm(12), &
        bsltm(12), ultp1m(12), ultp2m(12), lgtp1m(12), &
        lgtp2m(12), airtc, sltmp, ultmp, lgtmp, airtcs, aslt, bslt, ultp1, ultp2, lgtp1, lgtp2
INTEGER :: dum1(29), dum2(1212), dumper(16553)

EQUIVALENCE(asvec, airtfg), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (ptpm1, sltvfg), (ptst1, airtc), (ptst2, aslt), (ptstfp, airtcx)
INTEGER :: asvec(12), UNIT(7), timfg(6), datim(5), ptpm1(4), ptstfp(4)
REAL :: ptst1(4), ptst2(6)

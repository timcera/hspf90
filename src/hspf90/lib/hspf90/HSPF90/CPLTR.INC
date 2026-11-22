!     PERLND module common
!            TRACER section
COMMON/scrtch/airtfg, snowfg, pwatfg, sedfg, pstfg, pwgfg, pqalfg, &
   mstlfg, pestfg, nitrfg, phosfg, tracfg, agfg, pflag, &
   bflag, pivl, bivl, pyrend, byrend, perpfg, perbfg, &
   uunits, iunits, ounits, punit, bunit, messu, msgfl, lsno, &
   lsid, delt, delt60, delt5, nday, ndays, dumw, hrfg, dayfg, &
   stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, hr, &
   MIN, ivl, ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, &
   spivl, spopno, spout, spnund, dumgen, dum1, precfp, dum2, &
   snif, dum3, mst, frac, mstfp, fracfp, dum4, aggtfg, dum5, &
   trlif, litrsx, traffp, tracfp, tradfg, tracid, trafxm, &
   tracnm, trwcnt, strsu, utrsu, itrsu, ltrsu, atrsu, tottr, &
   strsfp, utrsfp, itrsfp, ltrsfp, atrsfp, trsufp, trcfx1, &
   trcfx2, potrs, trcfx3, trcfx4, tradep, tstrfp, sstrfp, &
   potrfp, traddx, tradwx, tradpx, dumper
INTEGER :: airtfg, snowfg, pwatfg, sedfg, pstfg, pwgfg, pqalfg, &
           mstlfg, pestfg, nitrfg, phosfg, tracfg, agfg, pflag(12), &
           bflag(12), pivl, bivl, pyrend, byrend, perpfg, perbfg, &
           uunits, iunits, ounits, punit(2), bunit(2), messu, &
           msgfl, lsno, lsid(5), nday(12), ndays, dumw(2), hrfg, &
           dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, &
           hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, &
           spivl, spopno, spout, spnund, dumgen(13), precfp, &
           mstfp(5), fracfp(8), aggtfg, litrsx(5), traffp(2), &
           tracfp(2), tradfg(4), trwcnt(1), strsfp, utrsfp, &
           itrsfp, ltrsfp, atrsfp, trsufp, tstrfp(5), sstrfp(3), &
           potrfp, traddx(2), tradwx(2), tradpx(2)
REAL :: delt, delt60, delt5, snif(5), mst(5), frac(8), &
        trlif(5, 5), tracid(5), trafxm(12, 2), tracnm(12, 2), &
        strsu, utrsu, itrsu, ltrsu, atrsu, tottr(5), &
        trcfx1(5, 5), trcfx2(3, 5), potrs, trcfx3(2, 5), trcfx4(2, 5), tradep(2)
INTEGER :: dum1(3), dum2(28), dum3(3484), dum4(505), dum5(3201), dumper(10448)

EQUIVALENCE(asvec, airtfg), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (prec, snif), (litrs, trlif(1, 1)), &
   (trst1, strsu), (trsu, tottr(1)), (tstrs, trcfx1(1, 1)), &
   (sstrs, trcfx2(1, 1)), (traddr, trcfx3(1, 1)), (tradwt, trcfx4(1, 1))
INTEGER :: asvec(12), UNIT(7), timfg(6), datim(5)
REAL :: prec, litrs(5), trst1(5), trsu, tstrs(5), sstrs(5), traddr(2), tradwt(2)

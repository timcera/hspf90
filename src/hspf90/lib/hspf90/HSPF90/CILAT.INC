!     from CILAT.INC
!     IMPLND module common
!            ATEMP section
COMMON/scrtch/airtfg, snowfg, iwatfg, sldfg, iwgfg, iqalfg, dumz, &
   pflag, bflag, dumy, pivl, bivl, pyrend, byrend, imppfg, &
   impbfg, uunits, iunits, ounits, punit, bunit, messu, &
   msgfl, lsno, lsid, delt, delt60, dumx, nday, ndays, dumw, &
   hrfg, dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, &
   mon, day, hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, &
   spafp, spaknd, spivl, spopno, spout, spnund, dumgen, &
   gatmp, preca, gatfp, precfp, lapse, eldat, airtmp, airts, airtfp, dumimp
INTEGER :: airtfg, snowfg, iwatfg, sldfg, iwgfg, iqalfg, dumz(7), &
           pflag(6), bflag(6), dumy(12), pivl, bivl, pyrend, &
           byrend, imppfg, impbfg, uunits, iunits, ounits, &
           punit(2), bunit(2), messu, msgfl, lsno, lsid(5), &
           dumx(1), nday(12), ndays, dumw(2), hrfg, dayfg, stfg, &
           edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, hr, MIN, ivl, &
           ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, spivl, &
           spopno, spout, spnund, dumgen(13), gatfp, precfp, airtfp
REAL :: delt, delt60, gatmp, preca, lapse(24), eldat, airtmp, airts
INTEGER :: dumimp(17856)

EQUIVALENCE(asvec, airtfg), (UNIT, uunits), (timfg, hrfg), (datim, yr)
INTEGER :: asvec(6), UNIT(7), timfg(6), datim(5)

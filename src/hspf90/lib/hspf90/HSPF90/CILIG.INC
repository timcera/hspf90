!     IMPLND module common
!            IWTGAS section
COMMON/scrtch/airtfg, snowfg, iwatfg, sldfg, iwgfg, iqalfg, dumz, &
   pflag, bflag, dumy, pivl, bivl, pyrend, byrend, imppfg, &
   impbfg, uunits, iunits, ounits, punit, bunit, messu, &
   msgfl, lsno, lsid, delt, delt60, dumx, nday, ndays, dumw, &
   hrfg, dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, &
   mon, day, hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, &
   spafp, spaknd, spivl, spopno, spout, spnund, dumgen, &
   dum1, airtmp, dum2, airtfp, dum3, sncf1, dum4, wyfp, dum5, &
   iwif, dum6, slifp, dum7, csnofg, dum8, iwcf1, dum9, sofp, &
   dum10, slitmp, slidox, slico2, slitfp, sldofp, slcofp, &
   wtfvfg, elevgc, awtfm, bwtfm, lifac, airtc, sotmp, sodox, &
   soco2, sotfp, sodofp, socdfp, awtf, bwtf, igcf1, sohtfp, sodomx, socdmx, dumimp
INTEGER :: airtfg, snowfg, iwatfg, sldfg, iwgfg, iqalfg, dumz(7), &
           pflag(6), bflag(6), dumy(12), pivl, bivl, pyrend, &
           byrend, imppfg, impbfg, uunits, iunits, ounits, &
           punit(2), bunit(2), messu, msgfl, lsno, lsid(5), &
           dumx(1), nday(12), ndays, dumw(2), hrfg, dayfg, stfg, &
           edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, hr, MIN, ivl, &
           ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, spivl, &
           spopno, spout, spnund, dumgen(13), airtfp, wyfp, slifp, &
           csnofg, sofp, slitfp, sldofp, slcofp, wtfvfg, sotfp, &
           sodofp, socdfp, sohtfp, sodomx, socdmx
REAL :: delt, delt60, airtmp, sncf1(5, 5), iwif(5), iwcf1(4, 5), &
        slitmp, slidox, slico2, elevgc, awtfm(12), bwtfm(12), &
        lifac(2), airtc, sotmp, sodox, soco2, awtf, bwtf, igcf1(3, 5)
INTEGER :: dum1(29), dum2, dum3(133), dum4(14), dum5(2), dum6, &
           dum7, dum8(51), dum9(13), dum10(49), dumimp(17477)

EQUIVALENCE(asvec, airtfg), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (wyield, sncf1(4, 1)), (surli, iwif(1)), &
   (suro, iwcf1(2, 1)), (igst1, sotmp), (igst1x, sotfp), &
   (soht, igcf1(1, 1)), (sodoxm, igcf1(2, 1)), (soco2m, igcf1(3, 1)), (igcf1x, sohtfp)
INTEGER :: asvec(6), UNIT(7), timfg(6), datim(5), igst1x(3), igcf1x(3)
REAL :: wyield, surli, suro, igst1(3), soht, sodoxm, soco2m

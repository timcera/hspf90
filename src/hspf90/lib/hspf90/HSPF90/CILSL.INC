!     IMPLND module common
!            SOLIDS section
COMMON/scrtch/airtfg, snowfg, iwatfg, sldfg, iwgfg, iqalfg, dumz, &
   pflag, bflag, dumy, pivl, bivl, pyrend, byrend, imppfg, &
   impbfg, uunits, iunits, ounits, punit, bunit, messu, &
   msgfl, lsno, lsid, delt, delt60, dumx, nday, ndays, dumw, &
   hrfg, dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, &
   mon, day, hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, &
   spafp, spaknd, spivl, spopno, spout, spnund, dumgen, &
   dum1, precfp, dum2, snif, dum3, snocov, dum4, snocfp, &
   dum5, rainf, dum6, rnffp, dum7, surs, dum8, ssfp, dum9, &
   iwcf1, dum10, sofp, dum11, sldif, slsdfp, vasdfg, vrsdfg, &
   sdopfg, accsdm, remsdm, keim, jeim, drydfg, slds, sldsfp, &
   accsdp, remsdp, sdcf1, sosdfp, dumimp
INTEGER :: airtfg, snowfg, iwatfg, sldfg, iwgfg, iqalfg, dumz(7), &
           pflag(6), bflag(6), dumy(12), pivl, bivl, pyrend, &
           byrend, imppfg, impbfg, uunits, iunits, ounits, &
           punit(2), bunit(2), messu, msgfl, lsno, lsid(5), &
           dumx(1), nday(12), ndays, dumw(2), hrfg, dayfg, stfg, &
           edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, hr, MIN, ivl, &
           ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, spivl, &
           spopno, spout, spnund, dumgen(13), precfp, snocfp, &
           rnffp, ssfp, sofp, slsdfp, vasdfg, vrsdfg, sdopfg, drydfg, sldsfp, sosdfp
REAL :: delt, delt60, snif(5), snocov, rainf, surs, iwcf1(4, 5), &
        sldif(5), accsdm(12), remsdm(12), keim, jeim, slds, accsdp, remsdp, sdcf1(5)
INTEGER :: dum1(3), dum2(28), dum3(92), dum4(29), dum5(40), &
           dum6(5), dum7(45), dum8(12), dum9, dum10(13), dum11(3), dumimp(17538)

EQUIVALENCE(asvec, airtfg), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (prec, snif), (suro, iwcf1(2, 1)), &
   (slsld, sldif(1)), (sldpm1, vasdfg), (sosld, sdcf1(1))
INTEGER :: asvec(6), UNIT(7), timfg(6), datim(5), sldpm1(3)
REAL :: prec, suro, slsld, sosld

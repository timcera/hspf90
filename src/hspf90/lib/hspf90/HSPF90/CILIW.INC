!     IMPLND module common
!            IWATER section
COMMON/scrtch/airtfg, snowfg, iwatfg, sldfg, iwgfg, iqalfg, dumz, &
   pflag, bflag, dumy, pivl, bivl, pyrend, byrend, imppfg, &
   impbfg, uunits, iunits, ounits, punit, bunit, messu, &
   msgfl, lsno, lsid, delt, delt60, dumx, nday, ndays, dumw, &
   hrfg, dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, &
   mon, day, hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, &
   spafp, spaknd, spivl, spopno, spout, spnund, dumgen, &
   dum1, precfp, dum2, airtmp, dum3, airtfp, snif, dum4, &
   icefg, dum5, packi, dum6, snocov, dum7, pifp, dum8, &
   snocfp, dum9, sncf1, dum10, rainf, dum11, wyfp, dum12, &
   rnffp, iwif, petinp, slifp, petifp, csnofg, rtopfg, &
   vrsfg, vnnfg, rtlifg, lsur, slsur, petmax, petmin, &
   retscm, nsurm, smsfg, fsmsfg, iwwcnt, rets, surs, iwst2, &
   iwst3, retsc, nsur, src, dec, impsfp, retsfp, ssfp, &
   petafp, iwcf1, iwcf2, reto, suri, supyfp, sofp, petfp, ievfp, surifp, dumimp
INTEGER :: airtfg, snowfg, iwatfg, sldfg, iwgfg, iqalfg, dumz(7), &
           pflag(6), bflag(6), dumy(12), pivl, bivl, pyrend, &
           byrend, imppfg, impbfg, uunits, iunits, ounits, &
           punit(2), bunit(2), messu, msgfl, lsno, lsid(5), &
           dumx(1), nday(12), ndays, dumw(2), hrfg, dayfg, stfg, &
           edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, hr, MIN, ivl, &
           ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, spivl, &
           spopno, spout, spnund, dumgen(13), precfp, airtfp, &
           icefg, pifp, snocfp, wyfp, rnffp, slifp, petifp, csnofg, &
           rtopfg, vrsfg, vnnfg, rtlifg, smsfg, fsmsfg, iwwcnt(1), &
           impsfp, retsfp, ssfp, petafp, supyfp, sofp, petfp, ievfp, surifp
REAL :: delt, delt60, airtmp, snif(5), packi, snocov, &
        sncf1(5, 5), rainf, iwif(5), petinp, lsur, slsur, petmax, &
        petmin, retscm(12), nsurm(12), rets, surs, iwst2, &
        iwst3(5), retsc, nsur, src, dec, iwcf1(4, 5), iwcf2(2, 5), reto, suri
INTEGER :: dum1(3), dum2(25), dum3, dum4(7), dum5(77), dum6(6), &
           dum7(22), dum8(6), dum9(5), dum10(10), dum11(3), dum12, dumimp(17584)

EQUIVALENCE(asvec, airtfg), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (prec, snif), (wyield, sncf1(4, 1)), &
   (surli, iwif(1)), (iwpm1, csnofg), (iwpm2, lsur), &
   (iwpm3, petmax), (iwst1, rets), (petadj, iwst2), &
   (imps, iwst3), (supy, iwcf1(1, 1)), (suro, iwcf1(2, 1)), &
   (pet, iwcf1(3, 1)), (impev, iwcf1(4, 1)), (watin, iwcf2(1, 1)), (watdif, iwcf2(2, 1))
INTEGER :: asvec(6), UNIT(7), timfg(6), datim(5), iwpm1(5)
REAL :: prec, wyield, surli, iwpm2(2), iwpm3(2), iwst1(2), &
        petadj, imps, supy, suro, pet, impev, watin, watdif

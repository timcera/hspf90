!     IMPLND module common
!            IQUAL section

!     + + + PARAMETERS + + +
INTEGER :: mxqual, mxqal2
PARAMETER(mxqual=10)
PARAMETER(mxqal2=20)

COMMON/scrtch/airtfg, snowfg, iwatfg, sldfg, iwgfg, iqalfg, dumz, &
   pflag, bflag, dumy, pivl, bivl, pyrend, byrend, imppfg, &
   impbfg, uunits, iunits, ounits, punit, bunit, messu, &
   msgfl, lsno, lsid, delt, delt60, dumx, nday, ndays, dumw, &
   hrfg, dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, &
   mon, day, hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, &
   spafp, spaknd, spivl, spopno, spout, spnund, dumgen, &
   dum1, precfp, dum2, snif, dum3, iwif, dum4, slifp, dum5, &
   iwcf1, dum6, sofp, dum7, sldif, slsdfp, dum8, sdcf1, &
   sosdfp, dum9, lifac, dum10, iqif, sliqsp, sliqox, sliqsx, &
   iqaffp, iqacfp, nqual, nqsd, nqof, iqadfg, qsdfg, qsdfp, &
   vpfwfg, qsofg, qsofp, vqofg, qualid, qtyid, iqafxm, &
   iqacnm, potfwm, acqopm, remqom, wsfac, sqo, potfw, acqop, &
   remqop, soqsp, sqofp, soqspx, iqcf1, iqcf2, soqoc, &
   soqual, soqc, iqcf3, iqcf4, iqadep, soqsfp, soqofp, &
   soqocx, soqfp, soqcfp, iqaddx, iqadwx, iqadpx, dumimp
INTEGER :: airtfg, snowfg, iwatfg, sldfg, iwgfg, iqalfg, dumz(7), &
           pflag(6), bflag(6), dumy(12), pivl, bivl, pyrend, &
           byrend, imppfg, impbfg, uunits, iunits, ounits, &
           punit(2), bunit(2), messu, msgfl, lsno, lsid(5), &
           dumx(1), nday(12), ndays, dumw(2), hrfg, dayfg, stfg, &
           edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, hr, MIN, ivl, &
           ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, spivl, &
           spopno, spout, spnund, dumgen(13), precfp, slifp, sofp, &
           slsdfp, sosdfp, sliqox(mxqual), sliqsx(mxqual), &
           iqaffp(mxqual), iqacfp(mxqual), nqual, nqsd, nqof, &
           iqadfg(mxqal2), qsdfg(mxqual), qsdfp(mxqual), &
           vpfwfg(mxqual), qsofg(mxqual), qsofp(mxqual), &
           vqofg(mxqual), qualid(3, mxqual), qtyid(1, mxqual), &
           sqofp(mxqual), soqspx(mxqual), soqsfp(mxqual), &
           soqofp(mxqual), soqocx(mxqual), soqfp(mxqual), &
           soqcfp(mxqual), iqaddx(mxqual), iqadwx(mxqual), iqadpx(mxqual)
REAL :: delt, delt60, snif(5), iwif(5), iwcf1(4, 5), sldif(5), &
        sdcf1(5), lifac(2), iqif(mxqual, 5), sliqsp(mxqual), &
        iqafxm(12, mxqual), iqacnm(12, mxqual), potfwm(12, mxqual), acqopm(12, mxqual), &
        remqom(12, mxqual), wsfac(mxqual), sqo(mxqual), &
        potfw(mxqual), acqop(mxqual), remqop(mxqual), &
        soqsp(mxqual), iqcf1(mxqual, 5), iqcf2(mxqual, 5), &
        soqoc(mxqual), soqual(mxqual), soqc(mxqual), &
        iqcf3(mxqual, 5), iqcf4(mxqual, 5), iqadep(mxqual)
INTEGER :: dum1(3), dum2(28), dum3(170), dum4, dum5(53), dum6(13), &
           dum7(3), dum8(34), dum9(32), dum10(27), dumimp(16254)

EQUIVALENCE(asvec, airtfg), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (prec, snif), (surli, iwif(1)), (suro, iwcf1(2, 1)), (slsld, sldif(1)), &
   (sosld, sdcf1(1)), (sliqo, iqif(1, 1)), (soqs, iqcf1(1, 1)), (soqo, iqcf2(1, 1)), &
   (iqaddr, iqcf3(1, 1)), (iqadwt, iqcf4(1, 1))
INTEGER :: asvec(6), UNIT(7), timfg(6), datim(5)
REAL :: prec, surli, suro, slsld, sosld, sliqo(mxqual), &
        soqs(mxqual), soqo(mxqual), iqaddr(mxqual), iqadwt(mxqual)

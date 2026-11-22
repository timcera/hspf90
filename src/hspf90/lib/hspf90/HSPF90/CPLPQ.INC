!     PERLND module common
!            PQUAL section

!     + + + PARAMETERS + + +
INTEGER :: mxqual, mxqal2
PARAMETER(mxqual=10)
PARAMETER(mxqal2=20)

COMMON/scrtch/airtfg, snowfg, pwatfg, sedfg, pstfg, pwgfg, pqalfg, &
   mstlfg, pestfg, nitrfg, phosfg, tracfg, agfg, pflag, &
   bflag, pivl, bivl, pyrend, byrend, perpfg, perbfg, &
   uunits, iunits, ounits, punit, bunit, messu, msgfl, lsno, &
   lsid, delt, delt60, delt5, nday, ndays, dumw, hrfg, dayfg, &
   stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, hr, &
   MIN, ivl, ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, &
   spivl, spopno, spout, spnund, dumgen, dum1, precfp, dum2, &
   snif, dum3, pwif, dum4, slifp, dum5, ilifp, dum6, alifp, &
   dum7, pwcf1, dum8, sofp, iofp, aofp, pofp, dum9, sdif, &
   slsdfp, dum10, sdcf1, dum11, wsdfp, csdfp, dum12, lifac, &
   dum13, pqif, sliqsp, iliqc, aliqc, sliqox, sliqsx, &
   iliqcx, aliqcx, pqaffp, pqacfp, nqual, nqsd, nqof, nqif, &
   nqgw, pqadfg, qsdfg, qsdfp, vpfwfg, vpfsfg, qsofg, qsofp, &
   vqofg, qifwfg, qifwfp, viqcfg, qagwfg, qagwfp, vaqcfg, &
   qualid, qtyid, pqafxm, pqacnm, potfwm, potfsm, acqopm, &
   remqom, wsfac, ioqcm, aoqcm, sqo, potfw, potfs, acqop, &
   remqop, ioqc, aoqc, soqsp, ioqce, aoqce, sqofp, soqspx, &
   ioqcfp, aoqcfp, pqcf1, pqcf2, soqs, pqcf3, soqoc, soqual
COMMON/scrtch/soqc, pqcf4, pqcf5, poqual, poqc, pqcf6, pqcf7, pqadep, &
   isqo, wsqsfp, scqsfp, soqsfp, soqofp, soqocx, soqfp, &
   soqcfp, ioqfp, aoqfp, poqfp, poqcfp, pqaddx, pqadwx, pqadpx, isqofp, dumper
INTEGER :: airtfg, snowfg, pwatfg, sedfg, pstfg, pwgfg, pqalfg, &
           mstlfg, pestfg, nitrfg, phosfg, tracfg, agfg, pflag(12), &
           bflag(12), pivl, bivl, pyrend, byrend, perpfg, perbfg, &
           uunits, iunits, ounits, punit(2), bunit(2), messu, &
           msgfl, lsno, lsid(5), nday(12), ndays, dumw(2), hrfg, &
           dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, &
           hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, &
           spivl, spopno, spout, spnund, dumgen(13), precfp, slifp, &
           ilifp, alifp, sofp, iofp, aofp, pofp, slsdfp, wsdfp, &
           csdfp, sliqox(mxqual), sliqsx(mxqual), &
           iliqcx(mxqual), aliqcx(mxqual), pqaffp(mxqual), &
           pqacfp(mxqual), nqual, nqsd, nqof, nqif, nqgw, &
           pqadfg(mxqal2), qsdfg(mxqual), qsdfp(mxqual), &
           vpfwfg(mxqual), vpfsfg(mxqual), qsofg(mxqual), &
           qsofp(mxqual), vqofg(mxqual), qifwfg(mxqual), &
           qifwfp(mxqual), viqcfg(mxqual), qagwfg(mxqual), &
           qagwfp(mxqual), vaqcfg(mxqual), qualid(3, mxqual), &
           qtyid(1, mxqual), sqofp(mxqual), soqspx(mxqual)
INTEGER :: ioqcfp(mxqual), aoqcfp(mxqual), wsqsfp(mxqual), &
           scqsfp(mxqual), soqsfp(mxqual), soqofp(mxqual), &
           soqocx(mxqual), soqfp(mxqual), soqcfp(mxqual), &
           ioqfp(mxqual), aoqfp(mxqual), poqfp(mxqual), &
           poqcfp(mxqual), pqaddx(mxqual), pqadwx(mxqual), pqadpx(mxqual), isqofp(mxqual)
REAL :: delt, delt60, delt5, snif(5), pwif(5, 5), pwcf1(6, 5), &
        sdif(5), sdcf1(2, 5), lifac(4), pqif(mxqual, 5), &
        sliqsp(mxqual), iliqc(mxqual), aliqc(mxqual), &
        pqafxm(12, mxqual), pqacnm(12, mxqual), potfwm(12, mxqual), potfsm(12, mxqual), &
        acqopm(12, mxqual), remqom(12, mxqual), wsfac(mxqual), &
        ioqcm(12, mxqual), aoqcm(12, mxqual), sqo(mxqual), &
        potfw(mxqual), potfs(mxqual), acqop(mxqual), &
        remqop(mxqual), ioqc(mxqual), aoqc(mxqual), &
        soqsp(mxqual), ioqce(mxqual), aoqce(mxqual), &
        pqcf1(mxqual, 5), pqcf2(mxqual, 5), soqs(mxqual), &
        pqcf3(mxqual, 5), soqoc(mxqual), soqual(mxqual), &
        soqc(mxqual), pqcf4(mxqual, 5), pqcf5(mxqual, 5), &
        poqual(mxqual), poqc(mxqual), pqcf6(mxqual, 5), &
        pqcf7(mxqual, 5), pqadep(mxqual), isqo(mxqual)
INTEGER :: dum1(3), dum2(28), dum3(170), dum4, dum5, dum6, &
           dum7(641), dum8(162), dum9(38), dum10(99), dum11(11), &
           dum12(165), dum13(82), dumper(14371)

EQUIVALENCE(asvec, airtfg), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (prec, snif), (surli, pwif(1, 1)), &
   (ifwli, pwif(3, 1)), (agwli, pwif(5, 1)), (suro, pwcf1(2, 1)), (ifwo, pwcf1(3, 1)), &
   (agwo, pwcf1(4, 1)), (pero, pwcf1(5, 1)), (slsed, sdif), &
   (wssd, sdcf1(1, 1)), (scrsd, sdcf1(2, 1)), &
   (sliqo, pqif(1, 1)), (washqs, pqcf1(1, 1)), &
   (scrqs, pqcf2(1, 1)), (soqo, pqcf3(1, 1)), &
   (ioqual, pqcf4(1, 1)), (aoqual, pqcf5(1, 1)), &
   (pqaddr, pqcf6(1, 1)), (pqadwt, pqcf7(1, 1))
INTEGER :: asvec(12), UNIT(7), timfg(6), datim(5)
REAL :: prec, surli, ifwli, agwli, suro, ifwo, agwo, pero, slsed, &
        wssd, scrsd, sliqo(mxqual), washqs(mxqual), &
        scrqs(mxqual), soqo(mxqual), ioqual(mxqual), &
        aoqual(mxqual), pqaddr(mxqual), pqadwt(mxqual)

!     PERLND module common
!            SEDMNT section
COMMON/scrtch/airtfg, snowfg, pwatfg, sedfg, pstfg, pwgfg, pqalfg, &
   mstlfg, pestfg, nitrfg, phosfg, tracfg, agfg, pflag, &
   bflag, pivl, bivl, pyrend, byrend, perpfg, perbfg, &
   uunits, iunits, ounits, punit, bunit, messu, msgfl, lsno, &
   lsid, delt, delt60, delt5, nday, ndays, dumw, hrfg, dayfg, &
   stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, hr, &
   MIN, ivl, ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, &
   spivl, spopno, spout, spnund, dumgen, dum1, preca, dum2, &
   precfp, dum3, snocov, dum4, snocfp, dum5, rainf, dum6, &
   rnffp, dum7, csnofg, dum8, ncanpy, dum9, surs, dum10, &
   ssfp, dum11, pwcf1, dum12, sofp, dum13, sdif, slsdfp, &
   covmfp, crvfg, vsivfg, sdopfg, smpf, krer, jrer, affix, &
   kser, jser, kger, jger, coverm, nvsim, drydfg, dets, &
   stcap, cover, detsfp, stcfp, covrfp, sdcf1, sosed, sdcf3, &
   wsdfp, csdfp, sosdfp, detfp, nvsifp, dumper
INTEGER :: airtfg, snowfg, pwatfg, sedfg, pstfg, pwgfg, pqalfg, &
           mstlfg, pestfg, nitrfg, phosfg, tracfg, agfg, pflag(12), &
           bflag(12), pivl, bivl, pyrend, byrend, perpfg, perbfg, &
           uunits, iunits, ounits, punit(2), bunit(2), messu, &
           msgfl, lsno, lsid(5), nday(12), ndays, dumw(2), hrfg, &
           dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, &
           hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, &
           spivl, spopno, spout, spnund, dumgen(13), precfp, &
           snocfp, rnffp, csnofg, ncanpy, ssfp, sofp, slsdfp, &
           covmfp(5), crvfg, vsivfg, sdopfg, drydfg, detsfp, stcfp, &
           covrfp, wsdfp, csdfp, sosdfp, detfp, nvsifp
REAL :: delt, delt60, delt5, preca, snocov, rainf, surs, &
        pwcf1(6, 5), sdif(5), smpf, krer, jrer, affix, kser, jser, &
        kger, jger, coverm(12, 5), nvsim(12), dets, stcap, &
        cover(5), sdcf1(2, 5), sosed, sdcf3(2, 5)
INTEGER :: dum1, dum2, dum3(125), dum4(29), dum5(40), dum6(5), &
           dum7(48), dum8(12), dum9(557), dum10(40), dum11(11), &
           dum12(162), dum13(41), dumper(16644)

EQUIVALENCE(asvec, airtfg), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (suro, pwcf1(2, 1)), (slsed, sdif), &
   (sedpm1, crvfg), (wssd, sdcf1(1, 1)), (scrsd, sdcf1(2, 1)), (det, sdcf3(1, 1)), &
   (nvsi, sdcf3(2, 1))
INTEGER :: asvec(12), UNIT(7), timfg(6), datim(5), sedpm1(3)
REAL :: suro, slsed, wssd, scrsd, det, nvsi

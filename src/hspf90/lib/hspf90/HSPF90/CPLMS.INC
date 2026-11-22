!     PERLND module common
!            MSTLAY section
COMMON/scrtch/airtfg, snowfg, pwatfg, sedfg, pstfg, pwgfg, pqalfg, &
   mstlfg, pestfg, nitrfg, phosfg, tracfg, agfg, pflag, &
   bflag, pivl, bivl, pyrend, byrend, perpfg, perbfg, &
   uunits, iunits, ounits, punit, bunit, messu, msgfl, lsno, &
   lsid, delt, delt60, delt5, nday, ndays, dumw, hrfg, dayfg, &
   stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, hr, &
   MIN, ivl, ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, &
   spivl, spopno, spout, spnund, dumgen, dum1, vuzfg, dum2, &
   lzsn, dum3, uzsnm, dum4, surs, uzs, ifws, lzs, agws, dum5, &
   uzsn, dum6, surss, dum7, ssfp, uzsfp, isfp, lzsfp, agwsfp, &
   dum8, pwcf1, dum9, pwcf5, dum10, suri, dum11, sofp, iofp, &
   aofp, dum12, igifp, dum13, iifp, uzifp, inffp, pcfp, &
   dum14, aifp, surifp, irdmfp, dum15, cfinma, slmpf, ulpf, &
   llpf, mst, frac, mstfp, fracfp, dumper
INTEGER :: airtfg, snowfg, pwatfg, sedfg, pstfg, pwgfg, pqalfg, &
           mstlfg, pestfg, nitrfg, phosfg, tracfg, agfg, pflag(12), &
           bflag(12), pivl, bivl, pyrend, byrend, perpfg, perbfg, &
           uunits, iunits, ounits, punit(2), bunit(2), messu, &
           msgfl, lsno, lsid(5), nday(12), ndays, dumw(2), hrfg, &
           dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, &
           hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, &
           spivl, spopno, spout, spnund, dumgen(13), vuzfg, ssfp, &
           uzsfp, isfp, lzsfp, agwsfp, sofp, iofp, aofp, igifp, iifp, &
           uzifp, inffp, pcfp, aifp, surifp, irdmfp, mstfp(5), fracfp(8)
REAL :: delt, delt60, delt5, lzsn, uzsnm(12), surs, uzs, ifws, &
        lzs, agws, uzsn, surss, pwcf1(6, 5), pwcf5(6, 5), suri, &
        cfinma, slmpf, ulpf, llpf, mst(5), frac(8)
INTEGER :: dum1(259), dum2(167), dum3(91), dum4(295), dum5(15), &
           dum6(4), dum7(15), dum8(7), dum9(60), dum10(15), &
           dum11(56), dum12, dum13(19), dum14, dum15(2414), dumper(14341)

EQUIVALENCE(asvec, airtfg), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (suro, pwcf1(2, 1)), (ifwo, pwcf1(3, 1)), &
   (agwo, pwcf1(4, 1)), (igwi, pwcf1(6, 1)), (ifwi, pwcf5(1, 1)), (uzi, pwcf5(2, 1)), &
   (infil, pwcf5(3, 1)), (perc, pwcf5(4, 1)), (agwi, pwcf5(6, 1)), (mstpm, slmpf)
INTEGER :: asvec(12), UNIT(7), timfg(6), datim(5)
REAL :: suro, ifwo, agwo, igwi, ifwi, uzi, infil, perc, agwi, mstpm(3)

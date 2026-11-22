!     PERLND module common
!            PWTGAS section
COMMON/scrtch/airtfg, snowfg, pwatfg, sedfg, pstfg, pwgfg, pqalfg, &
   mstlfg, pestfg, nitrfg, phosfg, tracfg, agfg, pflag, &
   bflag, pivl, bivl, pyrend, byrend, perpfg, perbfg, &
   uunits, iunits, ounits, punit, bunit, messu, msgfl, lsno, &
   lsid, delt, delt60, delt5, nday, ndays, dumw, hrfg, dayfg, &
   stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, hr, &
   MIN, ivl, ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, &
   spivl, spopno, spout, spnund, dumgen, dum1, sncf1, dum2, &
   wyfp, dum3, pwif, dum4, slifp, dum5, ilifp, dum6, alifp, &
   dum7, csnofg, dum8, pwcf1, dum9, sofp, iofp, aofp, dum10, &
   sltmp, ultmp, lgtmp, dum11, sltfp, ultfp, lgtfp, slitmp, &
   ilitmp, alitmp, slidox, ilidox, alidox, slico2, ilico2, &
   alico2, slitfp, ilitfp, alitfp, sldofp, ildofp, aldofp, &
   slcofp, ilcofp, alcofp, idvfg, icvfg, gdvfg, gcvfg, &
   elevgc, idoxpm, ico2pm, adoxpm, aco2pm, lifac, sotmp, &
   iotmp, aotmp, sodox, soco2, iodox, ioco2, aodox, aoco2, &
   idoxp, ico2p, adoxp, aco2p, sotfp, iotfp, aotfp, sodofp, &
   socdfp, iodofp, iocdfp, aodofp, aocdfp, pgcf1, poht, &
   pgcf2, podoxm, poco2m, sohtfp, iohtfp, aohtfp, pohtfp
COMMON/scrtch/sodomx, socdmx, iodomx, iocdmx, aodomx, aocdmx, podomx, pocdmx, dumper
INTEGER :: airtfg, snowfg, pwatfg, sedfg, pstfg, pwgfg, pqalfg, &
           mstlfg, pestfg, nitrfg, phosfg, tracfg, agfg, pflag(12), &
           bflag(12), pivl, bivl, pyrend, byrend, perpfg, perbfg, &
           uunits, iunits, ounits, punit(2), bunit(2), messu, &
           msgfl, lsno, lsid(5), nday(12), ndays, dumw(2), hrfg, &
           dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, &
           hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, &
           spivl, spopno, spout, spnund, dumgen(13), wyfp, slifp, &
           ilifp, alifp, csnofg, sofp, iofp, aofp, sltfp, ultfp, &
           lgtfp, slitfp, ilitfp, alitfp, sldofp, ildofp, aldofp, &
           slcofp, ilcofp, alcofp, idvfg, icvfg, gdvfg, gcvfg, &
           sotfp, iotfp, aotfp, sodofp, socdfp, iodofp, iocdfp, &
           aodofp, aocdfp, sohtfp, iohtfp, aohtfp, pohtfp, sodomx, &
           socdmx, iodomx, iocdmx, aodomx, aocdmx, podomx, pocdmx
REAL :: delt, delt60, delt5, sncf1(5, 5), pwif(5, 5), pwcf1(6, 5), &
        sltmp, ultmp, lgtmp, slitmp, ilitmp, alitmp, slidox, &
        ilidox, alidox, slico2, ilico2, alico2, elevgc, &
        idoxpm(12), ico2pm(12), adoxpm(12), aco2pm(12), &
        lifac(4), sotmp, iotmp, aotmp, sodox, soco2, iodox, &
        ioco2, aodox, aoco2, idoxp, ico2p, adoxp, aco2p, &
        pgcf1(3, 5), poht, pgcf2(6, 5), podoxm, poco2m
INTEGER :: dum1(165), dum2(14), dum3(2), dum4, dum5, dum6, &
           dum7(17), dum8(623), dum9(162), dum10(247), dum11(8), dumper(16396)

EQUIVALENCE(asvec, airtfg), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (wyield, sncf1(4, 1)), (surli, pwif(1, 1)), &
   (ifwli, pwif(3, 1)), (agwli, pwif(5, 1)), (suro, pwcf1(2, 1)), (ifwo, pwcf1(3, 1)), &
   (agwo, pwcf1(4, 1)), (pgpm1, idvfg), (pgst1, sotmp), &
   (pgst2, sodox), (pgst1x, sotfp), (pgst2x, sodofp), &
   (soht, pgcf1(1, 1)), (ioht, pgcf1(2, 1)), (aoht, pgcf1(3, 1)), (sodoxm, pgcf2(1, 1)), &
   (soco2m, pgcf2(2, 1)), (iodoxm, pgcf2(3, 1)), &
   (ioco2m, pgcf2(4, 1)), (aodoxm, pgcf2(5, 1))
EQUIVALENCE(aoco2m, pgcf2(6, 1)), (pgcf1x, sohtfp), (pgcf2x, sodomx)
INTEGER :: asvec(12), UNIT(7), timfg(6), datim(5), pgpm1(4), &
           pgst1x(3), pgst2x(6), pgcf1x(3), pgcf2x(6)
REAL :: wyield, surli, ifwli, agwli, suro, ifwo, agwo, pgst1(3), &
        pgst2(6), soht, ioht, aoht, sodoxm, soco2m, iodoxm, ioco2m, aodoxm, aoco2m

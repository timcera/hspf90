!     RCHRES module common
!            PHCARB section

!     + + + PARAMETERS + + +
INCLUDE 'PMXEXI.INC'
INTEGER :: mxcons
PARAMETER(mxcons=10)

COMMON/scrtch/hydrfg, adfg, consfg, htfg, sedfg, gqfg, oxfg, nutfg, &
   plkfg, phfg, acidfg, dumz, pflag, bflag, dumy, pivl, bivl, &
   pyrend, byrend, rchpfg, rchbfg, uunits, iunits, ounits, &
   punit, bunit, messu, msgfl, rchno, rchid, delt, delt60, &
   delts, nday, ndays, lkfg, nexits, hrfg, dayfg, stfg, &
   edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, hr, MIN, ivl, &
   ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, spivl, &
   spopno, spout, spnund, dumgen, dum1, vol, vols, dum2, &
   volfp, dum3, srovol, erovol, sovol, eovol, dum4, ncons, &
   dum5, con, dum6, cnfp, dum7, cfpres, dum8, tw, dum9, twfp, &
   dum10, benrfg, dum11, scrfac, depcor, avdepe, dum12, dox, &
   dum13, dofp, dum14, korea, dum15, anaer, dum16, decco2, &
   dum17, decfg, dum18, pyco2, zoco2, baco2, dum19, phif, &
   phifx, rcphfp, phcnt, alkcon, cfcinv, brco2, phecnt, tic, &
   co2, ph, phstx, satco2, satcfp, phcf1, phcf1x, phcf2, phcf2x, phcf3, phcf3x, dumrch
INTEGER :: hydrfg, adfg, consfg, htfg, sedfg, gqfg, oxfg, nutfg, &
           plkfg, phfg, acidfg, dumz(2), pflag(11), bflag(11), &
           dumy(1), pivl, bivl, pyrend, byrend, rchpfg, rchbfg, &
           uunits, iunits, ounits, punit(2), bunit(2), messu, &
           msgfl, rchno, rchid(5), nday(12), ndays, lkfg, nexits, &
           hrfg, dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, &
           mon, day, hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, &
           spafp, spaknd, spivl, spopno, spout, spnund, dumgen(13), &
           volfp, ncons, cnfp(mxcons), twfp, benrfg, dofp, decfg, &
           phifx(2), rcphfp(2), phcnt, alkcon, phecnt(2), &
           phstx(3), satcfp, phcf1x(2), phcf2x(mxexit, 2), phcf3x(7)
REAL :: delt, delt60, delts, srovol, erovol, sovol(mxexit), &
        eovol(mxexit), cfpres, tw, scrfac, depcor, avdepe, dox, &
        korea, anaer, decco2, pyco2, zoco2, baco2, phif(2, 5), &
        cfcinv, brco2(2), tic, co2, ph, satco2, phcf1(2, 5), phcf2(mxexit, 2, 5), phcf3(7, 5)
REAL(KIND=REAL64) :: vol, vols, con(mxcons)
INTEGER :: dum1(3765), dum2(823), dum3(8691), dum4(90), &
           dum5(370), dum6(100), dum7(553), dum8(230), dum9, &
           dum10(4800), dum11(4), dum12(34), dum13(12), &
           dum14(14), dum15(357), dum16(707), dum17(258), &
           dum18(796), dum19(107), dumrch(31970)

EQUIVALENCE(asvec, hydrfg), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (oxst, dox), (oxstx, dofp), (itic, phif(1, 1)), (ico2, phif(2, 1)), &
   (iicfp, phifx(1)), (icdfp, phifx(2)), (phpm1, phcnt), &
   (phpm2, cfcinv), (phst, tic), (icfp, phstx(1)), (cdfp, phstx(2)), (phfp, phstx(3)), &
   (rotic, phcf1(1, 1)), (roco2, phcf1(2, 1)), &
   (roicfp, phcf1x(1)), (rocdfp, phcf1x(2)), &
   (otic, phcf2(1, 1, 1)), (oco2, phcf2(1, 2, 1)), &
   (oicfp, phcf2x(1, 1)), (ocdfp, phcf2x(1, 2))
EQUIVALENCE(bodco2, phcf3(1, 1)), (phyco2, phcf3(2, 1)), &
   (zooco2, phcf3(3, 1)), (balco2, phcf3(4, 1)), &
   (benco2, phcf3(5, 1)), (invco2, phcf3(6, 1)), (totco2, phcf3(7, 1))
INTEGER :: asvec(11), UNIT(7), timfg(6), datim(5), oxstx(2), &
           iicfp, icdfp, phpm1(2), icfp, cdfp, phfp, roicfp, rocdfp, oicfp(mxexit), ocdfp(mxexit)
REAL :: oxst(2), itic, ico2, phpm2(3), phst(3), rotic, roco2, &
        otic(mxexit), oco2(mxexit), bodco2, phyco2, zooco2, balco2, benco2, invco2, totco2

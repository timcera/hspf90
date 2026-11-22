!     RCHRES module common
!            OXRX section

!     + + + PARAMETERS + + +
INCLUDE 'PMXEXI.INC'

COMMON/scrtch/hydrfg, adfg, consfg, htfg, sedfg, gqfg, oxfg, nutfg, &
   plkfg, phfg, acidfg, dumz, pflag, bflag, dumy, pivl, bivl, &
   pyrend, byrend, rchpfg, rchbfg, uunits, iunits, ounits, &
   punit, bunit, messu, msgfl, rchno, rchid, delt, delt60, &
   delts, nday, ndays, lkfg, nexits, hrfg, dayfg, stfg, &
   edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, hr, MIN, ivl, &
   ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, spivl, &
   spopno, spout, spnund, dumgen, dum1, prec, dum2, precfp, &
   DUM3, DELTH, DUM4, LEN, STCOR, DUM5, VOL, VOLS, DUM6, &
   SAREA, DUM7, VOLFP, DUM8, SAFP, DUM9, SROVOL, EROVOL, &
   SOVOL, EOVOL, DUM10, GATMP, WIND, DUM11, GATFP, WDFP, &
   DUM12, ELEV, DUM13, CFPRES, DUM14, TW, DUM15, TWFP, DUM16, &
   GQALFG, DUM17, BENRFG, DUM18, SCRFAC, DEPCOR, AVDEPE, &
   AVVELE, OXIF, OXIFX, RCOXFP, REAMFG, DOPFG, KBOD20, &
   TCBOD, KODSET, SUPSAT, CFOREA, REAKT, BENOD, TCBEN, &
   EXPOD, BRBOD, EXPREL, TCGINV, REAK, EXPRED, EXPREV, &
   OXWCNT, DOX, BOD, OXST2, SATDO, DOFP, BODFP, SATFP, OXCF1, &
   OXCF1X, KOREA, BODOX, OXCF2, OXCF2X, OXCF3, OXCF4, &
   OXCF3X, OXCF4X, DUMRCH
INTEGER :: hydrfg, adfg, consfg, htfg, sedfg, gqfg, oxfg, nutfg, &
           plkfg, phfg, acidfg, dumz(2), pflag(11), bflag(11), &
           dumy(1), pivl, bivl, pyrend, byrend, rchpfg, rchbfg, &
           uunits, iunits, ounits, punit(2), bunit(2), messu, &
           msgfl, rchno, rchid(5), nday(12), ndays, lkfg, nexits, &
           hrfg, dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, &
           mon, day, hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, &
           spafp, spaknd, spivl, spopno, spout, spnund, dumgen(13), &
           precfp, volfp, safp, gatfp, wdfp, twfp, gqalfg(7), &
           benrfg, oxifx(2), rcoxfp(2), reamfg, dopfg, oxwcnt, &
           dofp, bodfp, satfp, oxcf1x(2), oxcf2x(mxexit, 2), oxcf3x(9), oxcf4x(8)
REAL DELT, DELT60, DELTS, PREC, DELTH, LEN, STCOR, SAREA, &
   SROVOL, EROVOL, SOVOL(MXEXIT), EOVOL(MXEXIT), GATMP, &
   WIND, ELEV, CFPRES, TW, SCRFAC, DEPCOR, AVDEPE, AVVELE, &
   oxif(2, 5), kbod20, tcbod, kodset, supsat, cforea, reakt, &
   benod, tcben, expod, brbod(2), exprel, tcginv, reak, &
   expred, exprev, dox, bod, oxst2(2, 5), satdo, oxcf1(2, 5), &
   korea, bodox, oxcf2(mxexit, 2, 5), oxcf3(9, 5), oxcf4(8, 5)
REAL(KIND=REAL64) :: vol, vols
INTEGER :: dum1(505), dum2(207), dum3(2030), dum4(1004), &
           dum5(14), dum6(715), dum7(107), dum8(605), dum9(8085), &
           dum10(1099), dum11(6), dum12(5), dum13(29), &
           dum14(230), dum15, dum16(809), dum17(3984), dum18(4), dumrch(34181)

EQUIVALENCE(asvec, hydrfg), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (idox, oxif(1, 1)), (ibod, oxif(2, 1)), &
   (idofp, oxifx(1)), (iodfp, oxifx(2)), (oxpm1, reamfg), &
   (oxpm2, kbod20), (oxpm3, benod), (oxpm4, tcginv), &
   (oxst, dox), (rdox, oxst2(1, 1)), (rbod, oxst2(2, 1)), &
   (oxstx, dofp), (rodox, oxcf1(1, 1)), (robod, oxcf1(2, 1)), (rodofp, oxcf1x(1)), &
   (roodfp, oxcf1x(2)), (odox, oxcf2(1, 1, 1)), &
   (obod, oxcf2(1, 2, 1)), (odofp, oxcf2x(1, 1)), &
   (oodfp, oxcf2x(1, 2)), (readox, oxcf3(1, 1))
EQUIVALENCE(boddox, oxcf3(2, 1)), (bendox, oxcf3(3, 1)), &
   (nitdox, oxcf3(4, 1)), (phydox, oxcf3(5, 1)), &
   (zoodox, oxcf3(6, 1)), (baldox, oxcf3(7, 1)), &
   (totdox, oxcf3(8, 1)), (prcdox, oxcf3(9, 1)), &
   (decbod, oxcf4(1, 1)), (bnrbod, oxcf4(2, 1)), &
   (snkbod, oxcf4(3, 1)), (denbod, oxcf4(4, 1)), &
   (phybod, oxcf4(5, 1)), (zoobod, oxcf4(6, 1)), &
   (balbod, oxcf4(7, 1)), (totbod, oxcf4(8, 1))
INTEGER :: asvec(11), UNIT(7), timfg(6), datim(5), idofp, iodfp, &
           oxpm1, oxstx(2), rodofp, roodfp, odofp(mxexit), oodfp(mxexit)
REAL :: idox, ibod, oxpm2(4), oxpm3(6), oxpm4(4), oxst(2), rdox, &
        rbod, rodox, robod, odox(mxexit), obod(mxexit), readox, &
        boddox, bendox, nitdox, phydox, zoodox, baldox, totdox, &
        prcdox, decbod, bnrbod, snkbod, denbod, phybod, zoobod, balbod, totbod

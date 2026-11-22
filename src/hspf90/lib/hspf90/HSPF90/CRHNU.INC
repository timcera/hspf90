!     RCHRES module common
!            NUTRX section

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
   DUM3, STCOR, DUM4, VOL, VOLS, DUM5, SAREA, DUM6, VOLFP, &
   DUM7, SAFP, DUM8, SROVOL, EROVOL, SOVOL, EOVOL, DUM9, &
   WIND, DUM10, WDFP, DUM11, TW, DUM12, TWFP, DUM13, RSED, &
   SSED, DUM14, SSEDFP, DUM15, SDCF1, SDCF2, DUM16, SDCF3, &
   DUM17, PHVAL, DUM18, PHVFP, DUM19, PHFLAG, DUM20, PHVALM, &
   DUM21, BENRFG, DUM22, SCRFAC, DEPCOR, AVDEPE, DUM23, DOX, &
   BOD, DUM24, KOREA, BODOX, DUM25, OXCF3, OXCF4, DUM26, &
   NUIF1, NUIF2, TNUIF, NUIF1X, RCDNUX, NUIF2X, RCSNUX, &
   TNUIFX, NUAFFP, NUACFP, NUADFG, TAMFG, NO2FG, PO4FG, &
   AMVFG, DENFG, ADNHFG, ADPOFG, NUAFXM, NUACNM, CVBN, CVBO, &
   CVBP, CVBPC, CVBPN, BPCNTC, CVOC, CVON, CVOP, BRTAM
COMMON/SCRTCH/BRPO4, ANAER, BNH4, BPO4, KTAM20, KNO220, TCNIT, KNO320, &
   TCDEN, DENOXT, EXPNVG, EXPNVL, ADNHPM, ADPOPM, NUECNT, &
   NUWCNT, NO3, TAM, NO2, PO4, NH4, NH3, SNH4, SPO4, RNO3, &
   RTAM, RNO2, RPO4, RNH4, RNH3, RSNH4, RSPO4, NUST, DNUSTX, &
   SNH4X, SPO4X, DNUS2X, RSNH4X, RSPO4X, NUSTX, NUCF1, &
   NUCF2, TNUCF1, NUCF3, NUCF4, NUCF5, NUCF6, NUCF7, NUCF8, &
   NUCF9, NUCF10, TNUCF2, DECCO2, NUCF11, NUCF12, NUADEP, &
   NUCF1X, NUCF2X, TNUC1X, NUCF3X, NUCF4X, NUCF5X, NUCF6X, &
   NUCF7X, NUCF8X, NUCF9X, NUC10X, TNUC2X, NUADDX, NUADWX, &
   NUADPX, DUM27, PH, DUMRCH
INTEGER :: hydrfg, adfg, consfg, htfg, sedfg, gqfg, oxfg, nutfg, &
           plkfg, phfg, acidfg, dumz(2), pflag(11), bflag(11), &
           dumy(1), pivl, bivl, pyrend, byrend, rchpfg, rchbfg, &
           uunits, iunits, ounits, punit(2), bunit(2), messu, &
           msgfl, rchno, rchid(5), nday(12), ndays, lkfg, nexits, &
           hrfg, dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, &
           mon, day, hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, &
           spafp, spaknd, spivl, spopno, spout, spnund, dumgen(13), &
           precfp, volfp, safp, wdfp, twfp, ssedfp(4), phvfp, &
           phflag, benrfg, nuif1x(4), rcdnux(4), nuif2x(3, 2), &
           rcsnux(4, 2), tnuifx(4), nuaffp(3), nuacfp(3), &
           nuadfg(6), tamfg, no2fg, po4fg, amvfg, denfg, adnhfg, &
           adpofg, nuecnt(4), nuwcnt(1), dnustx(6), snh4x(3), &
           spo4x(3), dnus2x(6), rsnh4x(12), rspo4x(12), nustx(4), &
           nucf1x(4), nucf2x(4, 2), tnuc1x(4), nucf3x(4, 2), &
           nucf4x(7), nucf5x(8), nucf6x(1), nucf7x(6), &
           nucf8x(4, 2), nucf9x(mxexit, 4), nuc10x(mxexit, 4, 2), &
           tnuc2x(mxexit, 4), nuaddx(3), nuadwx(3), nuadpx(3)
REAL :: delt, delt60, delts, prec, stcor, sarea, srovol, erovol, &
        sovol(mxexit), eovol(mxexit), wind, tw, rsed(10), &
        ssed(4), sdcf1(4, 5), sdcf2(4, 5), sdcf3(mxexit, 4, 5), &
        phval, phvalm(12), scrfac, depcor, avdepe, dox, bod, &
        korea, bodox, oxcf3(9, 5), oxcf4(8, 5), nuif1(4, 5), &
        nuif2(4, 2, 5), tnuif(4), nuafxm(12, 3), nuacnm(12, 3), &
        cvbn, cvbo, cvbp, cvbpc, cvbpn, bpcntc, cvoc, cvon, cvop, &
        brtam(2), brpo4(2), anaer, bnh4(3), bpo4(3), ktam20, &
        kno220, tcnit, kno320, tcden, denoxt, expnvg, expnvl, &
        adnhpm(3), adpopm(3), no3, tam, no2, po4, nh4, nh3, &
        snh4(3), spo4(3), rno3, rtam, rno2, rpo4, rnh4, rnh3, &
        rsnh4(12), rspo4(12), nust(4, 5), nucf1(4, 5), &
        nucf2(4, 2, 5), tnucf1(4), nucf3(4, 2, 5), nucf4(7, 5), &
        nucf5(8, 5), nucf6(1, 5), nucf7(6, 5), nucf8(4, 2, 5), &
        nucf9(mxexit, 4, 5), nucf10(mxexit, 4, 2, 5), &
        tnucf2(mxexit, 4), decco2, nucf11(3, 5), nucf12(3, 5), nuadep(3), ph
REAL(KIND=REAL64) :: vol, vols
INTEGER DUM1(505), DUM2(207), DUM3(3036), DUM4(14), DUM5(715), &
   DUM6(107), DUM7(605), DUM8(8085), DUM9(1100), &
   DUM10(7), DUM11(266), DUM12, DUM13(181), DUM14(14), &
   DUM15(4), DUM16(8), DUM17(202), DUM18(78), DUM19(24), &
   DUM20(395), DUM21(3721), DUM22(4), DUM23(34), &
   DUM24(26), DUM25(60), DUM26(17), DUM27(1012), &
   dumrch(32089)

EQUIVALENCE(asvec, hydrfg), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (depscr, sdcf1(1, 1)), (rosed, sdcf2(1, 1)), &
   (osed, sdcf3(1, 1, 1)), (oxst, dox), (readox, oxcf3(1, 1)), (boddox, oxcf3(2, 1)), &
   (bendox, oxcf3(3, 1)), (nitdox, oxcf3(4, 1)), &
   (phydox, oxcf3(5, 1)), (zoodox, oxcf3(6, 1)), &
   (baldox, oxcf3(7, 1)), (totdox, oxcf3(8, 1)), &
   (decbod, oxcf4(1, 1)), (bnrbod, oxcf4(2, 1)), &
   (snkbod, oxcf4(3, 1)), (denbod, oxcf4(4, 1)), &
   (phybod, oxcf4(5, 1)), (zoobod, oxcf4(6, 1))
EQUIVALENCE(balbod, oxcf4(7, 1)), (totbod, oxcf4(8, 1)), &
   (ino3, nuif1(1, 1)), (itam, nuif1(2, 1)), (ino2, nuif1(3, 1)), (ipo4, nuif1(4, 1)), &
   (isnh4, nuif2(1, 1, 1)), (ispo4, nuif2(1, 2, 1)), &
   (ino3fp, nuif1x(1)), (itamfp, nuif1x(2)), &
   (ino2fp, nuif1x(3)), (ipo4fp, nuif1x(4)), &
   (isnhfp, nuif2x(1, 1)), (ispofp, nuif2x(1, 2)), &
   (nupm1, tamfg), (nupm2, brtam(1)), (nupm3, bnh4(1)), &
   (nupm4, ktam20), (nupm5, expnvg), (nuadpm, adnhpm(1)), &
   (dnust, no3), (dnust2, rno3), (rrno3, nust(1, 1))
EQUIVALENCE(rrtam, nust(2, 1)), (rrno2, nust(3, 1)), &
   (rrpo4, nust(4, 1)), (rono3, nucf1(1, 1)), &
   (rotam, nucf1(2, 1)), (rono2, nucf1(3, 1)), &
   (ropo4, nucf1(4, 1)), (rosnh4, nucf2(1, 1, 1)), &
   (rospo4, nucf2(1, 2, 1)), (dsnh4, nucf3(1, 1, 1)), &
   (dspo4, nucf3(1, 2, 1)), (nitno3, nucf4(1, 1)), &
   (denno3, nucf4(2, 1)), (bodno3, nucf4(3, 1)), &
   (phyno3, nucf4(4, 1)), (zoono3, nucf4(5, 1)), &
   (balno3, nucf4(6, 1)), (totno3, nucf4(7, 1)), &
   (nittam, nucf5(1, 1)), (volnh3, nucf5(2, 1))
EQUIVALENCE(bnrtam, nucf5(3, 1)), (bodtam, nucf5(4, 1)), &
   (phytam, nucf5(5, 1)), (zootam, nucf5(6, 1)), &
   (baltam, nucf5(7, 1)), (tottam, nucf5(8, 1)), &
   (nitno2, nucf6(1, 1)), (bnrpo4, nucf7(1, 1)), &
   (bodpo4, nucf7(2, 1)), (phypo4, nucf7(3, 1)), &
   (zoopo4, nucf7(4, 1)), (balpo4, nucf7(5, 1)), &
   (totpo4, nucf7(6, 1)), (adnh4, nucf8(1, 1, 1)), &
   (adpo4, nucf8(1, 2, 1)), (ono3, nucf9(1, 1, 1)), &
   (otam, nucf9(1, 2, 1)), (ono2, nucf9(1, 3, 1)), &
   (opo4, nucf9(1, 4, 1)), (osnh4, nucf10(1, 1, 1, 1))
EQUIVALENCE(ospo4, nucf10(1, 1, 2, 1)), (nuaddr, nucf11(1, 1)), &
   (nuadwt, nucf12(1, 1))
INTEGER :: asvec(11), UNIT(7), timfg(6), datim(5), ino3fp, itamfp, &
           ino2fp, ipo4fp, isnhfp(4), ispofp(4), nupm1(7)
REAL :: depscr(4), rosed(4), osed(mxexit, 4), oxst(2), readox, &
        boddox, bendox, nitdox, phydox, zoodox, baldox, totdox, &
        decbod, bnrbod, snkbod, denbod, phybod, zoobod, balbod, &
        totbod, ino3, itam, ino2, ipo4, isnh4(4), ispo4(4), &
        nupm2(5), nupm3(6), nupm4(6), nupm5(2), nuadpm(6), &
        dnust(6), dnust2(6), rrno3, rrtam, rrno2, rrpo4, rono3, &
        rotam, rono2, ropo4, rosnh4(4), rospo4(4), dsnh4(4), &
        dspo4(4), nitno3, denno3, bodno3, phyno3, zoono3, &
        balno3, totno3, nittam, volnh3, bnrtam, bodtam, phytam, &
        zootam, baltam, tottam, nitno2, bnrpo4, bodpo4, phypo4, &
        zoopo4, balpo4, totpo4, adnh4(4), adpo4(4), &
        ono3(mxexit), otam(mxexit), ono2(mxexit), &
        opo4(mxexit), osnh4(mxexit, 4), ospo4(mxexit, 4), nuaddr(3), nuadwt(3)
!     end byte: 216000 word:54000

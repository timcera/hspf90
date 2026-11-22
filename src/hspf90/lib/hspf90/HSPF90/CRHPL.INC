!     RCHRES module common
!            PLANK section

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
   DUM3, STCOR, DUM4, VOL, VOLS, DUM5, SAREA, DUM6, RO, DUM7, &
   VOLFP, DUM8, SAFP, DUM9, SROVOL, EROVOL, SOVOL, EOVOL, &
   DUM10, SOLRAD, DUM11, SOLFP, DUM12, ELEV, DUM13, CFSAEX, &
   DUM14, TW, DUM15, TWFP, DUM16, SSED, DUM17, SSEDFP, DUM18, &
   PHVAL, DUM19, DEPCOR, AVDEPE, AVVELE, OXIF, DUM20, DOX, &
   BOD, DUM21, OXCF1, DUM22, OXCF2, DUM23, OXCF3, OXCF4, &
   DUM24, NUIF1, NUIF2, DUM25, TAMFG, NO2FG, PO4FG, DUM26, &
   ADNHFG, ADPOFG, DUM27, CVBN, CVBO, CVBP, CVBPC, CVBPN, &
   BPCNTC, DUM28, ANAER, DUM29, NO3, TAM, NO2, PO4, NH4, NH3, &
   DUM30, RSNH4, RSPO4, DUM31, NUCF1, NUCF2, TNUCF1, DUM32, &
   NUCF4, NUCF5, NUCF6, NUCF7, DUM33, NUCF9, NUCF10, TNUCF2
COMMON/SCRTCH/DUM34, NUADEP, DUM35, PKIF, PKIFX, RCPKFP, TPKIF, RCTPKX, &
   plaffp, placfp, pladfg, phyfg, zoofg, balfg, sdltfg, &
   amrfg, decfg, nsfg, zfood, bnpfg, phfxfg, numbal, bfixfg, &
   binvfg, plafxm, placnm, cvbc, cvbcl, cvnrbo, cvpb, &
   ratclp, nonref, litsed, alnpr, extb, malgr, paradf, &
   cmmlt, cmmn, cmmnp, cmmp, talgrh, talgrl, talgrm, alr20, &
   aldh, aldl, oxald, naldh, paldh, nmingr, pmingr, cmingr, &
   lmingr, nminc, phmxfx, phfxad, seed, mxstay, oref, &
   claldh, physet, refset, mzoeat, zfil20, zres20, zd, oxzd, &
   tczfil, tczres, zexdel, zomass, mbal, cfbalr, cfbalg, &
   minbal, campr, fravl, nmaxfx, mbalgr, tcbalg, cmmnb, &
   cmmpb, cmmd1, cmmd2, cslit, balr20, tcbalr, cslof1, &
   cslof2, grores, cremvl, cmmbi, binv, tcgraz, binvfp, &
   binvm, ctrbq1, ctrbq2, cktrb1, cktrb2, frrif, cmmv, &
   rifcq1, rifcq2, rifcq3, rifvel, rifdep, pkecnt, jdat, &
   baldep, balvel, phyto, phycla, limphy, benal, balcla, &
   limbal, tbenal, orn, orp, orc, torn, torp, torc, potbod, &
   zoo, tn, tp, pkst3x, pyfp, zfp, bafp, pyclfp, baclfp
COMMON/scrtch/tbalfp, pkst4x, pkcf1, tpkcf1, pkcf2, tpkcf2, pkcf3, &
   pkcf4, pladep, pkcf5, pkcf6, pkcf7, tpkcf7, pkcf8, pkcf9, &
   pkcf10, pyco2, zoco2, baco2, pkcf1x, tpkc1x, pkcf2x, &
   tpkc2x, pladdx, pladwx, pladpx, pkcf5x, pkcf6x, pkcf7x, &
   TPKC7X, PKCF8X, PKCF9X, PKC10X, DUM36, TIC, CO2, DUM37, &
   phcf3, dumrch
INTEGER :: hydrfg, adfg, consfg, htfg, sedfg, gqfg, oxfg, nutfg, &
           plkfg, phfg, acidfg, dumz(2), pflag(11), bflag(11), &
           dumy(1), pivl, bivl, pyrend, byrend, rchpfg, rchbfg, &
           uunits, iunits, ounits, punit(2), bunit(2), messu, &
           msgfl, rchno, rchid(5), nday(12), ndays, lkfg, nexits, &
           hrfg, dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, &
           mon, day, hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, &
           spafp, spaknd, spivl, spopno, spout, spnund, dumgen(13), &
           precfp, volfp, safp, solfp, twfp, ssedfp(4), tamfg, &
           no2fg, po4fg, adnhfg, adpofg, pkifx(5), rcpkfp(5), &
           rctpkx(5), plaffp(3), placfp(3), pladfg(6), phyfg, &
           zoofg, balfg, sdltfg, amrfg, decfg, nsfg, zfood, bnpfg, &
           phfxfg, numbal, bfixfg(4), binvfg, binvfp, pkecnt(4), &
           jdat, pkst3x(7), pyfp, zfp, bafp(4), pyclfp, baclfp(4), &
           tbalfp(2), pkst4x(2), pkcf1x(5), tpkc1x(5), &
           pkcf2x(mxexit, 5), tpkc2x(mxexit, 5), pladdx(3), &
           pladwx(3), pladpx(3), pkcf5x(5), pkcf6x(3), &
           pkcf7x(3, 4), tpkc7x(3), pkcf8x(5), pkcf9x(5)
INTEGER :: pkc10x(5)
REAL DELT, DELT60, DELTS, PREC, STCOR, SAREA, RO, SROVOL, &
   EROVOL, SOVOL(MXEXIT), EOVOL(MXEXIT), SOLRAD, ELEV, &
   CFSAEX, TW, SSED(4), PHVAL, DEPCOR, AVDEPE, AVVELE, &
   OXIF(2, 5), DOX, BOD, OXCF1(2, 5), OXCF2(MXEXIT, 2, 5), &
   OXCF3(9, 5), OXCF4(8, 5), NUIF1(4, 5), NUIF2(4, 2, 5), &
   CVBN, CVBO, CVBP, CVBPC, CVBPN, BPCNTC, ANAER, NO3, TAM, &
   NO2, PO4, NH4, NH3, RSNH4(12), RSPO4(12), NUCF1(4, 5), &
   NUCF2(4, 2, 5), TNUCF1(4), NUCF4(7, 5), NUCF5(8, 5), &
   NUCF6(1, 5), NUCF7(6, 5), NUCF9(MXEXIT, 4, 5), &
   NUCF10(MXEXIT, 4, 2, 5), TNUCF2(MXEXIT, 4), NUADEP(3), &
   PKIF(5, 5), TPKIF(5, 5), PLAFXM(12, 3), PLACNM(12, 3), &
   CVBC, CVBCL, CVNRBO, CVPB, RATCLP, NONREF, LITSED, ALNPR, &
   EXTB, MALGR, PARADF, CMMLT, CMMN, CMMNP, CMMP, TALGRH, &
   TALGRL, TALGRM, ALR20, ALDH, ALDL, OXALD, NALDH, PALDH, &
   NMINGR, PMINGR, CMINGR, LMINGR, NMINC, PHMXFX, PHFXAD, &
   SEED, MXSTAY, OREF, CLALDH, PHYSET, REFSET, MZOEAT, &
   ZFIL20, ZRES20, ZD, OXZD, TCZFIL, TCZRES, ZEXDEL, ZOMASS, &
   MBAL, CFBALR, CFBALG, MINBAL, CAMPR, FRAVL, NMAXFX
REAL MBALGR(4), TCBALG(4), CMMNB(4), CMMPB(4), CMMD1(4), &
   CMMD2(4), CSLIT(4), BALR20(4), TCBALR(4), CSLOF1(4), &
   CSLOF2(4), GRORES(4), CREMVL, CMMBI, BINV, TCGRAZ, &
   BINVM(12), CTRBQ1, CTRBQ2, CKTRB1, CKTRB2, FRRIF, CMMV, &
   RIFCQ1, RIFCQ2, RIFCQ3, RIFVEL(4), RIFDEP(4), BALDEP, &
   BALVEL, PHYTO, PHYCLA, LIMPHY, BENAL(4), BALCLA(4), &
   LIMBAL(4), TBENAL(2), ORN, ORP, ORC, TORN, TORP, TORC, &
   POTBOD, ZOO, TN, TP, PKCF1(5, 5), TPKCF1(5, 5), &
   PKCF2(MXEXIT, 5, 5), TPKCF2(MXEXIT, 5, 5), PKCF3(3, 5), &
   PKCF4(3, 5), PLADEP(3), PKCF5(5, 5), PKCF6(3, 5), &
   PKCF7(3, 4, 5), TPKCF7(3, 5), PKCF8(5, 5), PKCF9(5, 5), &
   PKCF10(5, 5), PYCO2, ZOCO2, BACO2, TIC, CO2, PHCF3(7, 5)
REAL(KIND=REAL64) :: vol, vols
INTEGER DUM1(505), DUM2(207), DUM3(3036), DUM4(14), DUM5(715), &
   DUM6(4), DUM7(102), DUM8(605), DUM9(8085), &
   DUM10(1096), DUM11(7), DUM12(9), DUM13, DUM14(258), &
   DUM15, DUM16(191), DUM17(14), DUM18(354), DUM19(4238), &
   DUM20(23), DUM21(14), DUM22(4), DUM23(10), DUM24(17), &
   DUM25(42), DUM26(2), DUM27(72), DUM28(7), DUM29(25), &
   DUM30(12), DUM31(66), DUM32(40), DUM33(40), DUM34(31), &
   DUM35(143), DUM36(21), DUM37(78), DUMRCH(31977)

EQUIVALENCE(asvec, hydrfg), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (ibod, oxif(2, 1)), (oxst, dox), &
   (robod, oxcf1(2, 1)), (obod, oxcf2(1, 2, 1)), &
   (readox, oxcf3(1, 1)), (boddox, oxcf3(2, 1)), &
   (bendox, oxcf3(3, 1)), (nitdox, oxcf3(4, 1)), &
   (phydox, oxcf3(5, 1)), (zoodox, oxcf3(6, 1)), &
   (baldox, oxcf3(7, 1)), (totdox, oxcf3(8, 1)), &
   (decbod, oxcf4(1, 1)), (bnrbod, oxcf4(2, 1)), &
   (snkbod, oxcf4(3, 1)), (denbod, oxcf4(4, 1)), &
   (phybod, oxcf4(5, 1)), (zoobod, oxcf4(6, 1))
EQUIVALENCE(balbod, oxcf4(7, 1)), (totbod, oxcf4(8, 1)), &
   (ino3, nuif1(1, 1)), (itam, nuif1(2, 1)), (ino2, nuif1(3, 1)), (ipo4, nuif1(4, 1)), &
   (isnh4, nuif2(1, 1, 1)), (ispo4, nuif2(1, 2, 1)), &
   (nupm1, tamfg), (dnust, no3), (rono3, nucf1(1, 1)), &
   (rotam, nucf1(2, 1)), (rono2, nucf1(3, 1)), &
   (ropo4, nucf1(4, 1)), (rosnh4, nucf2(1, 1, 1)), &
   (rospo4, nucf2(1, 2, 1)), (nitno3, nucf4(1, 1)), &
   (denno3, nucf4(2, 1)), (bodno3, nucf4(3, 1)), &
   (phyno3, nucf4(4, 1)), (zoono3, nucf4(5, 1))
EQUIVALENCE(balno3, nucf4(6, 1)), (totno3, nucf4(7, 1)), &
   (nittam, nucf5(1, 1)), (volnh3, nucf5(2, 1)), &
   (bnrtam, nucf5(3, 1)), (bodtam, nucf5(4, 1)), &
   (phytam, nucf5(5, 1)), (zootam, nucf5(6, 1)), &
   (baltam, nucf5(7, 1)), (tottam, nucf5(8, 1)), &
   (bnrpo4, nucf7(1, 1)), (bodpo4, nucf7(2, 1)), &
   (phypo4, nucf7(3, 1)), (zoopo4, nucf7(4, 1)), &
   (balpo4, nucf7(5, 1)), (totpo4, nucf7(6, 1)), &
   (ono3, nucf9(1, 1, 1)), (otam, nucf9(1, 2, 1)), &
   (ono2, nucf9(1, 3, 1)), (opo4, nucf9(1, 4, 1))
EQUIVALENCE(osnh4, nucf10(1, 1, 1, 1)), (ospo4, nucf10(1, 1, 2, 1)), &
   (iphyto, pkif(1, 1)), (izoo, pkif(2, 1)), (iorn, pkif(3, 1)), (iorp, pkif(4, 1)), &
   (iorc, pkif(5, 1)), (ipyfp, pkifx(1)), (izfp, pkifx(2)), &
   (ionfp, pkifx(3)), (iopfp, pkifx(4)), (iocfp, pkifx(5)), (itorn, tpkif(1, 1)), &
   (itorp, tpkif(2, 1)), (itorc, tpkif(3, 1)), &
   (itotn, tpkif(4, 1)), (itotp, tpkif(5, 1)), &
   (pkfg, phyfg), (pkpm1, ratclp), (pkpm2, cmmlt), &
   (pkpm3, alr20), (pkpm12, nmingr), (pkpm4, seed)
EQUIVALENCE(pkpm5, mzoeat), (pkpm6, tczfil), (pkpm7, mbal), &
   (pkpm8, cremvl), (pkpm9, ctrbq1), (pkpm10, frrif), &
   (pkpm11, rifvel), (pkst1, phyto), (pkst2, benal), &
   (pkst3, orn), (pkst4, tn), (onfp, pkst3x(1)), (opfp, pkst3x(2)), (ocfp, pkst3x(3)), &
   (tonfp, pkst3x(4)), (topfp, pkst3x(5)), (tocfp, pkst3x(6)), (podfp, pkst3x(7)), &
   (tnfp, pkst4x(1)), (tpfp, pkst4x(2)), (rophyt, pkcf1(1, 1)), (rozoo, pkcf1(2, 1)), &
   (roorn, pkcf1(3, 1)), (roorp, pkcf1(4, 1))
EQUIVALENCE(roorc, pkcf1(5, 1)), (rotorn, tpkcf1(1, 1)), &
   (rotorp, tpkcf1(2, 1)), (rotorc, tpkcf1(3, 1)), &
   (rototn, tpkcf1(4, 1)), (rototp, tpkcf1(5, 1)), &
   (ophyt, pkcf2(1, 1, 1)), (ozoo, pkcf2(1, 2, 1)), &
   (oorn, pkcf2(1, 3, 1)), (oorp, pkcf2(1, 4, 1)), &
   (oorc, pkcf2(1, 5, 1)), (otorn, tpkcf2(1, 1, 1)), &
   (otorp, tpkcf2(1, 2, 1)), (otorc, tpkcf2(1, 3, 1)), &
   (ototn, tpkcf2(1, 4, 1)), (ototp, tpkcf2(1, 5, 1)), &
   (pladdr, pkcf3(1, 1)), (pladwt, pkcf4(1, 1)), &
   (snkphy, pkcf5(1, 1)), (zoophy, pkcf5(2, 1))
EQUIVALENCE(dthphy, pkcf5(3, 1)), (grophy, pkcf5(4, 1)), &
   (totphy, pkcf5(5, 1)), (grozoo, pkcf6(1, 1)), &
   (dthzoo, pkcf6(2, 1)), (totzoo, pkcf6(3, 1)), &
   (flxbal, pkcf7(1, 1, 1)), (grotba, tpkcf7(1, 1)), &
   (dthtba, tpkcf7(2, 1)), (tottba, tpkcf7(3, 1)), &
   (snkorn, pkcf8(1, 1)), (phyorn, pkcf8(2, 1)), &
   (zooorn, pkcf8(3, 1)), (balorn, pkcf8(4, 1)), &
   (totorn, pkcf8(5, 1)), (snkorp, pkcf9(1, 1)), &
   (phyorp, pkcf9(2, 1)), (zooorp, pkcf9(3, 1)), &
   (balorp, pkcf9(4, 1)), (totorp, pkcf9(5, 1))
EQUIVALENCE(snkorc, pkcf10(1, 1)), (phyorc, pkcf10(2, 1)), &
   (zooorc, pkcf10(3, 1)), (balorc, pkcf10(4, 1)), &
   (totorc, pkcf10(5, 1)), (ropyfp, pkcf1x(1)), &
   (rozfp, pkcf1x(2)), (roonfp, pkcf1x(3)), &
   (roopfp, pkcf1x(4)), (roocfp, pkcf1x(5)), &
   (rotonx, tpkc1x(1)), (rotopx, tpkc1x(2)), &
   (rotocx, tpkc1x(3)), (rotnfp, tpkc1x(4)), &
   (rotpfp, tpkc1x(5)), (opyfp, pkcf2x(1, 1)), &
   (ozfp, pkcf2x(1, 2)), (oonfp, pkcf2x(1, 3)), &
   (oopfp, pkcf2x(1, 4)), (oocfp, pkcf2x(1, 5))
EQUIVALENCE(otonx, tpkc2x(1, 1)), (otopx, tpkc2x(1, 2)), &
   (otocx, tpkc2x(1, 3)), (otnfp, tpkc2x(1, 4)), (otpfp, tpkc2x(1, 5)), (phst, tic), &
   (bodco2, phcf3(1, 1)), (phyco2, phcf3(2, 1)), &
   (zooco2, phcf3(3, 1)), (balco2, phcf3(4, 1)), &
   (benco2, phcf3(5, 1)), (invco2, phcf3(6, 1)), (totco2, phcf3(7, 1))
INTEGER :: asvec(11), UNIT(7), timfg(6), datim(5), nupm1(7), &
           ipyfp, izfp, ionfp, iopfp, iocfp, pkfg(10), onfp, opfp, &
           ocfp, tonfp, topfp, tocfp, podfp, tnfp, tpfp, ropyfp, &
           rozfp, roonfp, roopfp, roocfp, rotonx, rotopx, rotocx, &
           rotnfp, rotpfp, opyfp(mxexit), ozfp(mxexit), &
           oonfp(mxexit), oopfp(mxexit), oocfp(mxexit), &
           otonx(mxexit), otopx(mxexit), otocx(mxexit), otnfp(mxexit), otpfp(mxexit)
REAL :: ibod, oxst(2), robod, obod(mxexit), readox, boddox, &
        bendox, nitdox, phydox, zoodox, baldox, totdox, decbod, &
        bnrbod, snkbod, denbod, phybod, zoobod, balbod, totbod, &
        ino3, itam, ino2, ipo4, isnh4(4), ispo4(4), dnust(6), &
        rono3, rotam, rono2, ropo4, rosnh4(4), rospo4(4), &
        nitno3, denno3, bodno3, phyno3, zoono3, balno3, totno3, &
        nittam, volnh3, bnrtam, bodtam, phytam, zootam, baltam, &
        tottam, bnrpo4, bodpo4, phypo4, zoopo4, balpo4, totpo4, &
        ono3(mxexit), otam(mxexit), ono2(mxexit), &
        opo4(mxexit), osnh4(mxexit, 4), ospo4(mxexit, 4), &
        iphyto, izoo, iorn, iorp, iorc, itorn, itorp, itorc, &
        itotn, itotp, pkpm1(7), pkpm2(7), pkpm3(6), pkpm12(7), &
        pkpm4(6), pkpm5(5), pkpm6(4), pkpm7(7), pkpm8(4), &
        pkpm9(4), pkpm10(5), pkpm11(8), pkst1(3), pkst2(4, 3), &
        pkst3(7), pkst4(2), rophyt, rozoo, roorn, roorp, roorc, &
        rotorn, rotorp, rotorc, rototn, rototp, ophyt(mxexit), &
        ozoo(mxexit), oorn(mxexit), oorp(mxexit), &
        oorc(mxexit), otorn(mxexit), otorp(mxexit)
REAL :: otorc(mxexit), ototn(mxexit), ototp(mxexit), &
        pladdr(3), pladwt(3), snkphy, zoophy, dthphy, grophy, &
        totphy, grozoo, dthzoo, totzoo, flxbal(3, 4), grotba, &
        dthtba, tottba, snkorn, phyorn, zooorn, balorn, totorn, &
        snkorp, phyorp, zooorp, balorp, totorp, snkorc, phyorc, &
        zooorc, balorc, totorc, phst(3), bodco2, phyco2, zooco2, balco2, benco2, invco2, totco2

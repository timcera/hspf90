!     RCHRES module common
!            RQUAL section
COMMON/scrtch/hydrfg, adfg, consfg, htfg, sedfg, gqfg, oxfg, nutfg, &
   plkfg, phfg, acidfg, dumz, pflag, bflag, dumy, pivl, bivl, &
   pyrend, byrend, rchpfg, rchbfg, uunits, iunits, ounits, &
   punit, bunit, messu, msgfl, rchno, rchid, delt, delt60, &
   delts, nday, ndays, lkfg, nexits, hrfg, dayfg, stfg, &
   edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, hr, MIN, ivl, &
   ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, spivl, &
   spopno, spout, spnund, dumgen, dum1, vol, vols, dum2, &
   avdep, dum3, avvel, dum4, volfp, dum5, avdfp, dum6, avvfp, &
   dum7, tw, dum8, twfp, dum9, benrfg, scrvel, scrmul, &
   rqflid, scrfac, depcor, avdepe, avvele, dum10, supsat, &
   dum11, dox, bod, oxst2, satdo, dum12, oxcf3, dum13, tamfg, &
   no2fg, po4fg, amvfg, denfg, adnhfg, adpofg, dum14, no3, &
   tam, no2, po4, nh4, nh3, dum15, rno3, rtam, rno2, rpo4, &
   rnh4, rnh3, rsnh4, rspo4, nust, dumrch
INTEGER :: hydrfg, adfg, consfg, htfg, sedfg, gqfg, oxfg, nutfg, &
           plkfg, phfg, acidfg, dumz(2), pflag(11), bflag(11), &
           dumy(1), pivl, bivl, pyrend, byrend, rchpfg, rchbfg, &
           uunits, iunits, ounits, punit(2), bunit(2), messu, &
           msgfl, rchno, rchid(5), nday(12), ndays, lkfg, nexits, &
           hrfg, dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, &
           mon, day, hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, &
           spafp, spaknd, spivl, spopno, spout, spnund, dumgen(13), &
           volfp, avdfp, avvfp, twfp, benrfg, tamfg, no2fg, po4fg, amvfg, denfg, adnhfg, adpofg
REAL :: delt, delt60, delts, avdep, avvel, tw, scrvel, scrmul, &
        rqflid(2), scrfac, depcor, avdepe, avvele, supsat, dox, &
        bod, oxst2(2, 5), satdo, oxcf3(9, 5), no3, tam, no2, po4, &
        nh4, nh3, rno3, rtam, rno2, rpo4, rnh4, rnh3, rsnh4(12), rspo4(12), nust(4, 5)
REAL(KIND=REAL64) :: vol, vols
INTEGER :: dum1(3765), dum2(712), dum3(3), dum4(106), dum5(602), &
           dum6(3), dum7(9471), dum8, dum9(4800), dum10(19), &
           dum11(13), dum12(77), dum13(159), dum14(111), dum15(6), dumrch(33899)

EQUIVALENCE(asvec, hydrfg), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (scrpm, scrvel), (oxst, dox), (rdox, oxst2(1, 1)), (rbod, oxst2(2, 1)), &
   (readox, oxcf3(1, 1)), (boddox, oxcf3(2, 1)), &
   (bendox, oxcf3(3, 1)), (nitdox, oxcf3(4, 1)), &
   (phydox, oxcf3(5, 1)), (zoodox, oxcf3(6, 1)), &
   (baldox, oxcf3(7, 1)), (totdox, oxcf3(8, 1)), &
   (nupm1, tamfg), (dnust, no3), (dnust2, rno3), &
   (rrno3, nust(1, 1)), (rrtam, nust(2, 1)), (rrno2, nust(3, 1)), (rrpo4, nust(4, 1))
INTEGER :: asvec(11), UNIT(7), timfg(6), datim(5), nupm1(7)
REAL :: scrpm(2), oxst(2), rdox, rbod, readox, boddox, bendox, &
        nitdox, phydox, zoodox, baldox, totdox, dnust(6), dnust2(6), rrno3, rrtam, rrno2, rrpo4

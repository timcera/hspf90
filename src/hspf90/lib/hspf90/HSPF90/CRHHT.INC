!     RCHRES module common
!            HTRCH section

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
   dum3, vol, vols, dum4, avdep, dum5, volfp, dum6, avdfp, &
   dum7, srovol, erovol, sovol, eovol, dum8, htif, solrad, &
   cloud, dewtmp, gatmp, wind, dsolar, ihtfp, rchtfp, solfp, &
   ccfp, dewfp, gatfp, wdfp, dsolfp, bedflg, tgflg, tstop, &
   shadfg, elev, eldat, cfsaex, katrad, kcond, kevap, lapse, &
   cfpres, muddep, kmud, kgrnd, tgrndm, delh, tgrndx, &
   htwcnt, tgrnd, deltt, tmud, tmuddt, htst, tw, airtmp, &
   twfp, airtfp, shdfac, shdfp, htcf2, athtfp, rohtfp, htcf3, ohtfp, htcf4, htcf4x, dumrch
INTEGER :: hydrfg, adfg, consfg, htfg, sedfg, gqfg, oxfg, nutfg, &
           plkfg, phfg, acidfg, dumz(2), pflag(11), bflag(11), &
           dumy(1), pivl, bivl, pyrend, byrend, rchpfg, rchbfg, &
           uunits, iunits, ounits, punit(2), bunit(2), messu, &
           msgfl, rchno, rchid(5), nday(12), ndays, lkfg, nexits, &
           hrfg, dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, &
           mon, day, hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, &
           spafp, spaknd, spivl, spopno, spout, spnund, dumgen(13), &
           precfp, volfp, avdfp, ihtfp, rchtfp, solfp, ccfp, dewfp, &
           gatfp, wdfp, dsolfp, bedflg, tgflg, tstop, shadfg, &
           tgrndx, htwcnt, twfp, airtfp, shdfp, athtfp, rohtfp, ohtfp(mxexit), htcf4x(7)
REAL :: delt, delt60, delts, prec, avdep, srovol, erovol, &
        sovol(mxexit), eovol(mxexit), htif(5), solrad, cloud, &
        dewtmp, gatmp, wind, dsolar, elev, eldat, cfsaex, katrad, &
        kcond, kevap, lapse(24), cfpres, muddep, kmud, kgrnd, &
        tgrndm(12), delh(100), tgrnd, deltt(100), tmud, tmuddt, &
        tw, airtmp, shdfac, htcf2(2, 5), htcf3(mxexit, 5), htcf4(7, 5)
REAL(KIND=REAL64) :: vol, vols, htst(5)
INTEGER :: dum1(505), dum2(207), dum3(3051), dum4(712), &
           dum5(110), dum6(602), dum7(8088), dum8(1091), dumrch(39128)

EQUIVALENCE(asvec, hydrfg), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (iheat, htif(1)), (htpm, elev), &
   (rheat, htst(1)), (htst2, tw), (htexch, htcf2(1, 1)), &
   (roheat, htcf2(2, 1)), (oheat, htcf3(1, 1)), &
   (qtotal, htcf4(1, 1)), (qsolar, htcf4(2, 1)), &
   (qlongw, htcf4(3, 1)), (qevap, htcf4(4, 1)), &
   (qcon, htcf4(5, 1)), (qprec, htcf4(6, 1)), (qbed, htcf4(7, 1))
INTEGER :: asvec(11), UNIT(7), timfg(6), datim(5)
REAL :: iheat, htpm(6), htst2(2), htexch, roheat, &
        oheat(mxexit), qtotal, qsolar, qlongw, qevap, qcon, qprec, qbed
REAL(KIND=REAL64) :: rheat

!     RCHRES module common
!            ADCALC section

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
   dum3, ks, dum4, vol, vols, dum5, ro, ros, dum6, volfp, dum7, &
   o, os, dum8, ofp, dum9, crrat, srovol, erovol, sovol, eovol, dumrch
INTEGER :: hydrfg, adfg, consfg, htfg, sedfg, gqfg, oxfg, nutfg, &
           plkfg, phfg, acidfg, dumz(2), pflag(11), bflag(11), &
           dumy(1), pivl, bivl, pyrend, byrend, rchpfg, rchbfg, &
           uunits, iunits, ounits, punit(2), bunit(2), messu, &
           msgfl, rchno, rchid(5), nday(12), ndays, lkfg, nexits, &
           hrfg, dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, &
           mon, day, hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, &
           spafp, spaknd, spivl, spopno, spout, spnund, dumgen(13), precfp, volfp, ofp(mxexit)
REAL :: delt, delt60, delts, prec, ks, ro, ros, o(mxexit), &
        os(mxexit), crrat, srovol, erovol, sovol(mxexit), eovol(mxexit)
REAL(KIND=REAL64) :: vol, vols
INTEGER :: dum1(505), dum2(207), dum3(2015), dum4(1035), &
           dum5(720), dum6(101), dum7(711), dum8(500), dum9(7464), dumrch(40593)

EQUIVALENCE(asvec, hydrfg), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (arovol, srovol), (aovol, sovol(1))
INTEGER :: asvec(11), UNIT(7), timfg(6), datim(5)
REAL :: arovol(2), aovol(mxexit, 2)

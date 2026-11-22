!     RCHRES module common
!            CONS section

!     + + + PARAMETERS + + +
INCLUDE 'PMXEXI.INC'
INTEGER :: mxcons, mxcon2
PARAMETER(mxcons=10)
PARAMETER(mxcon2=20)

COMMON/scrtch/hydrfg, adfg, consfg, htfg, sedfg, gqfg, oxfg, nutfg, &
   plkfg, phfg, acidfg, dumz, pflag, bflag, dumy, pivl, bivl, &
   pyrend, byrend, rchpfg, rchbfg, uunits, iunits, ounits, &
   punit, bunit, messu, msgfl, rchno, rchid, delt, delt60, &
   delts, nday, ndays, lkfg, nexits, hrfg, dayfg, stfg, &
   edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, hr, MIN, ivl, &
   ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, spivl, &
   spopno, spout, spnund, dumgen, dum1, prec, dum2, precfp, &
   dum3, vol, vols, dum4, sarea, dum5, volfp, dum6, safp, &
   dum7, srovol, erovol, sovol, eovol, cnif, icnfp, rccnfp, &
   coaffp, coacfp, ncons, coadfg, conid, cqtyid, cconcd, &
   cconv, coafxm, coacnm, cnwcnt, con, cnst, cnfp, cncf1, &
   rocnfp, cncf2, ocnfp, cncf3, cncf4, coadep, coaddx, coadwx, coadpx, dumrch
INTEGER :: hydrfg, adfg, consfg, htfg, sedfg, gqfg, oxfg, nutfg, &
           plkfg, phfg, acidfg, dumz(2), pflag(11), bflag(11), &
           dumy(1), pivl, bivl, pyrend, byrend, rchpfg, rchbfg, &
           uunits, iunits, ounits, punit(2), bunit(2), messu, &
           msgfl, rchno, rchid(5), nday(12), ndays, lkfg, nexits, &
           hrfg, dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, &
           mon, day, hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, &
           spafp, spaknd, spivl, spopno, spout, spnund, dumgen(13), &
           precfp, volfp, safp, icnfp(mxcons), rccnfp(mxcons), &
           coaffp(mxcons), coacfp(mxcons), ncons, &
           coadfg(mxcon2), cnwcnt(mxcons), cnfp(mxcons), &
           rocnfp(mxcons), ocnfp(mxexit, mxcons), &
           coaddx(mxcons), coadwx(mxcons), coadpx(mxcons)
REAL :: delt, delt60, delts, prec, sarea, srovol, erovol, &
        sovol(mxexit), eovol(mxexit), cnif(mxcons, 5), &
        conid(5, mxcons), cqtyid(2, mxcons), cconcd(2, mxcons), &
        cconv(mxcons), coafxm(12, mxcons), coacnm(12, mxcons), &
        cncf1(mxcons, 5), cncf2(mxexit, mxcons, 5), &
        cncf3(mxcons, 5), cncf4(mxcons, 5), coadep(mxcons)
REAL(KIND=REAL64) :: vol, vols, con(mxcons), cnst(mxcons, 5)
INTEGER :: dum1(505), dum2(207), dum3(3051), dum4(715), &
           dum5(107), dum6(605), dum7(8085), dumrch(39502)

EQUIVALENCE(asvec, hydrfg), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (icon, cnif(1, 1)), (rcon, cnst(1, 1)), &
   (rocon, cncf1(1, 1)), (ocon, cncf2(1, 1, 1)), &
   (coaddr, cncf3(1, 1)), (coadwt, cncf4(1, 1))
INTEGER :: asvec(11), UNIT(7), timfg(6), datim(5)
REAL :: icon(mxcons), rocon(mxcons), ocon(mxexit, mxcons), &
        coaddr(mxcons), coadwt(mxcons)
REAL(KIND=REAL64) :: rcon(mxcons)

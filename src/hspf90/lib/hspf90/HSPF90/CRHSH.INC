!     RCHRES module common
!            SHADE section

!     + + + PARAMETERS + + +
INTEGER :: mxsp, mxpl
PARAMETER(mxsp=250)
PARAMETER(mxpl=10)

COMMON/scrtch/hydrfg, adfg, consfg, htfg, sedfg, gqfg, oxfg, nutfg, &
   plkfg, phfg, acidfg, dumz, pflag, bflag, dumy, pivl, bivl, &
   pyrend, byrend, rchpfg, rchbfg, uunits, iunits, ounits, &
   punit, bunit, messu, msgfl, rchno, rchid, delt, delt60, &
   delts, nday, ndays, lkfg, nexits, hrfg, dayfg, stfg, &
   edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, hr, MIN, ivl, &
   ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, spivl, &
   spopno, spout, spnund, dumgen, dum1, twid, dum2, solrad, &
   dum3, dsolar, dum4, shdfac, dum5, topfl, vegfl, nssp, tsa, &
   disl, disr, widl, widr, habsl, habsr, hdeml, hdemr, &
   latdeg, londeg, lonstd, denl, denr, nvpl, nvpr, jday, &
   latrad, so, tsal, tsar, skop, vsal, vsar, dlt1, dec, hfdlt, df, dumrch
INTEGER :: hydrfg, adfg, consfg, htfg, sedfg, gqfg, oxfg, nutfg, &
           plkfg, phfg, acidfg, dumz(2), pflag(11), bflag(11), &
           dumy(1), pivl, bivl, pyrend, byrend, rchpfg, rchbfg, &
           uunits, iunits, ounits, punit(2), bunit(2), messu, &
           msgfl, rchno, rchid(5), nday(12), ndays, lkfg, nexits, &
           hrfg, dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, &
           mon, day, hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, &
           spafp, spaknd, spivl, spopno, spout, spnund, dumgen(13), &
           topfl, vegfl, nssp, tsa(mxsp, 12), disl(mxsp, mxpl), &
           disr(mxsp, mxpl), widl(mxsp, mxpl), widr(mxsp, mxpl), &
           habsl(mxsp, mxpl), habsr(mxsp, mxpl), &
           hdeml(mxsp, mxpl), hdemr(mxsp, mxpl), nvpl(mxsp), nvpr(mxsp), jday
REAL :: delt, delt60, delts, twid, solrad, dsolar, shdfac, &
        latdeg, londeg, lonstd, denl(mxsp, mxpl), &
        denr(mxsp, mxpl), latrad, so(mxsp), tsal(mxsp), &
        tsar(mxsp), skop(mxsp), vsal(mxsp), vsar(mxsp), dlt1, dec, hfdlt, df
INTEGER :: dum1(4482), dum2(9909), dum3(4), dum4(277), dum5(7806), dumrch(1395)

EQUIVALENCE(asvec, hydrfg), (UNIT, uunits), (timfg, hrfg), (datim, yr)
INTEGER :: asvec(11), UNIT(7), timfg(6), datim(5)

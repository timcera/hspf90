!     RCHRES module common
!            SEDTRN section

!     + + + PARAMETERS + + +
INCLUDE 'PMXEXI.INC'

COMMON/scrtch/hydrfg, adfg, consfg, htfg, sedfg, gqfg, oxfg, nutfg, &
   plkfg, phfg, acidfg, dumz, pflag, bflag, dumy, pivl, bivl, &
   pyrend, byrend, rchpfg, rchbfg, uunits, iunits, ounits, &
   punit, bunit, messu, msgfl, rchno, rchid, delt, delt60, &
   delts, nday, ndays, lkfg, nexits, hrfg, dayfg, stfg, &
   edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, hr, MIN, ivl, &
   ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, spivl, &
   spopno, spout, spnund, dumgen, dum1, aux3fg, dum2, delth, &
   DB50, DUM3, LEN, STCOR, SLOPE, DUM4, VOL, VOLS, DUM5, &
   AVDEP, TWID, HRAD, DUM6, AVVEL, DUM7, TAU, RO, DUM8, VOLFP, &
   DUM9, AVDFP, TWIDFP, HRADFP, DUM10, AVVFP, DUM11, TAUFP, &
   ROFP, DUM12, SROVOL, EROVOL, SOVOL, EOVOL, DUM13, TW, &
   DUM14, TWFP, DUM15, SDIF, SDIFFP, RCSDFP, SANDFG, SDPM, &
   BEDWID, BEDWRN, POR, DB50E, DB50M, WSANDE, SDWCT1, &
   SDWCT2, SDECNT, DUMRSD, SDST, RSED, SSED, TSED, BEDDEP, &
   RSEDFP, SSEDFP, TSEDFP, BDDPFP, SDCF1, SDCF2, DEPSFP, &
   ROSDFP, SDCF3, OSEDFP, DUMRCH
INTEGER :: hydrfg, adfg, consfg, htfg, sedfg, gqfg, oxfg, nutfg, &
           plkfg, phfg, acidfg, dumz(2), pflag(11), bflag(11), &
           dumy(1), pivl, bivl, pyrend, byrend, rchpfg, rchbfg, &
           uunits, iunits, ounits, punit(2), bunit(2), messu, &
           msgfl, rchno, rchid(5), nday(12), ndays, lkfg, nexits, &
           hrfg, dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, &
           mon, day, hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, &
           spafp, spaknd, spivl, spopno, spout, spnund, dumgen(13), &
           aux3fg, volfp, avdfp, twidfp, hradfp, avvfp, taufp, rofp, &
           twfp, sdiffp(3), rcsdfp(4), sandfg, sdwct1(2, 3), &
           sdwct2(2), sdecnt(3), dumrsd, rsedfp(10), ssedfp(4), &
           tsedfp(3), bddpfp, depsfp(4), rosdfp(4), osedfp(mxexit, 4)
REAL DELT, DELT60, DELTS, DELTH, DB50, LEN, STCOR, SLOPE, &
   AVDEP, TWID, HRAD, AVVEL, TAU, RO, SROVOL, EROVOL, &
   SOVOL(MXEXIT), EOVOL(MXEXIT), TW, SDIF(4, 5), &
   SDPM(6, 3), BEDWID, BEDWRN, POR, DB50E, DB50M, WSANDE, &
   RSED(10), SSED(4), TSED(3), BEDDEP, SDCF1(4, 5), &
   SDCF2(4, 5), SDCF3(MXEXIT, 4, 5)
REAL(KIND=REAL64) :: vol, vols, sdst(3, 5)
INTEGER DUM1(2239), DUM2(504), DUM3(1003), DUM4(13), &
   DUM5(712), DUM6, DUM7(2), DUM8(102), DUM9(602), DUM10, &
   DUM11(2), DUM12(8080), DUM13(1375), DUM14, DUM15(87), &
   dumrch(38830)

EQUIVALENCE(asvec, hydrfg), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (ised, sdif(1, 1)), (sdgpm, bedwid), &
   (rssed, sdst(1, 1)), (depscr, sdcf1(1, 1)), (rosed, sdcf2(1, 1)), (osed, sdcf3(1, 1, 1))
INTEGER :: asvec(11), UNIT(7), timfg(6), datim(5)
REAL :: ised(4), sdgpm(3), depscr(4), rosed(4), osed(mxexit, 4)
REAL(KIND=REAL64) :: rssed(3)

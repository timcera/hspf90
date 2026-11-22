!     RCHRES module common
!            ACIDPH section

!     + + + PARAMETERS + + +
INCLUDE 'PMXEXI.INC'
INTEGER :: mxcons, mxgqal, mxgq2
PARAMETER(mxcons=10)
PARAMETER(mxgqal=7)
PARAMETER(mxgq2=14)

COMMON/scrtch/hydrfg, adfg, consfg, htfg, sedfg, gqfg, oxfg, nutfg, &
   plkfg, phfg, acidfg, dumz, pflag, bflag, dumy, pivl, bivl, &
   pyrend, byrend, rchpfg, rchbfg, uunits, iunits, ounits, &
   punit, bunit, messu, msgfl, rchno, rchid, delt, delt60, &
   delts, nday, ndays, lkfg, nexits, hrfg, dayfg, stfg, &
   edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, hr, MIN, ivl, &
   ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, spivl, &
   spopno, spout, spnund, dumgen, dum1, vol, vols, dum2, &
   avdep, dum3, volfp, dum4, avdfp, dum5, srovol, erovol, &
   sovol, eovol, dum6, ncons, dum7, con, dum8, cnfp, dum9, &
   cfpres, dum10, tw, dum11, twfp, dum12, rsed, ssed, dum13, &
   ssedfp, dum14, sdcf1, sdcf2, dum15, sdcf3, dum16, gqif1, &
   gqif2, tiqal, phval, roc, bio, gqif1x, rcdqfp, gqif2x, &
   rcsqfp, tiqalx, phvfp, rocfp, biofp, gqaffp, gqacfp, &
   ngqual, tempfg, phflag, roxfg, cldfg, sdfg, phytfg, lat, &
   gqadfg, gqpm2, daugfg, gdaufg, qalfg, qalgfg, gqalfg, &
   ngq3, gqid, qtyid, concid, conv, cinv, gqafxm, gqacnm, &
   tempm, phvalm, hydpm, rocm, roxpm, sdcncm, phym, cldm, &
   alph, gamm, del, lit, photpm, fact1, kcld, cfgas, biom
COMMON/scrtch/biopm, genpm, c, adpm, addcpm, litfg, lset, gqecnt, &
   gqwcnt, twat, phy, sdcnc, cld, dqal, sqal, rdqal, rsqal, &
   rrqal, gqst, dqfp, sqfp, rdfp, rsfp, rrfp, gqcf1, gqcf2, &
   gqcf3, gqcf4, gqcf5, troqal, gqcf6, gqcf7, gqcf8, gqcf9, &
   tosqal, toqal, gqcf10, gqcf11, gqadep, pdfp, ddfp, rodfp, &
   dsfp, rosfp, troqfp, sqdfp, adfp, odfp, osfp, tosfp, &
   toqfp, gqaddx, gqadwx, gqadpx, dum17, acflag, acparm, &
   numchm, numcon, numgql, acname, acecnt, acwcnt, acconc, &
   accnfp, acstor, acstfp, acinfl, acinfp, rcacix, acflx1, &
   acf1fp, acflx2, acf2fp, acflxc, acfcfp, acflxg, acfgfp, &
   acflx3, acph, acphfp, acconv, dumrch
INTEGER :: hydrfg, adfg, consfg, htfg, sedfg, gqfg, oxfg, nutfg, &
           plkfg, phfg, acidfg, dumz(2), pflag(11), bflag(11), &
           dumy(1), pivl, bivl, pyrend, byrend, rchpfg, rchbfg, &
           uunits, iunits, ounits, punit(2), bunit(2), messu, &
           msgfl, rchno, rchid(5), nday(12), ndays, lkfg, nexits, &
           hrfg, dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, &
           mon, day, hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, &
           spafp, spaknd, spivl, spopno, spout, spnund, dumgen(13), &
           volfp, avdfp, ncons, cnfp(mxcons), twfp, ssedfp(4), &
           gqif1x(mxgqal), rcdqfp(mxgqal), gqif2x(3, mxgqal), &
           rcsqfp(4, mxgqal), tiqalx(mxgqal), phvfp, rocfp, &
           biofp(mxgqal), gqaffp(mxgqal), gqacfp(mxgqal), &
           ngqual, tempfg, phflag, roxfg, cldfg, sdfg, phytfg, lat, &
           gqadfg(mxgq2), gqpm2(7, mxgqal), daugfg(mxgqal), &
           gdaufg(6), qalfg(7, mxgqal), qalgfg(mxgqal), &
           gqalfg(7), ngq3, litfg, lset, gqecnt(8), &
           gqwcnt(mxgqal), dqfp(mxgqal), sqfp(6, mxgqal), &
           rdfp(mxgqal), rsfp(12, mxgqal), rrfp(mxgqal)
INTEGER :: pdfp(mxgqal), ddfp(7, mxgqal), rodfp(mxgqal), &
           dsfp(4, mxgqal), rosfp(4, mxgqal), troqfp(mxgqal), &
           sqdfp(7, mxgqal), adfp(7, mxgqal), odfp(mxexit, mxgqal), osfp(mxexit, 3, mxgqal), &
           tosfp(mxexit, mxgqal), toqfp(mxexit, mxgqal), &
           gqaddx(mxgqal), gqadwx(mxgqal), gqadpx(mxgqal), &
           acflag(14), numchm, numcon, numgql, acname(7, 3), &
           acecnt(10), acwcnt(5), accnfp(7), acstfp(7), &
           acinfp(7), rcacix(7), acf1fp(7), acf2fp(mxexit, 7), &
           acfcfp(mxcons), acfgfp(mxgqal), acphfp
REAL :: delt, delt60, delts, avdep, srovol, erovol, &
        sovol(mxexit), eovol(mxexit), cfpres, tw, rsed(10), &
        ssed(4), sdcf1(4, 5), sdcf2(4, 5), sdcf3(mxexit, 4, 5), &
        gqif1(mxgqal, 5), gqif2(4, mxgqal, 5), tiqal(mxgqal), &
        phval, roc, bio(mxgqal), gqid(5, mxgqal), &
        qtyid(2, mxgqal), concid(mxgqal), conv(mxgqal), &
        cinv(mxgqal), gqafxm(12, mxgqal), gqacnm(12, mxgqal), &
        tempm(12), phvalm(12), hydpm(4, mxgqal), rocm(12), &
        roxpm(2, mxgqal), sdcncm(12), phym(12), cldm(12), &
        alph(18), gamm(18), del(18), lit(18, 4), &
        photpm(20, mxgqal), fact1, kcld(18), cfgas(mxgqal), &
        biom(12, mxgqal), biopm(2, mxgqal), genpm(2, mxgqal), &
        c(mxgqal, mxgqal, 6), adpm(6, 3, mxgqal), &
        addcpm(4, mxgqal), twat, phy, sdcnc, cld, dqal(mxgqal), &
        sqal(6, mxgqal), rdqal(mxgqal), rsqal(12, mxgqal), &
        rrqal(mxgqal), gqcf1(mxgqal, 5), gqcf2(7, mxgqal, 5), &
        gqcf3(mxgqal, 5), gqcf4(4, mxgqal, 5), gqcf5(4, mxgqal, 5), troqal(mxgqal)
REAL :: gqcf6(7, mxgqal, 5), gqcf7(7, mxgqal, 5), &
        gqcf8(mxexit, mxgqal, 5), gqcf9(mxexit, 3, mxgqal, 5), &
        tosqal(mxexit, mxgqal), toqal(mxexit, mxgqal), &
        gqcf10(mxgqal, 5), gqcf11(mxgqal, 5), gqadep(mxgqal), &
        acparm(7), acconc(7), acstor(7, 5), acinfl(7, 5), &
        acflx1(7, 5), acflx2(mxexit, 7, 5), acflxc(mxcons, 5), &
        acflxg(mxgqal, 5), acflx3(7, 5), acph, acconv(7)
REAL(KIND=REAL64) :: vol, vols, con(mxcons), gqst(mxgqal, 5)
INTEGER :: dum1(3765), dum2(712), dum3(110), dum4(602), &
           dum5(8088), dum6(90), dum7(370), dum8(100), dum9(553), &
           dum10(230), dum11, dum12(181), dum13(14), dum14(4), &
           dum15(8), dum16(20), dum17(2445), dumrch(31407)

EQUIVALENCE(asvec, hydrfg), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (depscr, sdcf1(1, 1)), (rosed, sdcf2(1, 1)), &
   (osed, sdcf3(1, 1, 1)), (idqal, gqif1(1, 1)), &
   (isqal, gqif2(1, 1, 1)), (gqpm1, ngqual), &
   (pdqal, gqcf1(1, 1)), (ddqal, gqcf2(1, 1, 1)), &
   (rodqal, gqcf3(1, 1)), (dsqal, gqcf4(1, 1, 1)), &
   (rosqal, gqcf5(1, 1, 1)), (sqdec, gqcf6(1, 1, 1)), &
   (adqal, gqcf7(1, 1, 1)), (odqal, gqcf8(1, 1, 1)), &
   (osqal, gqcf9(1, 1, 1, 1)), (gqaddr, gqcf10(1, 1)), (gqadwt, gqcf11(1, 1))
INTEGER :: asvec(11), UNIT(7), timfg(6), datim(5), gqpm1(8)
REAL :: depscr(4), rosed(4), osed(mxexit, 4), idqal(mxgqal), &
        isqal(4, mxgqal), pdqal(mxgqal), ddqal(7, mxgqal), &
        rodqal(mxgqal), dsqal(4, mxgqal), rosqal(4, mxgqal), &
        sqdec(7, mxgqal), adqal(7, mxgqal), &
        odqal(mxexit, mxgqal), osqal(mxexit, 3, mxgqal), gqaddr(mxgqal), gqadwt(mxgqal)

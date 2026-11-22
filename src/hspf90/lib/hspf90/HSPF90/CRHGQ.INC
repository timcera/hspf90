!     RCHRES module common
!            GQUAL section

!     + + + PARAMETERS + + +
INCLUDE 'PMXEXI.INC'
INTEGER :: mxgqal, mxgq2
PARAMETER(mxgqal=7)
PARAMETER(mxgq2=14)

COMMON/scrtch/hydrfg, adfg, consfg, htfg, sedfg, gqfg, oxfg, nutfg, &
   plkfg, phfg, acidfg, dumz, pflag, bflag, dumy, pivl, bivl, &
   pyrend, byrend, rchpfg, rchbfg, uunits, iunits, ounits, &
   punit, bunit, messu, msgfl, rchno, rchid, delt, delt60, &
   delts, nday, ndays, lkfg, nexits, hrfg, dayfg, stfg, &
   edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, hr, MIN, ivl, &
   ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, spivl, &
   spopno, spout, spnund, dumgen, dum1, prec, dum2, precfp, &
   DUM3, AUX1FG, AUX2FG, DUM4, DELTH, DUM5, LEN, STCOR, DUM6, &
   VOL, VOLS, DUM7, AVDEP, DUM8, SAREA, AVVEL, DUM9, AVDFP, &
   DUM10, SAFP, AVVFP, DUM11, SROVOL, EROVOL, SOVOL, EOVOL, &
   DUM12, CLOUD, DUM13, WIND, DUM14, CCFP, DUM15, WDFP, &
   DUM16, ELEV, DUM17, CFSAEX, DUM18, CFPRES, DUM19, TW, &
   DUM20, TWFP, DUM21, RSED, SSED, DUM22, SSEDFP, DUM23, &
   SDCF1, SDCF2, DUM24, SDCF3, DUM25, GQIF1, GQIF2, TIQAL, &
   PHVAL, ROC, BIO, GQIF1X, RCDQFP, GQIF2X, RCSQFP, TIQALX, &
   PHVFP, ROCFP, BIOFP, GQAFFP, GQACFP, NGQUAL, TEMPFG, &
   PHFLAG, ROXFG, CLDFG, SDFG, PHYTFG, LAT, GQADFG, GQPM2, &
   DAUGFG, GDAUFG, QALFG, QALGFG, GQALFG, NGQ3, GQID, QTYID

COMMON/SCRTCH/CONCID, CONV, CINV, GQAFXM, GQACNM, TEMPM, PHVALM, HYDPM, &
   ROCM, ROXPM, SDCNCM, PHYM, CLDM, ALPH, GAMM, DEL, LIT, &
   PHOTPM, FACT1, KCLD, CFGAS, BIOM, BIOPM, GENPM, C, ADPM, &
   ADDCPM, LITFG, LSET, GQECNT, GQWCNT, TWAT, PHY, SDCNC, &
   CLD, DQAL, SQAL, RDQAL, RSQAL, RRQAL, GQST, DQFP, SQFP, &
   RDFP, RSFP, RRFP, GQCF1, GQCF2, GQCF3, GQCF4, GQCF5, &
   TROQAL, GQCF6, GQCF7, GQCF8, GQCF9, TOSQAL, TOQAL, &
   GQCF10, GQCF11, GQADEP, PDFP, DDFP, RODFP, DSFP, ROSFP, &
   TROQFP, SQDFP, ADFP, ODFP, OSFP, TOSFP, TOQFP, GQADDX, &
   GQADWX, GQADPX, DUM26, REAMFG, DOPFG, DUM27, CFOREA, &
   REAKT, DUM28, TCGINV, REAK, EXPRED, EXPREV, DUM29, KOREA, &
   DUM30, PHYFG, DUM31, PHYTO, DUM32, PYFP, DUM33, PH, &
   DUMRCH

INTEGER :: hydrfg, adfg, consfg, htfg, sedfg, gqfg, oxfg, nutfg, &
           plkfg, phfg, acidfg, dumz(2), pflag(11), bflag(11), &
           dumy(1), pivl, bivl, pyrend, byrend, rchpfg, rchbfg, &
           uunits, iunits, ounits, punit(2), bunit(2), messu, &
           msgfl, rchno, rchid(5), nday(12), ndays, lkfg, nexits, &
           hrfg, dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, &
           mon, day, hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, &
           spafp, spaknd, spivl, spopno, spout, spnund, dumgen(13), &
           precfp, aux1fg, aux2fg, avdfp, safp, avvfp, ccfp, wdfp, &
           twfp, ssedfp(4), gqif1x(mxgqal), rcdqfp(mxgqal), &
           gqif2x(3, mxgqal), rcsqfp(4, mxgqal), tiqalx(mxgqal), &
           phvfp, rocfp, biofp(mxgqal), gqaffp(mxgqal), &
           gqacfp(mxgqal), ngqual, tempfg, phflag, roxfg, cldfg, &
           sdfg, phytfg, lat, gqadfg(mxgq2), gqpm2(7, mxgqal), &
           daugfg(mxgqal), gdaufg(6), qalfg(7, mxgqal), &
           qalgfg(mxgqal), gqalfg(7), ngq3, litfg, lset, &
           gqecnt(8), gqwcnt(mxgqal), dqfp(mxgqal), &
           sqfp(6, mxgqal), rdfp(mxgqal), rsfp(12, mxgqal)
INTEGER :: rrfp(mxgqal), pdfp(mxgqal), ddfp(7, mxgqal), &
           rodfp(mxgqal), dsfp(4, mxgqal), rosfp(4, mxgqal), &
           troqfp(mxgqal), sqdfp(7, mxgqal), adfp(7, mxgqal), &
           odfp(mxexit, mxgqal), osfp(mxexit, 3, mxgqal), &
           tosfp(mxexit, mxgqal), toqfp(mxexit, mxgqal), &
           gqaddx(mxgqal), gqadwx(mxgqal), gqadpx(mxgqal), reamfg, dopfg, phyfg, pyfp

REAL DELT, DELT60, DELTS, PREC, DELTH, LEN, STCOR, AVDEP, &
   SAREA, AVVEL, SROVOL, EROVOL, SOVOL(MXEXIT), &
   EOVOL(MXEXIT), CLOUD, WIND, ELEV, CFSAEX, CFPRES, TW, &
   RSED(10), SSED(4), SDCF1(4, 5), SDCF2(4, 5), &
   SDCF3(MXEXIT, 4, 5), GQIF1(MXGQAL, 5), &
   GQIF2(4, MXGQAL, 5), TIQAL(MXGQAL), PHVAL, ROC, &
   BIO(MXGQAL), GQID(5, MXGQAL), QTYID(2, MXGQAL), &
   CONCID(MXGQAL), CONV(MXGQAL), CINV(MXGQAL), &
   GQAFXM(12, MXGQAL), GQACNM(12, MXGQAL), TEMPM(12), &
   PHVALM(12), HYDPM(4, MXGQAL), ROCM(12), &
   roxpm(2, mxgqal), sdcncm(12), phym(12), cldm(12), &
   alph(18), gamm(18), del(18), lit(18, 4), &
   photpm(20, mxgqal), fact1, kcld(18), cfgas(mxgqal), &
   biom(12, mxgqal), biopm(2, mxgqal), genpm(2, mxgqal), &
   c(mxgqal, mxgqal, 6), adpm(6, 3, mxgqal), &
   addcpm(4, mxgqal), twat, phy, sdcnc, cld, dqal(mxgqal), &
   sqal(6, mxgqal), rdqal(mxgqal), rsqal(12, mxgqal), &
   RRQAL(MXGQAL), GQCF1(MXGQAL, 5), GQCF2(7, MXGQAL, 5)
REAL GQCF3(MXGQAL, 5), GQCF4(4, MXGQAL, 5), &
   GQCF5(4, MXGQAL, 5), TROQAL(MXGQAL), &
   gqcf6(7, mxgqal, 5), gqcf7(7, mxgqal, 5), &
   gqcf8(mxexit, mxgqal, 5), gqcf9(mxexit, 3, mxgqal, 5), &
   tosqal(mxexit, mxgqal), toqal(mxexit, mxgqal), &
   gqcf10(mxgqal, 5), gqcf11(mxgqal, 5), gqadep(mxgqal), &
   cforea, reakt, tcginv, reak, expred, exprev, korea, phyto, ph
REAL(KIND=REAL64) :: vol, vols, gqst(mxgqal, 5)
INTEGER :: dum1(505), dum2(207), dum3(1523), dum4(505), &
           dum5(1004), dum6(14), dum7(712), dum8(2), dum9(709), &
           dum10(2), dum11(8084), dum12(1097), dum13(2), &
           dum14(4), dum15(2), dum16(5), dum17, dum18(27), &
           dum19(230), dum20, dum21(181), dum22(14), dum23(4), &
           dum24(8), dum25(20), dum26(23), dum27(4), dum28(6), &
           dum29(29), dum30(1319), dum31(229), dum32(33), dum33(670), dumrch(32089)

EQUIVALENCE(asvec, hydrfg), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (depscr, sdcf1(1, 1)), (rosed, sdcf2(1, 1)), &
   (osed, sdcf3(1, 1, 1)), (idqal, gqif1(1, 1)), &
   (isqal, gqif2(1, 1, 1)), (gqpm1, ngqual), &
   (pdqal, gqcf1(1, 1)), (ddqal, gqcf2(1, 1, 1)), &
   (rodqal, gqcf3(1, 1)), (dsqal, gqcf4(1, 1, 1)), &
   (rosqal, gqcf5(1, 1, 1)), (sqdec, gqcf6(1, 1, 1)), &
   (adqal, gqcf7(1, 1, 1)), (odqal, gqcf8(1, 1, 1)), &
   (osqal, gqcf9(1, 1, 1, 1)), (gqaddr, gqcf10(1, 1)), &
   (gqadwt, gqcf11(1, 1)), (oxpm1, reamfg)
EQUIVALENCE(oxpm4, tcginv)
INTEGER :: asvec(11), UNIT(7), timfg(6), datim(5), gqpm1(8), oxpm1
REAL :: depscr(4), rosed(4), osed(mxexit, 4), idqal(mxgqal), &
        isqal(4, mxgqal), pdqal(mxgqal), ddqal(7, mxgqal), &
        rodqal(mxgqal), dsqal(4, mxgqal), rosqal(4, mxgqal), &
        sqdec(7, mxgqal), adqal(7, mxgqal), &
        odqal(mxexit, mxgqal), osqal(mxexit, 3, mxgqal), &
        gqaddr(mxgqal), gqadwt(mxgqal), oxpm4(4)

!     RCHRES module common
!            HYDR section

!     + + + PARAMETERS + + +
INCLUDE 'PMXEXI.INC'
INCLUDE 'PHCAT.INC'

COMMON/scrtch/hydrfg, adfg, consfg, htfg, sedfg, gqfg, oxfg, nutfg, &
   plkfg, phfg, acidfg, dumz, pflag, bflag, dumy, pivl, bivl, &
   pyrend, byrend, rchpfg, rchbfg, uunits, iunits, ounits, &
   punit, bunit, messu, msgfl, rchno, rchid, delt, delt60, &
   delts, nday, ndays, lkfg, nexits, hrfg, dayfg, stfg, &
   edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, hr, MIN, ivl, &
   ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, spivl, &
   spopno, spout, spnund, dumgen, hyif, hyifc, prec, potev, &
   ivolfp, rcvfp, civlfp, rccvfp, precfp, pevfp, colind, &
   outdgt, cotdgt, corel, colifp, odgtfp, codgtx, ncats, &
   vconfg, aux1fg, aux2fg, aux3fg, odfvfg, odgtfg, funct, &
   vzerpt, nrows, ncols, nodfv, nodgt, irexit, cprec, cevap, &
   cfvol, ncogt, cprecc, cevapc, cevapp, cfvolc, cfvolp, &
   cogtc, cogte, cprecf, cfvolf, cevapf, cogtp, ks, coks, &
   facta1, convfm, delth, db50, akappa, gam, grav, rchtab, &
   LEN, stcor, slope, dumirr, irminv, rowpt, hywcnt, hyecnt, &
   dwhead, vol, vols, prevol, rirwdl, cvol, cdfvol, dep, &
   stage, avdep, twid, hrad, sarea, avvel, avsect, ustar, &
   tau, ro, ros, cro, convf, volfp, cvolfp, cdfvfp, depfp
COMMON/scrtch/stagfp, avdfp, twidfp, hradfp, safp, avvfp, avsfp, ustfp, &
   taufp, rofp, crofp, o, os, co, ofp, cofp, hycf1, hycf1c, &
   prsfp, vevfp, rovfp, crovfp, hycf2, hycf2c, ovfp, covfp, &
   hyircf, rirdmx, rirshx, dwunit, dts, nnode, ncond, nweir, &
   norif, nodex, nelev, ndmax, ndinit, ndsurc, nponda, &
   nlocin, nqin, ivoldw, previn, previ2, idwfp, idwwq, &
   prevwq, prevw2, idwqfp, rodwwq, rowqfp, cnode1, cnode2, &
   clenth, cmann, coff1, coff2, cq0, cshape, cgeom1, cgeom2, &
   cgeom3, cgeom4, cqic, wnode1, wnode2, wtype, woff, wcd, &
   wflap, wec, wcd2, wshape, wgeom1, wgeom2, wgeom3, wgeom4, &
   dumdww, onode1, onode2, otype, ooff, ocd, oflap, orat, &
   oshape, ogeom1, ogeom2, ogeom3, ogeom4, dumdwo, dumdwq, &
   dwwqfg, dwwqnm, dwwqun, dwdeca, ndwqin, dumrch
INTEGER :: hydrfg, adfg, consfg, htfg, sedfg, gqfg, oxfg, nutfg, &
           plkfg, phfg, acidfg, dumz(2), pflag(11), bflag(11), &
           dumy(1), pivl, bivl, pyrend, byrend, rchpfg, rchbfg, &
           uunits, iunits, ounits, punit(2), bunit(2), messu, &
           msgfl, rchno, rchid(5), nday(12), ndays, lkfg, nexits, &
           hrfg, dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, &
           mon, day, hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, &
           spafp, spaknd, spivl, spopno, spout, spnund, dumgen(13), &
           ivolfp, rcvfp, civlfp(mxcat), rccvfp(mxcat), precfp, &
           pevfp, colifp(mxexit), odgtfp(mxexit), &
           codgtx(mxexit, mxcat), ncats, vconfg, aux1fg, aux2fg, &
           aux3fg, odfvfg(mxexit), odgtfg(mxexit), &
           funct(mxexit), vzerpt, nrows, ncols, nodfv, nodgt, &
           irexit, cprec, cevap, cfvol(mxexit), ncogt, &
           cprecc(mxcusr), cevapc(mxcusr), cevapp(mxcusr), &
           cfvolc(mxcusr, mxexit), cfvolp(mxcusr, mxexit), &
           cogtc(mxcusr), cogte(mxcusr), dumirr, rowpt, &
           hywcnt(2), hyecnt(6), dwhead, volfp, cvolfp(mxcat)
INTEGER :: cdfvfp(mxexit, mxcat), depfp, stagfp, avdfp, twidfp, &
           hradfp, safp, avvfp, avsfp, ustfp, taufp, rofp, &
           crofp(mxcat), ofp(mxexit), cofp(mxexit, mxcat), prsfp, &
           vevfp, rovfp, crovfp(mxcat), ovfp(mxexit), &
           covfp(mxexit, mxcat), rirdmx, rirshx, dwunit, dts, &
           nnode, ncond, nweir, norif, idwfp(100), idwqfp(100), &
           rowqfp, cnode1(100), cnode2(100), cshape(100), &
           wnode1(10), wnode2(10), wtype(10), wflap(10), wec(10), &
           wshape(10), dumdww(20), onode1(10), onode2(10), &
           otype(10), oflap(10), oshape(10), dumdwo(20), dumdwq, dwwqfg
REAL :: delt, delt60, delts, hyif(5), hyifc(mxcat, 5), prec, &
        potev(5), colind(mxexit), outdgt(mxexit), &
        cotdgt(mxexit, mxcat), corel(mxexit, mxcat), &
        cprecf(mxcusr), cfvolf(mxcusr, mxexit), &
        cevapf(mxcusr), cogtp(mxcusr), ks, coks, facta1, &
        convfm(12), delth, db50, akappa, gam, grav, &
        rchtab(1000), LEN, stcor, slope, cdfvol(mxexit, mxcat), &
        dep, stage, avdep, twid, hrad, sarea, avvel, avsect, &
        ustar, tau, ro, ros, cro(mxcat), convf, o(mxexit), &
        os(mxexit), co(mxexit, mxcat), hycf1(3, 5), hycf1c(mxcat, 5), hycf2(mxexit, 5), &
        hycf2c(mxexit, mxcat, 5), hyircf(2, 5), nodex(100), &
        nelev(100), ndmax(100), ndinit(100), ndsurc(100), &
        nponda(100), nlocin(100), nqin(100), ivoldw(100), &
        previn(100), previ2(100), idwwq(100), prevwq(100), &
        prevw2(100), rodwwq, clenth(100), cmann(100), &
        coff1(100), coff2(100), cq0(100), cgeom1(100), &
        cgeom2(100), cgeom3(100), cgeom4(100), cqic(100)
REAL :: woff(10), wcd(10), wcd2(10), wgeom1(10), wgeom2(10), &
        wgeom3(10), wgeom4(10), ooff(10), ocd(10), orat(10), &
        ogeom1(10), ogeom2(10), ogeom3(10), ogeom4(10), &
        dwwqnm(2), dwwqun, dwdeca, ndwqin(100)
REAL(KIND=REAL64) :: irminv, vol, vols, prevol(4), rirwdl, cvol(mxcat)
INTEGER :: dumrch(40606)

EQUIVALENCE(asvec, hydrfg), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (ivol, hyif(1)), (civol, hyifc(1, 1)), &
   (hypm1, vconfg), (categ, cprec), (volume, vol), &
   (hyst, dep), (roflo, ro), (hystx, depfp), (oflo, o(1)), &
   (prsupy, hycf1(1, 1)), (volev, hycf1(2, 1)), &
   (rovol, hycf1(3, 1)), (crovol, hycf1c(1, 1)), (hycf1x, prsfp), (ovol, hycf2(1, 1)), &
   (covol, hycf2c(1, 1, 1)), (rirdem, hyircf(1, 1)), (rirsht, hyircf(2, 1))
INTEGER :: asvec(11), UNIT(7), timfg(6), datim(5), hypm1(19), &
           categ(8), hystx(5), hycf1x(3)
REAL :: ivol, civol(mxcat), hyst(5), roflo(2), oflo(mxexit, 2), &
        prsupy, volev, rovol, crovol(mxcat), ovol(mxexit), &
        covol(mxexit, mxcat), rirdem, rirsht
REAL(KIND=REAL64) :: volume(2)

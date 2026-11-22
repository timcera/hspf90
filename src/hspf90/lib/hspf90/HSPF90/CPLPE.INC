!     PERLND module common
!            PEST section
COMMON/scrtch/airtfg, snowfg, pwatfg, sedfg, pstfg, pwgfg, pqalfg, &
   mstlfg, pestfg, nitrfg, phosfg, tracfg, agfg, pflag, &
   bflag, pivl, bivl, pyrend, byrend, perpfg, perbfg, &
   uunits, iunits, ounits, punit, bunit, messu, msgfl, lsno, &
   lsid, delt, delt60, delt5, nday, ndays, dumw, hrfg, dayfg, &
   stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, hr, &
   MIN, ivl, ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, &
   spivl, spopno, spout, spnund, dumgen, dum1, precfp, dum2, &
   snif, dum3, soild, slme, slsm, ulsm, llsm, alsm, dum4, &
   sosed, dum5, sosdfp, dum6, sltmp, ultmp, lgtmp, dum7, &
   sltfp, ultfp, lgtfp, dum8, mst, frac, mstfp, fracfp, &
   pssif, sdpsif, lipssx, lisdpx, peaffp, peacfp, npst, &
   itmxps, adopfg, peadfg, peafxm, peacnm, gpspm, spspm, &
   upspm, lpspm, apspm, aggtfg, pswcnt, psecnt, scvfg, &
   ucvfg, lcvfg, acvfg, sps, ups, ips, lps, aps, tps, tpst, &
   totps, sxjct, uxjct, lxjct, axjct, sxst, uxst, lxst, axst, &
   spsfp, upsfp, ipsfp, lpsfp, apsfp, tpsfp, tpesfp, tpstfp, &
   pscfx1, pscfx2, pscfx3, pscfx4, sosdps, sopest, popst, &
   topst, pscfx5, pscfx6, peadep, sdpsfp, tspssx, sspssx
COMMON/scrtch/sdegfp, udegfp, ldegfp, adegfp, tdegfp, osdpsx, sopsfp, &
   popsfp, topsfp, peaddx, peadwx, peadpx, dumper
INTEGER :: airtfg, snowfg, pwatfg, sedfg, pstfg, pwgfg, pqalfg, &
           mstlfg, pestfg, nitrfg, phosfg, tracfg, agfg, pflag(12), &
           bflag(12), pivl, bivl, pyrend, byrend, perpfg, perbfg, &
           uunits, iunits, ounits, punit(2), bunit(2), messu, &
           msgfl, lsno, lsid(5), nday(12), ndays, dumw(2), hrfg, &
           dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, &
           hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, &
           spivl, spopno, spout, spnund, dumgen(13), precfp, &
           sosdfp, sltfp, ultfp, lgtfp, mstfp(5), fracfp(8), &
           lipssx(5, 3), lisdpx(2, 3), peaffp(3, 3), peacfp(3, 3), &
           npst, itmxps(3), adopfg(3), peadfg(18), aggtfg, &
           pswcnt(6), psecnt(1), scvfg(3), ucvfg(3), lcvfg(3), &
           acvfg(3), spsfp(3, 3), upsfp(3, 3), ipsfp(3), &
           lpsfp(3, 3), apsfp(3, 3), tpsfp(3, 3), tpesfp(5, 3), &
           tpstfp(3), sdpsfp(2, 3), tspssx(5, 3), sspssx(3, 3), &
           sdegfp(3), udegfp(3), ldegfp(3), adegfp(3), tdegfp(3), &
           osdpsx(3), sopsfp(3), popsfp(3), topsfp(3), peaddx(3, 3), peadwx(3, 3), peadpx(3, 3)
REAL :: delt, delt60, delt5, snif(5), soild(4), slme, slsm, ulsm, &
        llsm, alsm, sosed, sltmp, ultmp, lgtmp, mst(5), frac(8), &
        pssif(5, 3, 5), sdpsif(2, 3, 5), peafxm(12, 3, 3), &
        peacnm(12, 3, 3), gpspm(8, 3), spspm(8, 3), upspm(8, 3), &
        lpspm(8, 3), apspm(8, 3), sps(3, 3), ups(3, 3), ips(3), &
        lps(3, 3), aps(3, 3), tps(3, 3), tpst(5, 3), totps(3, 5), &
        sxjct(3), uxjct(3), lxjct(3), axjct(3), sxst(3), &
        uxst(3), lxst(3), axst(3), pscfx1(2, 3, 5), &
        pscfx2(5, 3, 5), pscfx3(3, 3, 5), pscfx4(5, 3, 5), &
        sosdps(3), sopest(3), popst(3), topst(3), pscfx5(3, 3, 5), pscfx6(3, 3, 5), peadep(3, 3)
INTEGER :: dum1(3), dum2(28), dum3(662), dum4(520), dum5(12), &
           dum6(79), dum7(8), dum8(2186), dumper(13228)

EQUIVALENCE(asvec, airtfg), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (prec, snif), (soilm, slme), &
   (lipss, pssif(1, 1, 1)), (lisdps, sdpsif(1, 1, 1)), &
   (psflag, npst), (totpst, totps(1, 1)), &
   (sdps, pscfx1(1, 1, 1)), (tspss, pscfx2(1, 1, 1)), &
   (sspss, pscfx3(1, 1, 1)), (degps, pscfx4(1, 1, 1)), &
   (peaddr, pscfx5(1, 1, 1)), (peadwt, pscfx6(1, 1, 1))
INTEGER :: asvec(12), UNIT(7), timfg(6), datim(5), psflag(7)
REAL :: prec, soilm(5), lipss(5, 3), lisdps(2, 3), totpst(3), &
        sdps(2, 3), tspss(5, 3), sspss(3, 3), degps(5, 3), peaddr(3, 3), peadwt(3, 3)

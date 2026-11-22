!     PERLND module common
!            PHOS section
COMMON/scrtch/airtfg, snowfg, pwatfg, sedfg, pstfg, pwgfg, pqalfg, &
   mstlfg, pestfg, nitrfg, phosfg, tracfg, agfg, pflag, &
   bflag, pivl, bivl, pyrend, byrend, perpfg, perbfg, &
   uunits, iunits, ounits, punit, bunit, messu, msgfl, lsno, &
   lsid, delt, delt60, delt5, nday, ndays, dumw, hrfg, dayfg, &
   stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, hr, &
   MIN, ivl, ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, &
   spivl, spopno, spout, spnund, dumgen, dum1, precfp, dum2, &
   snif, dum3, ncrp, crpdat, dum4, soild, slme, slsm, ulsm, &
   llsm, alsm, wiltpt, dum5, surs, uzs, dum6, lzs, agws, dum7, &
   sosed, dum8, sosdfp, dum9, sltmp, ultmp, lgtmp, dum10, &
   sltfp, ultfp, lgtfp, dum11, mst, frac, mstfp, fracfp, &
   dum12, aggtfg, pswcnt, dum13, nuptfg, dum14, crpday, &
   crpfrc, dum15, phoif, phoifx, pholif, psdif, lip4sx, &
   lisdpx, phaffp, phacfp, vputfg, forpfg, itmaxp, bnump, &
   cnump, puptfg, phadfg, puptgt, pmxrat, phafxm, phacnm, &
   skplpm, ukplpm, lkplpm, akplpm, puptfm, spuptm, upuptm, &
   lpuptm, apuptm, gppm, sppm, uppm, lppm, appm, bivlp, &
   civlp, pwcnt, pecnt, sp, up, ip, lp, ap, tp, tpho, totp
COMMON/scrtch/spdfc, updfc, lpdfc, apdfc, tpdfc, spfp, upfp, ipfp, lpfp, &
   apfp, tpfp, tphfp, tphofp, pdfctx, skplp, ukplp, lkplp, &
   akplp, spuptg, upuptg, lpuptg, apuptg, puptgx, spputg, &
   upputg, lpputg, apputg, sprxf, uprxf, lprxf, aprxf, &
   pcfx1, pcfx2, pcfx3, pcfx4, pcfx5, sosedp, pophos, pcfx6, &
   pcfx7, phadep, sdpfp, tsp4sx, ssp4sx, p4imbx, orpmnx, &
   osdpfp, popfp, phaddx, phadwx, phadpx, dumper
INTEGER :: airtfg, snowfg, pwatfg, sedfg, pstfg, pwgfg, pqalfg, &
           mstlfg, pestfg, nitrfg, phosfg, tracfg, agfg, pflag(12), &
           bflag(12), pivl, bivl, pyrend, byrend, perpfg, perbfg, &
           uunits, iunits, ounits, punit(2), bunit(2), messu, &
           msgfl, lsno, lsid(5), nday(12), ndays, dumw(2), hrfg, &
           dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, &
           hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, &
           spivl, spopno, spout, spnund, dumgen(13), precfp, ncrp, &
           crpdat(4, 3), sosdfp, sltfp, ultfp, lgtfp, mstfp(5), &
           fracfp(8), aggtfg, pswcnt(6), nuptfg, crpday(13, 3), &
           phoifx(3), lip4sx(5), lisdpx(2), phaffp(2, 2), &
           phacfp(2, 2), vputfg, forpfg, itmaxp, bnump, cnump, &
           puptfg, phadfg(8), bivlp, civlp, pwcnt(7), pecnt(1), &
           spfp(4), upfp(4), ipfp, lpfp(4), apfp(4), tpfp(4), &
           tphfp(5), tphofp, pdfctx(5), puptgx(4), sdpfp(2), &
           tsp4sx(5), ssp4sx(3), p4imbx(5), orpmnx(5), osdpfp, &
           popfp, phaddx(2, 2), phadwx(2, 2), phadpx(2, 2)
REAL :: delt, delt60, delt5, snif(5), soild(4), slme, slsm, ulsm, &
        llsm, alsm, wiltpt(4), surs, uzs, lzs, agws, sosed, sltmp, &
        ultmp, lgtmp, mst(5), frac(8), crpfrc(13, 3), &
        phoif(3, 5), pholif(5, 5), psdif(2, 5), puptgt, pmxrat, &
        phafxm(12, 2, 2), phacnm(12, 2, 2), skplpm(12), &
        ukplpm(12), lkplpm(12), akplpm(12), puptfm(12), &
        spuptm(12), upuptm(12), lpuptm(12), apuptm(12), &
        gppm(6), sppm(8), uppm(8), lppm(8), appm(8), sp(4), &
        up(4), ip, lp(4), ap(4), tp(4), tpho(5), totp(5), spdfc, &
        updfc, lpdfc, apdfc, tpdfc, skplp, ukplp, lkplp, akplp, &
        spuptg, upuptg, lpuptg, apuptg, spputg, upputg, lpputg, &
        apputg, sprxf(5), uprxf(5), lprxf(5), aprxf(5), &
        pcfx1(2, 5), pcfx2(5, 5), pcfx3(3, 5), pcfx4(5, 5), &
        pcfx5(5, 5), sosedp, pophos, pcfx6(2, 2, 5), pcfx7(2, 2, 5), phadep(2, 2)
INTEGER :: dum1(3), dum2(28), dum3(249), dum4(400), dum5(114), &
           dum6, dum7(397), dum8(12), dum9(79), dum10(8), &
           dum11(2186), dum12(505), dum13(780), dum14(16), dum15(1700), dumper(10634)

EQUIVALENCE(asvec, airtfg), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (prec, snif), (soilm, slme), &
   (lip4s, pholif(1, 1)), (lisedp, psdif(1, 1)), &
   (phofg, vputfg), (pyldpm, puptgt), (totpho, totp(1)), &
   (pdfct, spdfc), (kplp, skplp), (puptg, spuptg), &
   (sedp, pcfx1(1, 1)), (tsp4s, pcfx2(1, 1)), &
   (ssp4s, pcfx3(1, 1)), (p4imb, pcfx4(1, 1)), &
   (orpmn, pcfx5(1, 1)), (phaddr, pcfx6(1, 1, 1)), (phadwt, pcfx7(1, 1, 1))
INTEGER :: asvec(12), UNIT(7), timfg(6), datim(5), phofg(6)
REAL :: prec, soilm(5), lip4s(5), lisedp(2), pyldpm(2), totpho, &
        pdfct(5), kplp(4), puptg(4), sedp(2), tsp4s(5), &
        ssp4s(3), p4imb(5), orpmn(5), phaddr(2, 2), phadwt(2, 2)

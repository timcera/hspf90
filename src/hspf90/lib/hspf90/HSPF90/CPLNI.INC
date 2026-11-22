!     PERLND module common
!            NITR section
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
   dum12, aggtfg, pswcnt, dum13, nitif, nitifx, nitlif, &
   nsdif, liamsx, lino3x, lislnx, lisrnx, lisdnx, niaffp, &
   niacfp, vnutfg, forafg, itmaxa, bnumn, cnumn, nuptfg, &
   fixnfg, amvofg, alpnfg, vnprfg, niadfg, crpday, crpfrc, &
   nuptgt, nmxrat, niafxm, niacnm, skplnm, ukplnm, lkplnm, &
   akplnm, skrbnm, ukrbnm, lkrbnm, akrbnm, kranm, skrlnm, &
   ukrlnm, bnprfm, lnprfm, skunim, ukunim, lkunim, akunim
COMMON/scrtch/skuamm, ukuamm, lkuamm, akuamm, skinim, ukinim, lkinim, &
   akinim, skiamm, ukiamm, lkiamm, akiamm, nuptfm, snuptm, &
   unuptm, lnuptm, anuptm, gnpm, snpm, unpm, lnpm, anpm, &
   sornpm, uornpm, lornpm, aornpm, scsatn, ucsatn, lcsatn, &
   acsatn, sanufm, uanufm, lanufm, aanufm, skvol, ukvol, &
   lkvol, akvol, thvol, trfvol, bivln, civln, nwcnt, necnt, &
   agpltn, littrn, sn, un, in, ln, an, tn, tnit, totn, sndfc, &
   undfc, lndfc, andfc, tndfc, agplnx, litrnx, snfp, unfp, &
   infp, lnfp, anfp, tnfp, tntfp, tnitfp, ndfctx, skpln, &
   ukpln, lkpln, akpln, kretbn, kretan, sksatn, uksatn, &
   lksatn, aksatn, snuptg, unuptg, lnuptg, anuptg, nuptgx, &
   spnutg, upnutg, lpnutg, apnutg, anutf, snrxf, unrxf, &
   lnrxf, anrxf, ncfx1, ncfx2, ncfx3, ncfx4, ncfx5, ncfx6, &
   ncfx7, ncfx8, ncfx9, ncfx10, ncfx11, ncfx12, niadep, &
   ncfx13, ncfx14, ncfx15, ncfx16, ncfx17, ncfx18, ncfx19, &
   ncfx20, ncfx21, ncfx22, ncfx23, ncfx24, ncfx25, ncfx26, &
   ncfx27, ncfx28, sosedn, pono3, ponh4, poorn, ponitr, &
   sdnfp, tsamsx, ssamsx, tsno3x, ssno3x, denifx, tdnifp
COMMON/scrtch/amnitx, amimbx, ornmnx, niaddx, niadwx, niadpx, nfixfp, &
   tsslnx, ssslnx, tssrnx, sssrnx, niimbx, amvolx, rfronx, &
   niupax, amupax, niupbx, amupbx, rtagnx, rtllnx, rtrlnx, &
   rtlbnx, rtrbnx, osdnfp, ponifp, poamfp, poonfp, ponfp, dumper
INTEGER :: airtfg, snowfg, pwatfg, sedfg, pstfg, pwgfg, pqalfg, &
           mstlfg, pestfg, nitrfg, phosfg, tracfg, agfg, pflag(12), &
           bflag(12), pivl, bivl, pyrend, byrend, perpfg, perbfg, &
           uunits, iunits, ounits, punit(2), bunit(2), messu, &
           msgfl, lsno, lsid(5), nday(12), ndays, dumw(2), hrfg, &
           dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, &
           hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, &
           spivl, spopno, spout, spnund, dumgen(13), precfp, ncrp, &
           crpdat(4, 3), sosdfp, sltfp, ultfp, lgtfp, mstfp(5), &
           fracfp(8), aggtfg, pswcnt(6), nitifx(4), liamsx(5), &
           lino3x(5), lislnx(5), lisrnx(5), lisdnx(3), &
           niaffp(3, 2), niacfp(3, 2), vnutfg, forafg, itmaxa, &
           bnumn, cnumn, nuptfg, fixnfg, amvofg, alpnfg, vnprfg, &
           niadfg(12), crpday(13, 3), bivln, civln, nwcnt(8), &
           necnt(1), agplnx, litrnx, snfp(8), unfp(8), infp(4), &
           lnfp(8), anfp(8), tnfp(8), tntfp(5), tnitfp, ndfctx(5), &
           nuptgx(4), sdnfp(3), tsamsx(5), ssamsx(3), tsno3x(5), &
           ssno3x(3), denifx(5), tdnifp, amnitx(5), amimbx(5)
INTEGER :: ornmnx(5), niaddx(3, 2), niadwx(3, 2), niadpx(3, 2), &
           nfixfp(5), tsslnx(5), ssslnx(3), tssrnx(5), sssrnx(3), &
           niimbx(5), amvolx(5), rfronx(5), niupax(5), amupax(5), &
           niupbx(5), amupbx(5), rtagnx, rtllnx(3), rtrlnx(3), &
           rtlbnx(5), rtrbnx(5), osdnfp, ponifp, poamfp, poonfp, ponfp
REAL :: delt, delt60, delt5, snif(5), soild(4), slme, slsm, ulsm, &
        llsm, alsm, wiltpt(4), surs, uzs, lzs, agws, sosed, sltmp, &
        ultmp, lgtmp, mst(5), frac(8), nitif(4, 5), &
        nitlif(5, 4, 5), nsdif(3, 5), crpfrc(13, 3), nuptgt, &
        nmxrat, niafxm(12, 3, 2), niacnm(12, 3, 2), skplnm(12), &
        ukplnm(12), lkplnm(12), akplnm(12), skrbnm(12), &
        ukrbnm(12), lkrbnm(12), akrbnm(12), kranm(12), &
        skrlnm(12), ukrlnm(12), bnprfm(12), lnprfm(12), &
        skunim(12), ukunim(12), lkunim(12), akunim(12), &
        skuamm(12), ukuamm(12), lkuamm(12), akuamm(12), &
        skinim(12), ukinim(12), lkinim(12), akinim(12), &
        skiamm(12), ukiamm(12), lkiamm(12), akiamm(12), &
        nuptfm(12), snuptm(12), unuptm(12), lnuptm(12), &
        anuptm(12), gnpm(11), snpm(11), unpm(11), lnpm(11), &
        anpm(11), sornpm(4), uornpm(4), lornpm(4), aornpm(4), &
        scsatn(4), ucsatn(4), lcsatn(4), acsatn(4), &
        sanufm(12), uanufm(12), lanufm(12), aanufm(12), skvol, &
        ukvol, lkvol, akvol, thvol, trfvol, agpltn, littrn
REAL :: sn(8), un(8), in(4), ln(8), an(8), tn(8), tnit(5), &
        totn(5), sndfc, undfc, lndfc, andfc, tndfc, skpln, ukpln, &
        lkpln, akpln, kretbn(5), kretan(4), sksatn(4), &
        uksatn(4), lksatn(4), aksatn(4), snuptg, unuptg, &
        lnuptg, anuptg, spnutg, upnutg, lpnutg, apnutg, &
        anutf(4), snrxf(16), unrxf(16), lnrxf(16), anrxf(16), &
        ncfx1(3, 5), ncfx2(5, 5), ncfx3(3, 5), ncfx4(5, 5), &
        ncfx5(3, 5), ncfx6(5, 5), ncfx7(5, 5), ncfx8(5, 5), &
        ncfx9(5, 5), ncfx10(3, 2, 5), ncfx11(3, 2, 5), &
        ncfx12(5, 5), niadep(3, 2), ncfx13(5, 5), ncfx14(3, 5), &
        ncfx15(5, 5), ncfx16(3, 5), ncfx17(5, 5), ncfx18(5, 5), &
        ncfx19(5, 5), ncfx20(5, 5), ncfx21(5, 5), ncfx22(5, 5), &
        ncfx23(5, 5), ncfx24(1, 5), ncfx25(3, 5), ncfx26(3, 5), &
        ncfx27(5, 5), ncfx28(5, 5), sosedn, pono3, ponh4, poorn, ponitr
INTEGER :: dum1(3), dum2(28), dum3(249), dum4(400), dum5(114), &
           dum6, dum7(397), dum8(12), dum9(79), dum10(8), &
           dum11(2186), dum12(505), dum13(601), dumper(11254)

EQUIVALENCE(asvec, airtfg), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (prec, snif), (soilm, slme), &
   (liams, nitlif(1, 1, 1)), (lino3, nitlif(1, 2, 1)), &
   (lisln, nitlif(1, 3, 1)), (lisrn, nitlif(1, 4, 1)), &
   (lisedn, nsdif(1, 1)), (nitfg, vnutfg), &
   (nyldpm, nuptgt), (amvopm, skvol), (totnit, totn(1)), &
   (ndfct, sndfc), (kpln, skpln), (nuptg, snuptg), &
   (sedn, ncfx1(1, 1)), (tsams, ncfx2(1, 1)), &
   (ssams, ncfx3(1, 1)), (tsno3, ncfx4(1, 1)), (ssno3, ncfx5(1, 1)), (denif, ncfx6(1, 1))
EQUIVALENCE(amnit, ncfx7(1, 1)), (amimb, ncfx8(1, 1)), &
   (ornmn, ncfx9(1, 1)), (niaddr, ncfx10(1, 1, 1)), &
   (niadwt, ncfx11(1, 1, 1)), (nfixfx, ncfx12(1, 1)), &
   (tssln, ncfx13(1, 1)), (sssln, ncfx14(1, 1)), &
   (tssrn, ncfx15(1, 1)), (sssrn, ncfx16(1, 1)), &
   (niimb, ncfx17(1, 1)), (amvol, ncfx18(1, 1)), &
   (refron, ncfx19(1, 1)), (niupa, ncfx20(1, 1)), &
   (amupa, ncfx21(1, 1)), (niupb, ncfx22(1, 1)), &
   (amupb, ncfx23(1, 1)), (retagn, ncfx24(1, 1)), &
   (rtlln, ncfx25(1, 1)), (rtrln, ncfx26(1, 1))
EQUIVALENCE(rtlbn, ncfx27(1, 1)), (rtrbn, ncfx28(1, 1))
INTEGER :: asvec(12), UNIT(7), timfg(6), datim(5), nitfg(10)
REAL :: prec, soilm(5), liams(5), lino3(5), lisln(5), lisrn(5), &
        lisedn(3), nyldpm(2), amvopm(6), totnit, ndfct(5), &
        kpln(4), nuptg(4), sedn(3), tsams(5), ssams(3), &
        tsno3(5), ssno3(3), denif(5), amnit(5), amimb(5), &
        ornmn(5), niaddr(3, 2), niadwt(3, 2), nfixfx(5), &
        tssln(5), sssln(3), tssrn(5), sssrn(3), niimb(5), &
        amvol(5), refron(5), niupa(5), amupa(5), niupb(5), &
        amupb(5), retagn, rtlln(3), rtrln(3), rtlbn(5), rtrbn(5)

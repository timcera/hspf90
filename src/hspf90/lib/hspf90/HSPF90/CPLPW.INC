!     PERLND module common
!            PWATER section
COMMON/scrtch/airtfg, snowfg, pwatfg, sedfg, pstfg, pwgfg, pqalfg, &
   mstlfg, pestfg, nitrfg, phosfg, tracfg, agfg, pflag, &
   bflag, pivl, bivl, pyrend, byrend, perpfg, perbfg, &
   uunits, iunits, ounits, punit, bunit, messu, msgfl, lsno, &
   lsid, delt, delt60, delt5, nday, ndays, dumw, hrfg, dayfg, &
   stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, hr, &
   MIN, ivl, ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, &
   spivl, spopno, spout, spnund, dumgen, dum1, preca, dum2, &
   precfp, dum3, airtmp, dum4, airtfp, dum5, icefg, dum6, &
   melev, dum7, packi, dum8, snocov, dum9, pifp, dum10, &
   snocfp, dum11, sncf1, dum12, rainf, dum13, wyfp, dum14, &
   rnffp, pwif, petinp, slifp, ulifp, ilifp, llifp, alifp, &
   petifp, cepcfp, uzsnfp, nsurfp, infwfp, ircfp, lzemfp, &
   pirif, irrifp, csnofg, rtopfg, uzfg, vcsfg, vuzfg, vnnfg, &
   vifwfg, vircfg, vlefg, iffcfg, hwtfg, irrgfg, ifrdfg, &
   ncanpy, cannam, nsrows, nscols, ncrp, crpdat, nsked, &
   szonfg, vcrdfg, vawdfg, iropfg, irdate, irdura, irchno, &
   irosvk, forest, lzsn, infilt, lsur, slsur, kvary, kgw, &
   petmax, petmin, infexp, infild, deepfr, basetp, agwetp
COMMON/scrtch/fzg, fzgl, belv, gwdatm, pcw, pgw, upgw, srrc, srexp, &
   ifwsc, delta, uelfac, lelfac, selv, uelv, lelv, ulgws, &
   llgws, bgws, cepscm, uzsnm, nsurm, intfwm, uzra, intgrl, &
   ircm, lzetpm, surtab, soild, slme, slsm, ulsm, llsm, alsm, &
   wiltpt, fdcap, awc, crpstg, crpawd, crprdp, irafac, &
   ireff, arzi, wiltp, fldcap, crdep, irawd, capris, crdepm, &
   irawdm, irrate, irrsrc, irrtgt, smsfg, fsmsfg, pwwcnt, &
   pwecnt, ceps, surs, uzs, ifws, lzs, agws, gwvs, tgws, gwel, &
   inffac, petadj, pwst4, cepsc, uzsn, nsur, intfw, irc, &
   lzetp, surss, src, dec, ifwk1, ifwk2, lzfrac, rlzrat, &
   rparm, rzwsc, rzws, persfp, cepsfp, ssfp, uzsfp, isfp, &
   lzsfp, agwsfp, tgwsfp, gwelfp, gwvsfp, infcfp, petafp, &
   rpmfp, rzwsfp, pwcf1, pwcf3, pwcf5, pwcf7, cepo, suri, &
   irrcf1, irrcf2, irrcf3, supyfp, sofp, iofp, aofp, pofp, &
   igifp, petfp, cefp, cetfp, cestfp, cepofp, sefp, uefp, &
   lzetfp, aefp, basefp, taetfp, iifp, uzifp, inffp, pcfp, &
   lzifp, aifp, surifp, irdmfp, irshfp, irdrfp, irapfp, dum15, lgtmp, dum16, lgtfp, dumper
INTEGER :: airtfg, snowfg, pwatfg, sedfg, pstfg, pwgfg, pqalfg, &
           mstlfg, pestfg, nitrfg, phosfg, tracfg, agfg, pflag(12), &
           bflag(12), pivl, bivl, pyrend, byrend, perpfg, perbfg, &
           uunits, iunits, ounits, punit(2), bunit(2), messu, &
           msgfl, lsno, lsid(5), nday(12), ndays, dumw(2), hrfg, &
           dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, &
           hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, &
           spivl, spopno, spout, spnund, dumgen(13), precfp, &
           airtfp, icefg, pifp, snocfp, wyfp, rnffp, slifp, ulifp, &
           ilifp, llifp, alifp, petifp, cepcfp(5), uzsnfp, nsurfp, &
           infwfp, ircfp, lzemfp, irrifp, csnofg, rtopfg, uzfg, &
           vcsfg, vuzfg, vnnfg, vifwfg, vircfg, vlefg, iffcfg, &
           hwtfg, irrgfg, ifrdfg, ncanpy, nsrows, nscols, ncrp, &
           crpdat(4, 3), nsked, szonfg, vcrdfg, vawdfg, iropfg, &
           irdate(5, 20), irdura(20), irchno, irosvk, smsfg, &
           fsmsfg, pwwcnt(1), pwecnt(2), persfp, cepsfp(5), ssfp, &
           uzsfp, isfp, lzsfp, agwsfp, tgwsfp, gwelfp, gwvsfp, &
           infcfp, petafp, rpmfp, rzwsfp, supyfp, sofp, iofp, aofp
INTEGER :: pofp, igifp, petfp, cefp(5), cetfp, cestfp, cepofp(5), &
           sefp, uefp, lzetfp, aefp, basefp, taetfp, iifp, uzifp, &
           inffp, pcfp, lzifp, aifp, surifp, irdmfp, irshfp, irdrfp(3), irapfp(6), lgtfp
REAL :: delt, delt60, delt5, preca, airtmp, melev, packi, snocov, &
        sncf1(5, 5), rainf, pwif(5, 5), petinp, pirif(5), &
        cannam(3, 5), forest, lzsn, infilt, lsur, slsur, kvary, &
        kgw, petmax, petmin, infexp, infild, deepfr, basetp, &
        agwetp, fzg, fzgl, belv, gwdatm, pcw, pgw, upgw, srrc, &
        srexp, ifwsc, delta, uelfac, lelfac, selv, uelv, lelv, &
        ulgws, llgws, bgws, cepscm(12, 5), uzsnm(12), nsurm(12), &
        intfwm(12), uzra(10), intgrl(10), ircm(12), &
        lzetpm(12), surtab(100), soild(4), slme, slsm, ulsm, &
        llsm, alsm, wiltpt(4), fdcap(4), awc(4), crpstg(4, 3), &
        crpawd(4, 3), crprdp(2, 3), irafac, ireff, arzi, wiltp, &
        fldcap, crdep, irawd, capris, crdepm(12), irawdm(12), &
        irrate(20), irrsrc(3, 3), irrtgt(5), ceps(5), surs, uzs, &
        ifws, lzs, agws, gwvs, tgws, gwel, inffac, petadj, &
        pwst4(5), cepsc(5), uzsn, nsur, intfw, irc, lzetp, surss, &
        src, dec, ifwk1, ifwk2, lzfrac, rlzrat, rparm, rzwsc, &
        rzws, pwcf1(6, 5), pwcf3(12, 5), pwcf5(6, 5), pwcf7(2, 5), &
        cepo(5), suri, irrcf1(2, 5), irrcf2(3, 5), irrcf3(6, 5)
REAL :: lgtmp
INTEGER :: dum1, dum2, dum3(25), dum4, dum5(12), dum6(43), &
           dum7(33), dum8(6), dum9(22), dum10(6), dum11(5), &
           dum12(10), dum13(3), dum14, dum15(210), dum16(10), dumper(16553)

EQUIVALENCE(asvec, airtfg), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (wyield, sncf1(4, 1)), (surli, pwif(1, 1)), &
   (uzli, pwif(2, 1)), (ifwli, pwif(3, 1)), (lzli, pwif(4, 1)), (agwli, pwif(5, 1)), &
   (irrinp, pirif(1)), (pwpm1, csnofg), (irpm1, nsked), &
   (pwpm2, forest), (pwpm3, petmax), (pwpm5, fzg), &
   (pwpm6, belv), (pwpm7, srrc), (soilm, slme), &
   (irpm2, irafac), (pwst1, ceps), (pwst3, inffac), &
   (pers, pwst4), (pwst5, cepsc), (irst1, rzwsc), (supy, pwcf1(1, 1)), (suro, pwcf1(2, 1))
EQUIVALENCE(ifwo, pwcf1(3, 1)), (agwo, pwcf1(4, 1)), &
   (pero, pwcf1(5, 1)), (igwi, pwcf1(6, 1)), (pet, pwcf3(1, 1)), (cepe, pwcf3(2, 1)), &
   (suret, pwcf3(7, 1)), (uzet, pwcf3(8, 1)), &
   (lzet, pwcf3(9, 1)), (agwet, pwcf3(10, 1)), &
   (baset, pwcf3(11, 1)), (taet, pwcf3(12, 1)), (ifwi, pwcf5(1, 1)), (uzi, pwcf5(2, 1)), &
   (infil, pwcf5(3, 1)), (perc, pwcf5(4, 1)), (lzi, pwcf5(5, 1)), (agwi, pwcf5(6, 1)), &
   (watin, pwcf7(1, 1)), (watdif, pwcf7(2, 1))
EQUIVALENCE(irrdem, irrcf1(1, 1)), (irshrt, irrcf1(2, 1)), &
   (irdraw, irrcf2(1, 1)), (irrapp, irrcf3(1, 1))
INTEGER :: asvec(12), UNIT(7), timfg(6), datim(5), pwpm1(14), irpm1(5)
REAL :: wyield, surli, uzli, ifwli, lzli, agwli, irrinp, &
        pwpm2(7), pwpm3(7), pwpm5(2), pwpm6(5), pwpm7(6), &
        soilm(5), irpm2(7), pwst1(13), pwst3(2), pers, &
        pwst5(10), irst1(2), supy, suro, ifwo, agwo, pero, igwi, &
        pet, cepe(5), suret, uzet, lzet, agwet, baset, taet, ifwi, &
        uzi, infil, perc, lzi, agwi, watin, watdif, irrdem, irshrt, irdraw(3), irrapp(6)

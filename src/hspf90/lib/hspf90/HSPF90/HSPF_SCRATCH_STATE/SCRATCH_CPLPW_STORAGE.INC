   ! CPLPW.INC
   INTEGER :: s_cplpw_airtfg, s_cplpw_snowfg, s_cplpw_pwatfg, s_cplpw_sedfg, s_cplpw_pstfg, &
         s_cplpw_pwgfg, s_cplpw_pqalfg, s_cplpw_mstlfg, s_cplpw_pestfg, s_cplpw_nitrfg, &
         s_cplpw_phosfg, s_cplpw_tracfg, s_cplpw_agfg, s_cplpw_pflag(12), s_cplpw_bflag(12), &
         s_cplpw_pivl, s_cplpw_bivl, s_cplpw_pyrend, s_cplpw_byrend, s_cplpw_perpfg, &
         s_cplpw_perbfg, &
         s_cplpw_uunits, s_cplpw_iunits, s_cplpw_ounits, s_cplpw_punit(2), s_cplpw_bunit(2), &
         s_cplpw_messu, s_cplpw_msgfl, s_cplpw_lsno, s_cplpw_lsid(5), s_cplpw_nday(12), &
         s_cplpw_ndays, s_cplpw_dumw(2), s_cplpw_hrfg, s_cplpw_dayfg, s_cplpw_stfg, s_cplpw_edayfg, &
         s_cplpw_emonfg, s_cplpw_epyrfg, s_cplpw_ebyrfg, s_cplpw_yr, s_cplpw_mon, s_cplpw_day, &
         s_cplpw_hr, s_cplpw_min, s_cplpw_ivl, s_cplpw_ivl1, s_cplpw_pivlno, s_cplpw_bivlno, &
         s_cplpw_nxtmon, s_cplpw_spafp, s_cplpw_spaknd, s_cplpw_spivl, s_cplpw_spopno, &
         s_cplpw_spout, s_cplpw_spnund, s_cplpw_dumgen(13), s_cplpw_precfp, s_cplpw_airtfp, &
         s_cplpw_icefg, s_cplpw_pifp, s_cplpw_snocfp, s_cplpw_wyfp, s_cplpw_rnffp, s_cplpw_slifp, &
         s_cplpw_ulifp, s_cplpw_ilifp, s_cplpw_llifp, s_cplpw_alifp, s_cplpw_petifp, &
         s_cplpw_cepcfp(5), &
         s_cplpw_uzsnfp, s_cplpw_nsurfp, s_cplpw_infwfp, s_cplpw_ircfp, s_cplpw_lzemfp, &
         s_cplpw_irrifp, s_cplpw_csnofg, s_cplpw_rtopfg, s_cplpw_uzfg, s_cplpw_vcsfg, &
         s_cplpw_vuzfg, &
         s_cplpw_vnnfg, s_cplpw_vifwfg, s_cplpw_vircfg, s_cplpw_vlefg, s_cplpw_iffcfg, &
         s_cplpw_hwtfg, s_cplpw_irrgfg, s_cplpw_ifrdfg, s_cplpw_ncanpy, s_cplpw_nsrows, &
         s_cplpw_nscols, s_cplpw_ncrp, s_cplpw_crpdat(4, 3), s_cplpw_nsked, s_cplpw_szonfg, &
         s_cplpw_vcrdfg, s_cplpw_vawdfg, s_cplpw_iropfg, s_cplpw_irdate(5, 20), &
         s_cplpw_irdura(20), &
         s_cplpw_irchno, s_cplpw_irosvk, s_cplpw_smsfg, s_cplpw_fsmsfg, s_cplpw_pwwcnt(1), &
         s_cplpw_pwecnt(2), s_cplpw_persfp, s_cplpw_cepsfp(5), s_cplpw_ssfp, s_cplpw_uzsfp, &
         s_cplpw_isfp, s_cplpw_lzsfp, s_cplpw_agwsfp, s_cplpw_tgwsfp, s_cplpw_gwelfp, &
         s_cplpw_gwvsfp, s_cplpw_infcfp, s_cplpw_petafp, s_cplpw_rpmfp, s_cplpw_rzwsfp, &
         s_cplpw_supyfp, s_cplpw_sofp, s_cplpw_iofp, s_cplpw_aofp
   INTEGER :: s_cplpw_pofp, s_cplpw_igifp, s_cplpw_petfp, s_cplpw_cefp(5), s_cplpw_cetfp, &
         s_cplpw_cestfp, s_cplpw_cepofp(5), s_cplpw_sefp, s_cplpw_uefp, s_cplpw_lzetfp, &
         s_cplpw_aefp, s_cplpw_basefp, s_cplpw_taetfp, s_cplpw_iifp, s_cplpw_uzifp, s_cplpw_inffp, &
         s_cplpw_pcfp, s_cplpw_lzifp, s_cplpw_aifp, s_cplpw_surifp, s_cplpw_irdmfp, &
         s_cplpw_irshfp, s_cplpw_irdrfp(3), s_cplpw_irapfp(6), s_cplpw_lgtfp
   REAL :: s_cplpw_delt, s_cplpw_delt60, s_cplpw_delt5, s_cplpw_preca, s_cplpw_airtmp, &
         s_cplpw_melev, s_cplpw_packi, s_cplpw_snocov, s_cplpw_sncf1(5, 5), s_cplpw_rainf, &
         s_cplpw_pwif(5, 5), s_cplpw_petinp, s_cplpw_pirif(5), s_cplpw_cannam(3, 5), &
         s_cplpw_forest, &
         s_cplpw_lzsn, s_cplpw_infilt, s_cplpw_lsur, s_cplpw_slsur, s_cplpw_kvary, s_cplpw_kgw, &
         s_cplpw_petmax, s_cplpw_petmin, s_cplpw_infexp, s_cplpw_infild, s_cplpw_deepfr, &
         s_cplpw_basetp, s_cplpw_agwetp, s_cplpw_fzg, s_cplpw_fzgl, s_cplpw_belv, s_cplpw_gwdatm, &
         s_cplpw_pcw, s_cplpw_pgw, s_cplpw_upgw, s_cplpw_srrc, s_cplpw_srexp, s_cplpw_ifwsc, &
         s_cplpw_delta, s_cplpw_uelfac, s_cplpw_lelfac, s_cplpw_selv, s_cplpw_uelv, s_cplpw_lelv, &
         s_cplpw_ulgws, s_cplpw_llgws, s_cplpw_bgws, s_cplpw_cepscm(12, 5), s_cplpw_uzsnm(12), &
         s_cplpw_nsurm(12), s_cplpw_intfwm(12), s_cplpw_uzra(10), s_cplpw_intgrl(10), &
         s_cplpw_ircm(12), &
         s_cplpw_lzetpm(12), s_cplpw_surtab(100), s_cplpw_soild(4), s_cplpw_slme, s_cplpw_slsm, &
         s_cplpw_ulsm, &
         s_cplpw_llsm, s_cplpw_alsm, s_cplpw_wiltpt(4), s_cplpw_fdcap(4), &
         s_cplpw_awc(4), s_cplpw_crpstg(4, 3), s_cplpw_crpawd(4, 3), s_cplpw_crprdp(2, 3), &
         s_cplpw_irafac, s_cplpw_ireff, s_cplpw_arzi, s_cplpw_wiltp, s_cplpw_fldcap, s_cplpw_crdep, &
         s_cplpw_irawd, s_cplpw_capris, s_cplpw_crdepm(12), s_cplpw_irawdm(12), s_cplpw_irrate(20), &
         s_cplpw_irrsrc(3, 3), s_cplpw_irrtgt(5), s_cplpw_ceps(5), s_cplpw_surs, s_cplpw_uzs, &
         s_cplpw_ifws, s_cplpw_lzs, s_cplpw_agws, s_cplpw_gwvs, s_cplpw_tgws, s_cplpw_gwel, &
         s_cplpw_inffac, s_cplpw_petadj, s_cplpw_pwst4(5), s_cplpw_cepsc(5), s_cplpw_uzsn, &
         s_cplpw_nsur, s_cplpw_intfw, s_cplpw_irc, s_cplpw_lzetp, s_cplpw_surss, s_cplpw_src, &
         s_cplpw_dec, s_cplpw_ifwk1, s_cplpw_ifwk2, s_cplpw_lzfrac, s_cplpw_rlzrat, s_cplpw_rparm, &
         s_cplpw_rzwsc, s_cplpw_rzws, s_cplpw_pwcf1(6, 5), s_cplpw_pwcf3(12, 5), &
         s_cplpw_pwcf5(6, 5), &
         s_cplpw_pwcf7(2, 5), s_cplpw_cepo(5), s_cplpw_suri, s_cplpw_irrcf1(2, 5), &
         s_cplpw_irrcf2(3, 5), s_cplpw_irrcf3(6, 5)
   REAL :: s_cplpw_lgtmp
   INTEGER :: s_cplpw_dum1, s_cplpw_dum2, s_cplpw_dum3(25), s_cplpw_dum4, s_cplpw_dum5(12), &
         s_cplpw_dum6(43), s_cplpw_dum7(33), s_cplpw_dum8(6), s_cplpw_dum9(22), s_cplpw_dum10(6), &
         s_cplpw_dum11(5), s_cplpw_dum12(10), s_cplpw_dum13(3), s_cplpw_dum14, s_cplpw_dum15(210), &
         s_cplpw_dum16(10), s_cplpw_dumper(16553)
   INTEGER :: s_cplpw_asvec(12), s_cplpw_unit(7), s_cplpw_timfg(6), s_cplpw_datim(5), &
         s_cplpw_pwpm1(14), s_cplpw_irpm1(5)
   REAL :: s_cplpw_wyield, s_cplpw_surli, s_cplpw_uzli, s_cplpw_ifwli, s_cplpw_lzli, &
         s_cplpw_agwli, s_cplpw_irrinp, s_cplpw_pwpm2(7), s_cplpw_pwpm3(7), s_cplpw_pwpm5(2), &
         s_cplpw_pwpm6(5), s_cplpw_pwpm7(6), s_cplpw_soilm(5), s_cplpw_irpm2(7), s_cplpw_pwst1(13), &
         s_cplpw_pwst3(2), s_cplpw_pers, s_cplpw_pwst5(10), s_cplpw_irst1(2), s_cplpw_supy, &
         s_cplpw_suro, s_cplpw_ifwo, s_cplpw_agwo, s_cplpw_pero, s_cplpw_igwi, s_cplpw_pet, &
         s_cplpw_cepe(5), s_cplpw_suret, s_cplpw_uzet, s_cplpw_lzet, s_cplpw_agwet, s_cplpw_baset, &
         s_cplpw_taet, s_cplpw_ifwi, s_cplpw_uzi, s_cplpw_infil, s_cplpw_perc, s_cplpw_lzi, &
         s_cplpw_agwi, s_cplpw_watin, s_cplpw_watdif, s_cplpw_irrdem, s_cplpw_irshrt, &
         s_cplpw_irdraw(3), s_cplpw_irrapp(6)

   PUBLIC :: &
         s_cplpw_airtfg, s_cplpw_snowfg, s_cplpw_pstfg, s_cplpw_pflag, s_cplpw_bflag, s_cplpw_uunits, &
         s_cplpw_messu, s_cplpw_msgfl, s_cplpw_lsno, s_cplpw_nday, s_cplpw_ndays, s_cplpw_hrfg, s_cplpw_dayfg, &
         s_cplpw_mon, s_cplpw_day, s_cplpw_ivl1, s_cplpw_nxtmon, s_cplpw_precfp, s_cplpw_airtfp, s_cplpw_icefg, &
         s_cplpw_pifp, s_cplpw_snocfp, s_cplpw_wyfp, s_cplpw_rnffp, s_cplpw_slifp, s_cplpw_ulifp, s_cplpw_ilifp, &
         s_cplpw_llifp, s_cplpw_alifp, s_cplpw_petifp, s_cplpw_cepcfp, s_cplpw_uzsnfp, s_cplpw_nsurfp, &
         s_cplpw_infwfp, s_cplpw_ircfp, s_cplpw_lzemfp, s_cplpw_irrifp, s_cplpw_csnofg, s_cplpw_rtopfg, &
         s_cplpw_uzfg, s_cplpw_vcsfg, s_cplpw_vuzfg, s_cplpw_vnnfg, s_cplpw_vifwfg, s_cplpw_vircfg, s_cplpw_vlefg, &
         s_cplpw_iffcfg, s_cplpw_hwtfg, s_cplpw_irrgfg, s_cplpw_ifrdfg, s_cplpw_ncanpy, s_cplpw_nsrows, &
         s_cplpw_nscols, s_cplpw_ncrp, s_cplpw_crpdat, s_cplpw_nsked, s_cplpw_szonfg, s_cplpw_vcrdfg, &
         s_cplpw_vawdfg, s_cplpw_iropfg, s_cplpw_irdate, s_cplpw_irdura, s_cplpw_irchno, s_cplpw_irosvk, &
         s_cplpw_smsfg, s_cplpw_fsmsfg, s_cplpw_pwwcnt, s_cplpw_pwecnt, s_cplpw_persfp, s_cplpw_cepsfp, &
         s_cplpw_ssfp, s_cplpw_uzsfp, s_cplpw_isfp, s_cplpw_lzsfp, s_cplpw_agwsfp, s_cplpw_tgwsfp, s_cplpw_gwelfp, &
         s_cplpw_gwvsfp, s_cplpw_infcfp, s_cplpw_petafp, s_cplpw_rpmfp, s_cplpw_rzwsfp, s_cplpw_supyfp, &
         s_cplpw_sofp, s_cplpw_iofp, s_cplpw_aofp, s_cplpw_pofp, s_cplpw_igifp, s_cplpw_petfp, s_cplpw_cefp, &
         s_cplpw_cetfp, s_cplpw_cestfp, s_cplpw_cepofp, s_cplpw_sefp, s_cplpw_uefp, s_cplpw_lzetfp, s_cplpw_aefp, &
         s_cplpw_basefp, s_cplpw_taetfp, s_cplpw_iifp, s_cplpw_uzifp, s_cplpw_inffp, s_cplpw_pcfp, s_cplpw_lzifp, &
         s_cplpw_aifp, s_cplpw_surifp, s_cplpw_irdmfp, s_cplpw_irshfp, s_cplpw_irdrfp, s_cplpw_irapfp, &
         s_cplpw_lgtfp, s_cplpw_delt, s_cplpw_delt60, s_cplpw_airtmp, s_cplpw_melev, s_cplpw_packi, s_cplpw_snocov, &
         s_cplpw_rainf, s_cplpw_pwif, s_cplpw_petinp, s_cplpw_pirif, s_cplpw_cannam, s_cplpw_forest, s_cplpw_lzsn, &
         s_cplpw_infilt, s_cplpw_lsur, s_cplpw_slsur, s_cplpw_kvary, s_cplpw_kgw, s_cplpw_petmax, s_cplpw_petmin, &
         s_cplpw_infexp, s_cplpw_infild, s_cplpw_deepfr, s_cplpw_basetp, s_cplpw_agwetp, s_cplpw_fzg, s_cplpw_fzgl, &
         s_cplpw_belv, s_cplpw_gwdatm, s_cplpw_pcw, s_cplpw_pgw, s_cplpw_upgw, s_cplpw_srrc, s_cplpw_srexp, &
         s_cplpw_ifwsc, s_cplpw_delta, s_cplpw_uelfac, s_cplpw_lelfac, s_cplpw_selv, s_cplpw_uelv, s_cplpw_lelv, &
         s_cplpw_ulgws, s_cplpw_llgws, s_cplpw_bgws, s_cplpw_cepscm, s_cplpw_uzsnm, s_cplpw_nsurm, s_cplpw_intfwm, &
         s_cplpw_uzra, s_cplpw_intgrl, s_cplpw_ircm, s_cplpw_lzetpm, s_cplpw_surtab, s_cplpw_soild, s_cplpw_wiltpt, &
         s_cplpw_fdcap, s_cplpw_awc, s_cplpw_crpstg, s_cplpw_crpawd, s_cplpw_crprdp, s_cplpw_irafac, s_cplpw_ireff, &
         s_cplpw_arzi, s_cplpw_wiltp, s_cplpw_fldcap, s_cplpw_crdep, s_cplpw_irawd, s_cplpw_capris, s_cplpw_crdepm, &
         s_cplpw_irawdm, s_cplpw_irrate, s_cplpw_irrsrc, s_cplpw_irrtgt, s_cplpw_ceps, s_cplpw_surs, s_cplpw_uzs, &
         s_cplpw_ifws, s_cplpw_lzs, s_cplpw_agws, s_cplpw_gwvs, s_cplpw_tgws, s_cplpw_gwel, s_cplpw_inffac, &
         s_cplpw_petadj, s_cplpw_pwst4, s_cplpw_cepsc, s_cplpw_uzsn, s_cplpw_nsur, s_cplpw_intfw, s_cplpw_irc, &
         s_cplpw_lzetp, s_cplpw_surss, s_cplpw_src, s_cplpw_dec, s_cplpw_ifwk1, s_cplpw_ifwk2, s_cplpw_lzfrac, &
         s_cplpw_rlzrat, s_cplpw_rparm, s_cplpw_rzwsc, s_cplpw_rzws, s_cplpw_pwcf1, s_cplpw_pwcf3, s_cplpw_pwcf5, &
         s_cplpw_pwcf7, s_cplpw_cepo, s_cplpw_suri, s_cplpw_irrcf1, s_cplpw_irrcf2, s_cplpw_irrcf3, s_cplpw_lgtmp, &
         s_cplpw_datim, s_cplpw_pwpm1, s_cplpw_irpm1, s_cplpw_wyield, s_cplpw_surli, s_cplpw_uzli, s_cplpw_ifwli, &
         s_cplpw_lzli, s_cplpw_agwli, s_cplpw_irrinp, s_cplpw_pwpm2, s_cplpw_pwpm3, s_cplpw_pwpm5, s_cplpw_soilm, &
         s_cplpw_irpm2, s_cplpw_pwst1, s_cplpw_pwst3, s_cplpw_pers, s_cplpw_pwst5, s_cplpw_supy, s_cplpw_suro, &
         s_cplpw_ifwo, s_cplpw_agwo, s_cplpw_pero, s_cplpw_igwi, s_cplpw_pet, s_cplpw_cepe, s_cplpw_suret, &
         s_cplpw_uzet, s_cplpw_lzet, s_cplpw_agwet, s_cplpw_baset, s_cplpw_taet, s_cplpw_ifwi, s_cplpw_uzi, &
         s_cplpw_infil, s_cplpw_perc, s_cplpw_lzi, s_cplpw_agwi, s_cplpw_watin, s_cplpw_watdif, s_cplpw_irrdem, &
         s_cplpw_irshrt, s_cplpw_irdraw, s_cplpw_irrapp

   EQUIVALENCE &
         (s_cplpw_airtfg, hspf_scratch_storage(1)), (s_cplpw_snowfg, hspf_scratch_storage(2)), &
         (s_cplpw_pwatfg, hspf_scratch_storage(3)), (s_cplpw_sedfg, hspf_scratch_storage(4)), &
         (s_cplpw_pstfg, hspf_scratch_storage(5)), (s_cplpw_pwgfg, hspf_scratch_storage(6)), &
         (s_cplpw_pqalfg, hspf_scratch_storage(7)), (s_cplpw_mstlfg, hspf_scratch_storage(8)), &
         (s_cplpw_pestfg, hspf_scratch_storage(9)), (s_cplpw_nitrfg, hspf_scratch_storage(10)), &
         (s_cplpw_phosfg, hspf_scratch_storage(11)), (s_cplpw_tracfg, hspf_scratch_storage(12)), &
         (s_cplpw_agfg, hspf_scratch_storage(13)), (s_cplpw_pflag, hspf_scratch_storage(14)), &
         (s_cplpw_bflag, hspf_scratch_storage(26)), (s_cplpw_pivl, hspf_scratch_storage(38)), &
         (s_cplpw_bivl, hspf_scratch_storage(39)), (s_cplpw_pyrend, hspf_scratch_storage(40)), &
         (s_cplpw_byrend, hspf_scratch_storage(41)), (s_cplpw_perpfg, hspf_scratch_storage(42)), &
         (s_cplpw_perbfg, hspf_scratch_storage(43)), (s_cplpw_uunits, hspf_scratch_storage(44)), &
         (s_cplpw_iunits, hspf_scratch_storage(45)), (s_cplpw_ounits, hspf_scratch_storage(46)), &
         (s_cplpw_punit, hspf_scratch_storage(47)), (s_cplpw_bunit, hspf_scratch_storage(49)), &
         (s_cplpw_messu, hspf_scratch_storage(51)), (s_cplpw_msgfl, hspf_scratch_storage(52)), &
         (s_cplpw_lsno, hspf_scratch_storage(53)), (s_cplpw_lsid, hspf_scratch_storage(54)), &
         (s_cplpw_delt, hspf_scratch_storage(59)), (s_cplpw_delt60, hspf_scratch_storage(60)), &
         (s_cplpw_delt5, hspf_scratch_storage(61)), (s_cplpw_nday, hspf_scratch_storage(62)), &
         (s_cplpw_ndays, hspf_scratch_storage(74)), (s_cplpw_dumw, hspf_scratch_storage(75)), &
         (s_cplpw_hrfg, hspf_scratch_storage(77)), (s_cplpw_dayfg, hspf_scratch_storage(78)), &
         (s_cplpw_stfg, hspf_scratch_storage(79)), (s_cplpw_edayfg, hspf_scratch_storage(80)), &
         (s_cplpw_emonfg, hspf_scratch_storage(81)), (s_cplpw_epyrfg, hspf_scratch_storage(82)), &
         (s_cplpw_ebyrfg, hspf_scratch_storage(83)), (s_cplpw_yr, hspf_scratch_storage(84)), &
         (s_cplpw_mon, hspf_scratch_storage(85)), (s_cplpw_day, hspf_scratch_storage(86)), &
         (s_cplpw_hr, hspf_scratch_storage(87)), (s_cplpw_min, hspf_scratch_storage(88)), &
         (s_cplpw_ivl, hspf_scratch_storage(89)), (s_cplpw_ivl1, hspf_scratch_storage(90)), &
         (s_cplpw_pivlno, hspf_scratch_storage(91)), (s_cplpw_bivlno, hspf_scratch_storage(92)), &
         (s_cplpw_nxtmon, hspf_scratch_storage(93)), (s_cplpw_spafp, hspf_scratch_storage(94)), &
         (s_cplpw_spaknd, hspf_scratch_storage(95)), (s_cplpw_spivl, hspf_scratch_storage(96)), &
         (s_cplpw_spopno, hspf_scratch_storage(97)), (s_cplpw_spout, hspf_scratch_storage(98)), &
         (s_cplpw_spnund, hspf_scratch_storage(99)), (s_cplpw_dumgen, hspf_scratch_storage(100)), &
         (s_cplpw_dum1, hspf_scratch_storage(113)), (s_cplpw_preca, hspf_scratch_storage(114)), &
         (s_cplpw_dum2, hspf_scratch_storage(115)), (s_cplpw_precfp, hspf_scratch_storage(116)), &
         (s_cplpw_dum3, hspf_scratch_storage(117)), (s_cplpw_airtmp, hspf_scratch_storage(142)), &
         (s_cplpw_dum4, hspf_scratch_storage(143)), (s_cplpw_airtfp, hspf_scratch_storage(144)), &
         (s_cplpw_dum5, hspf_scratch_storage(145)), (s_cplpw_icefg, hspf_scratch_storage(157)), &
         (s_cplpw_dum6, hspf_scratch_storage(158)), (s_cplpw_melev, hspf_scratch_storage(201)), &
         (s_cplpw_dum7, hspf_scratch_storage(202)), (s_cplpw_packi, hspf_scratch_storage(235)), &
         (s_cplpw_dum8, hspf_scratch_storage(236)), (s_cplpw_snocov, hspf_scratch_storage(242)), &
         (s_cplpw_dum9, hspf_scratch_storage(243)), (s_cplpw_pifp, hspf_scratch_storage(265)), &
         (s_cplpw_dum10, hspf_scratch_storage(266)), (s_cplpw_snocfp, hspf_scratch_storage(272)), &
         (s_cplpw_dum11, hspf_scratch_storage(273)), (s_cplpw_sncf1, hspf_scratch_storage(278)), &
         (s_cplpw_dum12, hspf_scratch_storage(303)), (s_cplpw_rainf, hspf_scratch_storage(313)), &
         (s_cplpw_dum13, hspf_scratch_storage(314)), (s_cplpw_wyfp, hspf_scratch_storage(317)), &
         (s_cplpw_dum14, hspf_scratch_storage(318)), (s_cplpw_rnffp, hspf_scratch_storage(319)), &
         (s_cplpw_pwif, hspf_scratch_storage(320)), (s_cplpw_petinp, hspf_scratch_storage(345)), &
         (s_cplpw_slifp, hspf_scratch_storage(346)), (s_cplpw_ulifp, hspf_scratch_storage(347)), &
         (s_cplpw_ilifp, hspf_scratch_storage(348)), (s_cplpw_llifp, hspf_scratch_storage(349)), &
         (s_cplpw_alifp, hspf_scratch_storage(350)), (s_cplpw_petifp, hspf_scratch_storage(351)), &
         (s_cplpw_cepcfp, hspf_scratch_storage(352)), (s_cplpw_uzsnfp, hspf_scratch_storage(357)), &
         (s_cplpw_nsurfp, hspf_scratch_storage(358)), (s_cplpw_infwfp, hspf_scratch_storage(359)), &
         (s_cplpw_ircfp, hspf_scratch_storage(360)), (s_cplpw_lzemfp, hspf_scratch_storage(361)), &
         (s_cplpw_pirif, hspf_scratch_storage(362)), (s_cplpw_irrifp, hspf_scratch_storage(367)), &
         (s_cplpw_csnofg, hspf_scratch_storage(368)), (s_cplpw_rtopfg, hspf_scratch_storage(369)), &
         (s_cplpw_uzfg, hspf_scratch_storage(370)), (s_cplpw_vcsfg, hspf_scratch_storage(371)), &
         (s_cplpw_vuzfg, hspf_scratch_storage(372)), (s_cplpw_vnnfg, hspf_scratch_storage(373)), &
         (s_cplpw_vifwfg, hspf_scratch_storage(374)), (s_cplpw_vircfg, hspf_scratch_storage(375)), &
         (s_cplpw_vlefg, hspf_scratch_storage(376)), (s_cplpw_iffcfg, hspf_scratch_storage(377)), &
         (s_cplpw_hwtfg, hspf_scratch_storage(378)), (s_cplpw_irrgfg, hspf_scratch_storage(379)), &
         (s_cplpw_ifrdfg, hspf_scratch_storage(380)), (s_cplpw_ncanpy, hspf_scratch_storage(381)), &
         (s_cplpw_cannam, hspf_scratch_storage(382)), (s_cplpw_nsrows, hspf_scratch_storage(397)), &
         (s_cplpw_nscols, hspf_scratch_storage(398)), (s_cplpw_ncrp, hspf_scratch_storage(399)), &
         (s_cplpw_crpdat, hspf_scratch_storage(400)), (s_cplpw_nsked, hspf_scratch_storage(412)), &
         (s_cplpw_szonfg, hspf_scratch_storage(413)), (s_cplpw_vcrdfg, hspf_scratch_storage(414)), &
         (s_cplpw_vawdfg, hspf_scratch_storage(415)), (s_cplpw_iropfg, hspf_scratch_storage(416)), &
         (s_cplpw_irdate, hspf_scratch_storage(417)), (s_cplpw_irdura, hspf_scratch_storage(517)), &
         (s_cplpw_irchno, hspf_scratch_storage(537)), (s_cplpw_irosvk, hspf_scratch_storage(538)), &
         (s_cplpw_forest, hspf_scratch_storage(539)), (s_cplpw_lzsn, hspf_scratch_storage(540)), &
         (s_cplpw_infilt, hspf_scratch_storage(541)), (s_cplpw_lsur, hspf_scratch_storage(542)), &
         (s_cplpw_slsur, hspf_scratch_storage(543)), (s_cplpw_kvary, hspf_scratch_storage(544)), &
         (s_cplpw_kgw, hspf_scratch_storage(545)), (s_cplpw_petmax, hspf_scratch_storage(546)), &
         (s_cplpw_petmin, hspf_scratch_storage(547)), (s_cplpw_infexp, hspf_scratch_storage(548)), &
         (s_cplpw_infild, hspf_scratch_storage(549)), (s_cplpw_deepfr, hspf_scratch_storage(550)), &
         (s_cplpw_basetp, hspf_scratch_storage(551)), (s_cplpw_agwetp, hspf_scratch_storage(552)), &
         (s_cplpw_fzg, hspf_scratch_storage(553)), (s_cplpw_fzgl, hspf_scratch_storage(554)), &
         (s_cplpw_belv, hspf_scratch_storage(555)), (s_cplpw_gwdatm, hspf_scratch_storage(556)), &
         (s_cplpw_pcw, hspf_scratch_storage(557)), (s_cplpw_pgw, hspf_scratch_storage(558)), &
         (s_cplpw_upgw, hspf_scratch_storage(559)), (s_cplpw_srrc, hspf_scratch_storage(560)), &
         (s_cplpw_srexp, hspf_scratch_storage(561)), (s_cplpw_ifwsc, hspf_scratch_storage(562)), &
         (s_cplpw_delta, hspf_scratch_storage(563)), (s_cplpw_uelfac, hspf_scratch_storage(564)), &
         (s_cplpw_lelfac, hspf_scratch_storage(565)), (s_cplpw_selv, hspf_scratch_storage(566)), &
         (s_cplpw_uelv, hspf_scratch_storage(567)), (s_cplpw_lelv, hspf_scratch_storage(568)), &
         (s_cplpw_ulgws, hspf_scratch_storage(569)), (s_cplpw_llgws, hspf_scratch_storage(570)), &
         (s_cplpw_bgws, hspf_scratch_storage(571)), (s_cplpw_cepscm, hspf_scratch_storage(572)), &
         (s_cplpw_uzsnm, hspf_scratch_storage(632)), (s_cplpw_nsurm, hspf_scratch_storage(644)), &
         (s_cplpw_intfwm, hspf_scratch_storage(656)), (s_cplpw_uzra, hspf_scratch_storage(668)), &
         (s_cplpw_intgrl, hspf_scratch_storage(678)), (s_cplpw_ircm, hspf_scratch_storage(688)), &
         (s_cplpw_lzetpm, hspf_scratch_storage(700)), (s_cplpw_surtab, hspf_scratch_storage(712)), &
         (s_cplpw_soild, hspf_scratch_storage(812)), (s_cplpw_slme, hspf_scratch_storage(816)), &
         (s_cplpw_slsm, hspf_scratch_storage(817)), (s_cplpw_ulsm, hspf_scratch_storage(818)), &
         (s_cplpw_llsm, hspf_scratch_storage(819)), (s_cplpw_alsm, hspf_scratch_storage(820)), &
         (s_cplpw_wiltpt, hspf_scratch_storage(821)), (s_cplpw_fdcap, hspf_scratch_storage(825)), &
         (s_cplpw_awc, hspf_scratch_storage(829)), (s_cplpw_crpstg, hspf_scratch_storage(833)), &
         (s_cplpw_crpawd, hspf_scratch_storage(845)), (s_cplpw_crprdp, hspf_scratch_storage(857)), &
         (s_cplpw_irafac, hspf_scratch_storage(863)), (s_cplpw_ireff, hspf_scratch_storage(864)), &
         (s_cplpw_arzi, hspf_scratch_storage(865)), (s_cplpw_wiltp, hspf_scratch_storage(866)), &
         (s_cplpw_fldcap, hspf_scratch_storage(867)), (s_cplpw_crdep, hspf_scratch_storage(868)), &
         (s_cplpw_irawd, hspf_scratch_storage(869)), (s_cplpw_capris, hspf_scratch_storage(870)), &
         (s_cplpw_crdepm, hspf_scratch_storage(871)), (s_cplpw_irawdm, hspf_scratch_storage(883)), &
         (s_cplpw_irrate, hspf_scratch_storage(895)), (s_cplpw_irrsrc, hspf_scratch_storage(915)), &
         (s_cplpw_irrtgt, hspf_scratch_storage(924)), (s_cplpw_smsfg, hspf_scratch_storage(929)), &
         (s_cplpw_fsmsfg, hspf_scratch_storage(930)), (s_cplpw_pwwcnt, hspf_scratch_storage(931)), &
         (s_cplpw_pwecnt, hspf_scratch_storage(932)), (s_cplpw_ceps, hspf_scratch_storage(934)), &
         (s_cplpw_surs, hspf_scratch_storage(939)), (s_cplpw_uzs, hspf_scratch_storage(940)), &
         (s_cplpw_ifws, hspf_scratch_storage(941)), (s_cplpw_lzs, hspf_scratch_storage(942)), &
         (s_cplpw_agws, hspf_scratch_storage(943)), (s_cplpw_gwvs, hspf_scratch_storage(944)), &
         (s_cplpw_tgws, hspf_scratch_storage(945)), (s_cplpw_gwel, hspf_scratch_storage(946)), &
         (s_cplpw_inffac, hspf_scratch_storage(947)), (s_cplpw_petadj, hspf_scratch_storage(948)), &
         (s_cplpw_pwst4, hspf_scratch_storage(949)), (s_cplpw_cepsc, hspf_scratch_storage(954)), &
         (s_cplpw_uzsn, hspf_scratch_storage(959)), (s_cplpw_nsur, hspf_scratch_storage(960)), &
         (s_cplpw_intfw, hspf_scratch_storage(961)), (s_cplpw_irc, hspf_scratch_storage(962)), &
         (s_cplpw_lzetp, hspf_scratch_storage(963)), (s_cplpw_surss, hspf_scratch_storage(964)), &
         (s_cplpw_src, hspf_scratch_storage(965)), (s_cplpw_dec, hspf_scratch_storage(966)), &
         (s_cplpw_ifwk1, hspf_scratch_storage(967)), (s_cplpw_ifwk2, hspf_scratch_storage(968)), &
         (s_cplpw_lzfrac, hspf_scratch_storage(969)), (s_cplpw_rlzrat, hspf_scratch_storage(970)), &
         (s_cplpw_rparm, hspf_scratch_storage(971)), (s_cplpw_rzwsc, hspf_scratch_storage(972)), &
         (s_cplpw_rzws, hspf_scratch_storage(973)), (s_cplpw_persfp, hspf_scratch_storage(974)), &
         (s_cplpw_cepsfp, hspf_scratch_storage(975)), (s_cplpw_ssfp, hspf_scratch_storage(980)), &
         (s_cplpw_uzsfp, hspf_scratch_storage(981)), (s_cplpw_isfp, hspf_scratch_storage(982)), &
         (s_cplpw_lzsfp, hspf_scratch_storage(983)), (s_cplpw_agwsfp, hspf_scratch_storage(984)), &
         (s_cplpw_tgwsfp, hspf_scratch_storage(985)), (s_cplpw_gwelfp, hspf_scratch_storage(986)), &
         (s_cplpw_gwvsfp, hspf_scratch_storage(987)), (s_cplpw_infcfp, hspf_scratch_storage(988)), &
         (s_cplpw_petafp, hspf_scratch_storage(989)), (s_cplpw_rpmfp, hspf_scratch_storage(990)), &
         (s_cplpw_rzwsfp, hspf_scratch_storage(991)), (s_cplpw_pwcf1, hspf_scratch_storage(992)), &
         (s_cplpw_pwcf3, hspf_scratch_storage(1022)), (s_cplpw_pwcf5, hspf_scratch_storage(1082)), &
         (s_cplpw_pwcf7, hspf_scratch_storage(1112)), (s_cplpw_cepo, hspf_scratch_storage(1122)), &
         (s_cplpw_suri, hspf_scratch_storage(1127)), (s_cplpw_irrcf1, hspf_scratch_storage(1128)), &
         (s_cplpw_irrcf2, hspf_scratch_storage(1138)), (s_cplpw_irrcf3, hspf_scratch_storage(1153))&
         , &
         (s_cplpw_supyfp, hspf_scratch_storage(1183)), (s_cplpw_sofp, hspf_scratch_storage(1184)), &
         (s_cplpw_iofp, hspf_scratch_storage(1185)), (s_cplpw_aofp, hspf_scratch_storage(1186)), &
         (s_cplpw_pofp, hspf_scratch_storage(1187)), (s_cplpw_igifp, hspf_scratch_storage(1188)), &
         (s_cplpw_petfp, hspf_scratch_storage(1189)), (s_cplpw_cefp, hspf_scratch_storage(1190)), &
         (s_cplpw_cetfp, hspf_scratch_storage(1195)), (s_cplpw_cestfp, hspf_scratch_storage(1196)), &
         (s_cplpw_cepofp, hspf_scratch_storage(1197)), (s_cplpw_sefp, hspf_scratch_storage(1202)), &
         (s_cplpw_uefp, hspf_scratch_storage(1203)), (s_cplpw_lzetfp, hspf_scratch_storage(1204)), &
         (s_cplpw_aefp, hspf_scratch_storage(1205)), (s_cplpw_basefp, hspf_scratch_storage(1206)), &
         (s_cplpw_taetfp, hspf_scratch_storage(1207)), (s_cplpw_iifp, hspf_scratch_storage(1208)), &
         (s_cplpw_uzifp, hspf_scratch_storage(1209)), (s_cplpw_inffp, hspf_scratch_storage(1210)), &
         (s_cplpw_pcfp, hspf_scratch_storage(1211)), (s_cplpw_lzifp, hspf_scratch_storage(1212)), &
         (s_cplpw_aifp, hspf_scratch_storage(1213)), (s_cplpw_surifp, hspf_scratch_storage(1214)), &
         (s_cplpw_irdmfp, hspf_scratch_storage(1215)), (s_cplpw_irshfp, hspf_scratch_storage(1216))&
         , &
         (s_cplpw_irdrfp, hspf_scratch_storage(1217)), (s_cplpw_irapfp, hspf_scratch_storage(1220))&
         , &
         (s_cplpw_dum15, hspf_scratch_storage(1226)), (s_cplpw_lgtmp, hspf_scratch_storage(1436)), &
         (s_cplpw_dum16, hspf_scratch_storage(1437)), (s_cplpw_lgtfp, hspf_scratch_storage(1447)), &
         (s_cplpw_dumper, hspf_scratch_storage(1448))
   EQUIVALENCE(s_cplpw_asvec, s_cplpw_airtfg), (s_cplpw_unit, s_cplpw_uunits), (s_cplpw_timfg, &
         s_cplpw_hrfg), (s_cplpw_datim, s_cplpw_yr), (s_cplpw_wyield, s_cplpw_sncf1(4, 1)), (&
         s_cplpw_surli, &
         s_cplpw_pwif(1, 1)), (s_cplpw_uzli, s_cplpw_pwif(2, 1)), (s_cplpw_ifwli, &
         s_cplpw_pwif(3, 1)), (s_cplpw_lzli, s_cplpw_pwif(4, 1)), (s_cplpw_agwli, &
         s_cplpw_pwif(5, 1)), &
         (s_cplpw_irrinp, s_cplpw_pirif(1)), (s_cplpw_pwpm1, s_cplpw_csnofg), (s_cplpw_irpm1, &
         s_cplpw_nsked), (s_cplpw_pwpm2, s_cplpw_forest), (s_cplpw_pwpm3, s_cplpw_petmax), (&
         s_cplpw_pwpm5, &
         s_cplpw_fzg), (s_cplpw_pwpm6, s_cplpw_belv), (s_cplpw_pwpm7, s_cplpw_srrc), &
         (s_cplpw_soilm, s_cplpw_slme), (s_cplpw_irpm2, s_cplpw_irafac), (s_cplpw_pwst1, &
         s_cplpw_ceps), (s_cplpw_pwst3, s_cplpw_inffac), (s_cplpw_pers, s_cplpw_pwst4), (&
         s_cplpw_pwst5, &
         s_cplpw_cepsc), (s_cplpw_irst1, s_cplpw_rzwsc), (s_cplpw_supy, &
         s_cplpw_pwcf1(1, 1)), (s_cplpw_suro, s_cplpw_pwcf1(2, 1))
   EQUIVALENCE(s_cplpw_ifwo, s_cplpw_pwcf1(3, 1)), (s_cplpw_agwo, s_cplpw_pwcf1(4, 1)), (&
         s_cplpw_pero, &
         s_cplpw_pwcf1(5, 1)), (s_cplpw_igwi, s_cplpw_pwcf1(6, 1)), (s_cplpw_pet, &
         s_cplpw_pwcf3(1, 1)), (s_cplpw_cepe, s_cplpw_pwcf3(2, 1)), (s_cplpw_suret, &
         s_cplpw_pwcf3(7, 1)), (&
         s_cplpw_uzet, s_cplpw_pwcf3(8, 1)), (s_cplpw_lzet, s_cplpw_pwcf3(9, 1)), (s_cplpw_agwet, &
         s_cplpw_pwcf3(10, 1)), (s_cplpw_baset, s_cplpw_pwcf3(11, 1)), (s_cplpw_taet, s_cplpw_pwcf3&
         (12, 1)), &
         (s_cplpw_ifwi, s_cplpw_pwcf5(1, 1)), (s_cplpw_uzi, s_cplpw_pwcf5(2, 1)), (s_cplpw_infil, &
         s_cplpw_pwcf5(3, 1)), (s_cplpw_perc, s_cplpw_pwcf5(4, 1)), (s_cplpw_lzi, s_cplpw_pwcf5(5, &
         1)), (&
         s_cplpw_agwi, s_cplpw_pwcf5(6, 1)), (s_cplpw_watin, &
         s_cplpw_pwcf7(1, 1)), (s_cplpw_watdif, s_cplpw_pwcf7(2, 1))
   EQUIVALENCE(s_cplpw_irrdem, s_cplpw_irrcf1(1, 1)), (s_cplpw_irshrt, s_cplpw_irrcf1(2, 1)), (&
         s_cplpw_irdraw&
         , s_cplpw_irrcf2(1, 1)), (s_cplpw_irrapp, s_cplpw_irrcf3(1, 1))

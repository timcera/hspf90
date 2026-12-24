MODULE hspf_scratch_cplpw_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CPLPW_STORAGE.INC'
END MODULE hspf_scratch_cplpw_storage

MODULE hspf_scratch_cplpw
   USE hspf_scratch_cplpw_storage, ONLY: &
         aefp => s_cplpw_aefp, agwet => s_cplpw_agwet, agwetp => s_cplpw_agwetp, agwi => s_cplpw_agwi, &
         agwli => s_cplpw_agwli, agwo => s_cplpw_agwo, agws => s_cplpw_agws, agwsfp => s_cplpw_agwsfp, &
         aifp => s_cplpw_aifp, airtfg => s_cplpw_airtfg, airtfp => s_cplpw_airtfp, airtmp => s_cplpw_airtmp, &
         alifp => s_cplpw_alifp, aofp => s_cplpw_aofp, arzi => s_cplpw_arzi, awc => s_cplpw_awc, &
         basefp => s_cplpw_basefp, baset => s_cplpw_baset, basetp => s_cplpw_basetp, belv => s_cplpw_belv, &
         bflag => s_cplpw_bflag, bgws => s_cplpw_bgws, cannam => s_cplpw_cannam, capris => s_cplpw_capris, &
         cefp => s_cplpw_cefp, cepcfp => s_cplpw_cepcfp, cepe => s_cplpw_cepe, cepo => s_cplpw_cepo, &
         cepofp => s_cplpw_cepofp, ceps => s_cplpw_ceps, cepsc => s_cplpw_cepsc, cepscm => s_cplpw_cepscm, &
         cepsfp => s_cplpw_cepsfp, cestfp => s_cplpw_cestfp, cetfp => s_cplpw_cetfp, crdep => s_cplpw_crdep, &
         crdepm => s_cplpw_crdepm, crpawd => s_cplpw_crpawd, crpdat => s_cplpw_crpdat, crprdp => s_cplpw_crprdp, &
         crpstg => s_cplpw_crpstg, csnofg => s_cplpw_csnofg, datim => s_cplpw_datim, day => s_cplpw_day, &
         dayfg => s_cplpw_dayfg, dec => s_cplpw_dec, deepfr => s_cplpw_deepfr, delt => s_cplpw_delt, &
         delt60 => s_cplpw_delt60, delta => s_cplpw_delta, fdcap => s_cplpw_fdcap, fldcap => s_cplpw_fldcap, &
         forest => s_cplpw_forest, fsmsfg => s_cplpw_fsmsfg, fzg => s_cplpw_fzg, fzgl => s_cplpw_fzgl, &
         gwdatm => s_cplpw_gwdatm, gwel => s_cplpw_gwel, gwelfp => s_cplpw_gwelfp, gwvs => s_cplpw_gwvs, &
         gwvsfp => s_cplpw_gwvsfp, hrfg => s_cplpw_hrfg, hwtfg => s_cplpw_hwtfg, icefg => s_cplpw_icefg, &
         iffcfg => s_cplpw_iffcfg, ifrdfg => s_cplpw_ifrdfg, ifwi => s_cplpw_ifwi, ifwk1 => s_cplpw_ifwk1, &
         ifwk2 => s_cplpw_ifwk2, ifwli => s_cplpw_ifwli, ifwo => s_cplpw_ifwo, ifws => s_cplpw_ifws, &
         ifwsc => s_cplpw_ifwsc, igifp => s_cplpw_igifp, igwi => s_cplpw_igwi, iifp => s_cplpw_iifp, &
         ilifp => s_cplpw_ilifp, infcfp => s_cplpw_infcfp, infexp => s_cplpw_infexp, inffac => s_cplpw_inffac, &
         inffp => s_cplpw_inffp, infil => s_cplpw_infil, infild => s_cplpw_infild, infilt => s_cplpw_infilt, &
         infwfp => s_cplpw_infwfp, intfw => s_cplpw_intfw, intfwm => s_cplpw_intfwm, intgrl => s_cplpw_intgrl, &
         iofp => s_cplpw_iofp, irafac => s_cplpw_irafac, irapfp => s_cplpw_irapfp, irawd => s_cplpw_irawd, &
         irawdm => s_cplpw_irawdm, irc => s_cplpw_irc, ircfp => s_cplpw_ircfp, irchno => s_cplpw_irchno, &
         ircm => s_cplpw_ircm, irdate => s_cplpw_irdate, irdmfp => s_cplpw_irdmfp, irdraw => s_cplpw_irdraw, &
         irdrfp => s_cplpw_irdrfp, irdura => s_cplpw_irdura, ireff => s_cplpw_ireff, iropfg => s_cplpw_iropfg, &
         irosvk => s_cplpw_irosvk, irpm1 => s_cplpw_irpm1, irpm2 => s_cplpw_irpm2, irrapp => s_cplpw_irrapp, &
         irrate => s_cplpw_irrate, irrcf1 => s_cplpw_irrcf1, irrcf2 => s_cplpw_irrcf2, irrcf3 => s_cplpw_irrcf3, &
         irrdem => s_cplpw_irrdem, irrgfg => s_cplpw_irrgfg, irrifp => s_cplpw_irrifp, irrinp => s_cplpw_irrinp, &
         irrsrc => s_cplpw_irrsrc, irrtgt => s_cplpw_irrtgt, irshfp => s_cplpw_irshfp, irshrt => s_cplpw_irshrt, &
         isfp => s_cplpw_isfp, ivl1 => s_cplpw_ivl1, kgw => s_cplpw_kgw, kvary => s_cplpw_kvary, &
         lelfac => s_cplpw_lelfac, lelv => s_cplpw_lelv, lgtfp => s_cplpw_lgtfp, lgtmp => s_cplpw_lgtmp, &
         llgws => s_cplpw_llgws, llifp => s_cplpw_llifp, lsno => s_cplpw_lsno, lsur => s_cplpw_lsur, &
         lzemfp => s_cplpw_lzemfp, lzet => s_cplpw_lzet, lzetfp => s_cplpw_lzetfp, lzetp => s_cplpw_lzetp, &
         lzetpm => s_cplpw_lzetpm, lzfrac => s_cplpw_lzfrac, lzi => s_cplpw_lzi, lzifp => s_cplpw_lzifp, &
         lzli => s_cplpw_lzli, lzs => s_cplpw_lzs, lzsfp => s_cplpw_lzsfp, lzsn => s_cplpw_lzsn, &
         melev => s_cplpw_melev, messu => s_cplpw_messu, mon => s_cplpw_mon, msgfl => s_cplpw_msgfl, &
         ncanpy => s_cplpw_ncanpy, ncrp => s_cplpw_ncrp, nday => s_cplpw_nday, ndays => s_cplpw_ndays, &
         nscols => s_cplpw_nscols, nsked => s_cplpw_nsked, nsrows => s_cplpw_nsrows, nsur => s_cplpw_nsur, &
         nsurfp => s_cplpw_nsurfp, nsurm => s_cplpw_nsurm, nxtmon => s_cplpw_nxtmon, packi => s_cplpw_packi, &
         pcfp => s_cplpw_pcfp, pcw => s_cplpw_pcw, perc => s_cplpw_perc, pero => s_cplpw_pero, pers => s_cplpw_pers, &
         persfp => s_cplpw_persfp, pet => s_cplpw_pet, petadj => s_cplpw_petadj, petafp => s_cplpw_petafp, &
         petfp => s_cplpw_petfp, petifp => s_cplpw_petifp, petinp => s_cplpw_petinp, petmax => s_cplpw_petmax, &
         petmin => s_cplpw_petmin, pflag => s_cplpw_pflag, pgw => s_cplpw_pgw, pifp => s_cplpw_pifp, &
         pirif => s_cplpw_pirif, pofp => s_cplpw_pofp, precfp => s_cplpw_precfp, pstfg => s_cplpw_pstfg, &
         pwcf1 => s_cplpw_pwcf1, pwcf3 => s_cplpw_pwcf3, pwcf5 => s_cplpw_pwcf5, pwcf7 => s_cplpw_pwcf7, &
         pwecnt => s_cplpw_pwecnt, pwif => s_cplpw_pwif, pwpm1 => s_cplpw_pwpm1, pwpm2 => s_cplpw_pwpm2, &
         pwpm3 => s_cplpw_pwpm3, pwpm5 => s_cplpw_pwpm5, pwst1 => s_cplpw_pwst1, pwst3 => s_cplpw_pwst3, &
         pwst4 => s_cplpw_pwst4, pwst5 => s_cplpw_pwst5, pwwcnt => s_cplpw_pwwcnt, rainf => s_cplpw_rainf, &
         rlzrat => s_cplpw_rlzrat, rnffp => s_cplpw_rnffp, rparm => s_cplpw_rparm, rpmfp => s_cplpw_rpmfp, &
         rtopfg => s_cplpw_rtopfg, rzws => s_cplpw_rzws, rzwsc => s_cplpw_rzwsc, rzwsfp => s_cplpw_rzwsfp, &
         sefp => s_cplpw_sefp, selv => s_cplpw_selv, slifp => s_cplpw_slifp, slsur => s_cplpw_slsur, &
         smsfg => s_cplpw_smsfg, snocfp => s_cplpw_snocfp, snocov => s_cplpw_snocov, snowfg => s_cplpw_snowfg, &
         sofp => s_cplpw_sofp, soild => s_cplpw_soild, soilm => s_cplpw_soilm, src => s_cplpw_src, &
         srexp => s_cplpw_srexp, srrc => s_cplpw_srrc, ssfp => s_cplpw_ssfp, supy => s_cplpw_supy, &
         supyfp => s_cplpw_supyfp, suret => s_cplpw_suret, suri => s_cplpw_suri, surifp => s_cplpw_surifp, &
         surli => s_cplpw_surli, suro => s_cplpw_suro, surs => s_cplpw_surs, surss => s_cplpw_surss, &
         surtab => s_cplpw_surtab, szonfg => s_cplpw_szonfg, taet => s_cplpw_taet, taetfp => s_cplpw_taetfp, &
         tgws => s_cplpw_tgws, tgwsfp => s_cplpw_tgwsfp, uefp => s_cplpw_uefp, uelfac => s_cplpw_uelfac, &
         uelv => s_cplpw_uelv, ulgws => s_cplpw_ulgws, ulifp => s_cplpw_ulifp, upgw => s_cplpw_upgw, &
         uunits => s_cplpw_uunits, uzet => s_cplpw_uzet, uzfg => s_cplpw_uzfg, uzi => s_cplpw_uzi, &
         uzifp => s_cplpw_uzifp, uzli => s_cplpw_uzli, uzra => s_cplpw_uzra, uzs => s_cplpw_uzs, &
         uzsfp => s_cplpw_uzsfp, uzsn => s_cplpw_uzsn, uzsnfp => s_cplpw_uzsnfp, uzsnm => s_cplpw_uzsnm, &
         vawdfg => s_cplpw_vawdfg, vcrdfg => s_cplpw_vcrdfg, vcsfg => s_cplpw_vcsfg, vifwfg => s_cplpw_vifwfg, &
         vircfg => s_cplpw_vircfg, vlefg => s_cplpw_vlefg, vnnfg => s_cplpw_vnnfg, vuzfg => s_cplpw_vuzfg, &
         watdif => s_cplpw_watdif, watin => s_cplpw_watin, wiltp => s_cplpw_wiltp, wiltpt => s_cplpw_wiltpt, &
         wyfp => s_cplpw_wyfp, wyield => s_cplpw_wyield
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         aefp, agwet, agwetp, agwi, agwli, agwo, agws, agwsfp, aifp, airtfg, airtfp, airtmp, &
         alifp, aofp, arzi, awc, &
         basefp, baset, basetp, belv, bflag, bgws, cannam, capris, cefp, cepcfp, cepe, cepo, &
         cepofp, ceps, cepsc, &
         cepscm, cepsfp, cestfp, cetfp, crdep, crdepm, crpawd, crpdat, crprdp, crpstg, csnofg, &
         datim, day, dayfg, &
         dec, deepfr, delt, delt60, delta, fdcap, fldcap, forest, fsmsfg, fzg, fzgl, gwdatm, gwel&
         , gwelfp, gwvs, &
         gwvsfp, hrfg, hwtfg, icefg, iffcfg, ifrdfg, ifwi, ifwk1, ifwk2, ifwli, ifwo, ifws, ifwsc&
         , igifp, igwi, &
         iifp, ilifp, infcfp, infexp, inffac, inffp, infil, infild, infilt, infwfp, intfw, intfwm&
         , intgrl, iofp, &
         irafac, irapfp, irawd, irawdm, irc, ircfp, irchno, ircm, irdate, irdmfp, irdraw, irdrfp, &
         irdura, ireff, &
         iropfg, irosvk, irpm1, irpm2, irrapp, irrate, irrcf1, irrcf2, irrcf3, irrdem, irrgfg, &
         irrifp, irrinp, &
         irrsrc, irrtgt, irshfp, irshrt, isfp, ivl1, kgw, kvary, lelfac, lelv, lgtfp, lgtmp, &
         llgws, llifp, lsno, &
         lsur, lzemfp, lzet, lzetfp, lzetp, lzetpm, lzfrac, lzi, lzifp, lzli, lzs, lzsfp, lzsn, &
         melev, messu, mon, &
         msgfl, ncanpy, ncrp, nday, ndays, nscols, nsked, nsrows, nsur, nsurfp, nsurm, nxtmon, &
         packi, pcfp, pcw, &
         perc, pero, pers, persfp, pet, petadj, petafp, petfp, petifp, petinp, petmax, petmin, &
         pflag, pgw, pifp, &
         pirif, pofp, precfp, pstfg, pwcf1, pwcf3, pwcf5, pwcf7, pwecnt, pwif, pwpm1, pwpm2, &
         pwpm3, pwpm5, pwst1, &
         pwst3, pwst4, pwst5, pwwcnt, rainf, rlzrat, rnffp, rparm, rpmfp, rtopfg, rzws, rzwsc, &
         rzwsfp, sefp, selv, &
         slifp, slsur, smsfg, snocfp, snocov, snowfg, sofp, soild, soilm, src, srexp, srrc, ssfp, &
         supy, supyfp, &
         suret, suri, surifp, surli, suro, surs, surss, surtab, szonfg, taet, taetfp, tgws, &
         tgwsfp, uefp, uelfac, &
         uelv, ulgws, ulifp, upgw, uunits, uzet, uzfg, uzi, uzifp, uzli, uzra, uzs, uzsfp, uzsn, &
         uzsnfp, uzsnm, &
         vawdfg, vcrdfg, vcsfg, vifwfg, vircfg, vlefg, vnnfg, vuzfg, watdif, watin, wiltp, wiltpt&
         , wyfp, wyield
END MODULE hspf_scratch_cplpw

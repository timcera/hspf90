   ! CILSN.INC
   INTEGER :: s_cilsn_airtfg, s_cilsn_snowfg, s_cilsn_iwatfg, s_cilsn_sldfg, s_cilsn_iwgfg, &
         s_cilsn_iqalfg, s_cilsn_dumz(7), s_cilsn_pflag(6), s_cilsn_bflag(6), s_cilsn_dumy(12), &
         s_cilsn_pivl, s_cilsn_bivl, s_cilsn_pyrend, s_cilsn_byrend, s_cilsn_imppfg, s_cilsn_impbfg&
         , &
         s_cilsn_uunits, s_cilsn_iunits, s_cilsn_ounits, s_cilsn_punit(2), s_cilsn_bunit(2), &
         s_cilsn_messu, s_cilsn_msgfl, s_cilsn_lsno, s_cilsn_lsid(5), s_cilsn_dumx(1), s_cilsn_nday&
         (12), &
         s_cilsn_ndays, s_cilsn_dumw(2), s_cilsn_hrfg, s_cilsn_dayfg, s_cilsn_stfg, &
         s_cilsn_edayfg, s_cilsn_emonfg, s_cilsn_epyrfg, s_cilsn_ebyrfg, s_cilsn_yr, s_cilsn_mon, &
         s_cilsn_day, s_cilsn_hr, s_cilsn_min, s_cilsn_ivl, s_cilsn_ivl1, s_cilsn_pivlno, &
         s_cilsn_bivlno, s_cilsn_nxtmon, s_cilsn_spafp, s_cilsn_spaknd, s_cilsn_spivl, &
         s_cilsn_spopno, s_cilsn_spout, s_cilsn_spnund, s_cilsn_dumgen(13), s_cilsn_precfp, &
         s_cilsn_airtfp, s_cilsn_dtgfp, s_cilsn_winmfp, s_cilsn_solrfp, s_cilsn_ccfp, s_cilsn_icefg&
         , &
         s_cilsn_snopfg, s_cilsn_vkmfg, s_cilsn_dryfg, s_cilsn_iregfg, s_cilsn_snoffg, &
         s_cilsn_rainfg, s_cilsn_hr6fg, s_cilsn_snwcnt(1), s_cilsn_snecnt(2), s_cilsn_packfp, &
         s_cilsn_pffp, s_cilsn_pwfp, s_cilsn_pifp, s_cilsn_pdepfp, s_cilsn_covxfp, s_cilsn_nhtsfp, &
         s_cilsn_xlnmfp, s_cilsn_rdpffp, s_cilsn_skycfp, s_cilsn_snocfp, s_cilsn_dullfp, &
         s_cilsn_albfp, s_cilsn_paktfp, s_cilsn_dewtfp, s_cilsn_snotfp, s_cilsn_snffp, &
         s_cilsn_prnfp, s_cilsn_snefp, s_cilsn_wyfp, s_cilsn_meltfp, s_cilsn_rnffp
   REAL :: s_cilsn_delt, s_cilsn_delt60, s_cilsn_airtmp, s_cilsn_snif(5), s_cilsn_dtmpg, &
         s_cilsn_winmov, s_cilsn_solrad, s_cilsn_svp(40), s_cilsn_lat, s_cilsn_melev, s_cilsn_shade&
         , &
         s_cilsn_snowcf, s_cilsn_covind, s_cilsn_kmelt, s_cilsn_tbase, s_cilsn_rdcsn, &
         s_cilsn_tsnow, s_cilsn_snoevp, s_cilsn_ccfact, s_cilsn_mwater, s_cilsn_mgmelt, &
         s_cilsn_kmeltm(12), s_cilsn_packf, s_cilsn_packw, s_cilsn_packi, s_cilsn_pdepth, &
         s_cilsn_covinx, s_cilsn_neghts, s_cilsn_xlnmlt, s_cilsn_rdenpf, s_cilsn_skyclr, &
         s_cilsn_snocov, s_cilsn_dull, s_cilsn_albedo, s_cilsn_paktmp, s_cilsn_dewtmp, &
         s_cilsn_snotmp, s_cilsn_snst4(5), s_cilsn_rdnsn, s_cilsn_mneghs, s_cilsn_packwc, &
         s_cilsn_neght, s_cilsn_gmeltr, s_cilsn_compct, s_cilsn_snowep, s_cilsn_mostht, s_cilsn_vap&
         , &
         s_cilsn_sncf1(5, 5), s_cilsn_sncf2(2, 5), s_cilsn_rainf
   INTEGER :: s_cilsn_dum1(3), s_cilsn_dum2(25), s_cilsn_dum3, s_cilsn_dumimp(17681)
   INTEGER :: s_cilsn_asvec(6), s_cilsn_unit(7), s_cilsn_timfg(6), s_cilsn_datim(5)
   REAL :: s_cilsn_prec, s_cilsn_snpm1(7), s_cilsn_snpm2(6), s_cilsn_snst1(7), &
         s_cilsn_snst2(5), s_cilsn_snst3(3), s_cilsn_pack, s_cilsn_snowf, s_cilsn_prain, &
         s_cilsn_snowe, s_cilsn_wyield, s_cilsn_melt, s_cilsn_pakin, s_cilsn_pakdif

   PUBLIC :: &
         s_cilsn_airtfg, s_cilsn_snowfg, s_cilsn_iwatfg, s_cilsn_sldfg, s_cilsn_iwgfg, s_cilsn_iqalfg, &
         s_cilsn_dumz, s_cilsn_pflag, s_cilsn_bflag, s_cilsn_dumy, s_cilsn_pivl, s_cilsn_bivl, s_cilsn_pyrend, &
         s_cilsn_byrend, s_cilsn_imppfg, s_cilsn_impbfg, s_cilsn_uunits, s_cilsn_iunits, s_cilsn_ounits, &
         s_cilsn_punit, s_cilsn_bunit, s_cilsn_messu, s_cilsn_msgfl, s_cilsn_lsno, s_cilsn_lsid, s_cilsn_dumx, &
         s_cilsn_nday, s_cilsn_ndays, s_cilsn_dumw, s_cilsn_hrfg, s_cilsn_dayfg, s_cilsn_stfg, s_cilsn_edayfg, &
         s_cilsn_emonfg, s_cilsn_epyrfg, s_cilsn_ebyrfg, s_cilsn_yr, s_cilsn_mon, s_cilsn_day, s_cilsn_hr, &
         s_cilsn_min, s_cilsn_ivl, s_cilsn_ivl1, s_cilsn_pivlno, s_cilsn_bivlno, s_cilsn_nxtmon, s_cilsn_spafp, &
         s_cilsn_spaknd, s_cilsn_spivl, s_cilsn_spopno, s_cilsn_spout, s_cilsn_spnund, s_cilsn_dumgen, &
         s_cilsn_precfp, s_cilsn_airtfp, s_cilsn_dtgfp, s_cilsn_winmfp, s_cilsn_solrfp, s_cilsn_ccfp, &
         s_cilsn_icefg, s_cilsn_snopfg, s_cilsn_vkmfg, s_cilsn_dryfg, s_cilsn_iregfg, s_cilsn_snoffg, &
         s_cilsn_rainfg, s_cilsn_hr6fg, s_cilsn_snwcnt, s_cilsn_snecnt, s_cilsn_packfp, s_cilsn_pffp, s_cilsn_pwfp, &
         s_cilsn_pifp, s_cilsn_pdepfp, s_cilsn_covxfp, s_cilsn_nhtsfp, s_cilsn_xlnmfp, s_cilsn_rdpffp, &
         s_cilsn_skycfp, s_cilsn_snocfp, s_cilsn_dullfp, s_cilsn_albfp, s_cilsn_paktfp, s_cilsn_dewtfp, &
         s_cilsn_snotfp, s_cilsn_snffp, s_cilsn_prnfp, s_cilsn_snefp, s_cilsn_wyfp, s_cilsn_meltfp, s_cilsn_rnffp, &
         s_cilsn_delt, s_cilsn_delt60, s_cilsn_airtmp, s_cilsn_snif, s_cilsn_dtmpg, s_cilsn_winmov, s_cilsn_solrad, &
         s_cilsn_svp, s_cilsn_lat, s_cilsn_melev, s_cilsn_shade, s_cilsn_snowcf, s_cilsn_covind, s_cilsn_kmelt, &
         s_cilsn_tbase, s_cilsn_rdcsn, s_cilsn_tsnow, s_cilsn_snoevp, s_cilsn_ccfact, s_cilsn_mwater, &
         s_cilsn_mgmelt, s_cilsn_kmeltm, s_cilsn_packf, s_cilsn_packw, s_cilsn_packi, s_cilsn_pdepth, &
         s_cilsn_covinx, s_cilsn_neghts, s_cilsn_xlnmlt, s_cilsn_rdenpf, s_cilsn_skyclr, s_cilsn_snocov, &
         s_cilsn_dull, s_cilsn_albedo, s_cilsn_paktmp, s_cilsn_dewtmp, s_cilsn_snotmp, s_cilsn_snst4, &
         s_cilsn_rdnsn, s_cilsn_mneghs, s_cilsn_packwc, s_cilsn_neght, s_cilsn_gmeltr, s_cilsn_compct, &
         s_cilsn_snowep, s_cilsn_mostht, s_cilsn_vap, s_cilsn_sncf1, s_cilsn_sncf2, s_cilsn_rainf, s_cilsn_dum1, &
         s_cilsn_dum2, s_cilsn_dum3, s_cilsn_dumimp, s_cilsn_asvec, s_cilsn_unit, s_cilsn_timfg, s_cilsn_datim, &
         s_cilsn_prec, s_cilsn_snpm1, s_cilsn_snpm2, s_cilsn_snst1, s_cilsn_snst2, s_cilsn_snst3, s_cilsn_pack, &
         s_cilsn_snowf, s_cilsn_prain, s_cilsn_snowe, s_cilsn_wyield, s_cilsn_melt, s_cilsn_pakin, s_cilsn_pakdif

   EQUIVALENCE(s_cilsn_airtfg, hspf_scratch_storage(1))
   EQUIVALENCE(s_cilsn_snowfg, hspf_scratch_storage(2))
   EQUIVALENCE(s_cilsn_iwatfg, hspf_scratch_storage(3))
   EQUIVALENCE(s_cilsn_sldfg, hspf_scratch_storage(4))
   EQUIVALENCE(s_cilsn_iwgfg, hspf_scratch_storage(5))
   EQUIVALENCE(s_cilsn_iqalfg, hspf_scratch_storage(6))
   EQUIVALENCE(s_cilsn_dumz, hspf_scratch_storage(7))
   EQUIVALENCE(s_cilsn_pflag, hspf_scratch_storage(14))
   EQUIVALENCE(s_cilsn_bflag, hspf_scratch_storage(20))
   EQUIVALENCE(s_cilsn_dumy, hspf_scratch_storage(26))
   EQUIVALENCE(s_cilsn_pivl, hspf_scratch_storage(38))
   EQUIVALENCE(s_cilsn_bivl, hspf_scratch_storage(39))
   EQUIVALENCE(s_cilsn_pyrend, hspf_scratch_storage(40))
   EQUIVALENCE(s_cilsn_byrend, hspf_scratch_storage(41))
   EQUIVALENCE(s_cilsn_imppfg, hspf_scratch_storage(42))
   EQUIVALENCE(s_cilsn_impbfg, hspf_scratch_storage(43))
   EQUIVALENCE(s_cilsn_uunits, hspf_scratch_storage(44))
   EQUIVALENCE(s_cilsn_iunits, hspf_scratch_storage(45))
   EQUIVALENCE(s_cilsn_ounits, hspf_scratch_storage(46))
   EQUIVALENCE(s_cilsn_punit, hspf_scratch_storage(47))
   EQUIVALENCE(s_cilsn_bunit, hspf_scratch_storage(49))
   EQUIVALENCE(s_cilsn_messu, hspf_scratch_storage(51))
   EQUIVALENCE(s_cilsn_msgfl, hspf_scratch_storage(52))
   EQUIVALENCE(s_cilsn_lsno, hspf_scratch_storage(53))
   EQUIVALENCE(s_cilsn_lsid, hspf_scratch_storage(54))
   EQUIVALENCE(s_cilsn_delt, hspf_scratch_storage(59))
   EQUIVALENCE(s_cilsn_delt60, hspf_scratch_storage(60))
   EQUIVALENCE(s_cilsn_dumx, hspf_scratch_storage(61))
   EQUIVALENCE(s_cilsn_nday, hspf_scratch_storage(62))
   EQUIVALENCE(s_cilsn_ndays, hspf_scratch_storage(74))
   EQUIVALENCE(s_cilsn_dumw, hspf_scratch_storage(75))
   EQUIVALENCE(s_cilsn_hrfg, hspf_scratch_storage(77))
   EQUIVALENCE(s_cilsn_dayfg, hspf_scratch_storage(78))
   EQUIVALENCE(s_cilsn_stfg, hspf_scratch_storage(79))
   EQUIVALENCE(s_cilsn_edayfg, hspf_scratch_storage(80))
   EQUIVALENCE(s_cilsn_emonfg, hspf_scratch_storage(81))
   EQUIVALENCE(s_cilsn_epyrfg, hspf_scratch_storage(82))
   EQUIVALENCE(s_cilsn_ebyrfg, hspf_scratch_storage(83))
   EQUIVALENCE(s_cilsn_yr, hspf_scratch_storage(84))
   EQUIVALENCE(s_cilsn_mon, hspf_scratch_storage(85))
   EQUIVALENCE(s_cilsn_day, hspf_scratch_storage(86))
   EQUIVALENCE(s_cilsn_hr, hspf_scratch_storage(87))
   EQUIVALENCE(s_cilsn_mIN, hspf_scratch_storage(88))
   EQUIVALENCE(s_cilsn_ivl, hspf_scratch_storage(89))
   EQUIVALENCE(s_cilsn_ivl1, hspf_scratch_storage(90))
   EQUIVALENCE(s_cilsn_pivlno, hspf_scratch_storage(91))
   EQUIVALENCE(s_cilsn_bivlno, hspf_scratch_storage(92))
   EQUIVALENCE(s_cilsn_nxtmon, hspf_scratch_storage(93))
   EQUIVALENCE(s_cilsn_spafp, hspf_scratch_storage(94))
   EQUIVALENCE(s_cilsn_spaknd, hspf_scratch_storage(95))
   EQUIVALENCE(s_cilsn_spivl, hspf_scratch_storage(96))
   EQUIVALENCE(s_cilsn_spopno, hspf_scratch_storage(97))
   EQUIVALENCE(s_cilsn_spOUT, hspf_scratch_storage(98))
   EQUIVALENCE(s_cilsn_spnund, hspf_scratch_storage(99))
   EQUIVALENCE(s_cilsn_dumgen, hspf_scratch_storage(100))
   EQUIVALENCE(s_cilsn_dum1, hspf_scratch_storage(113))
   EQUIVALENCE(s_cilsn_precfp, hspf_scratch_storage(116))
   EQUIVALENCE(s_cilsn_dum2, hspf_scratch_storage(117))
   EQUIVALENCE(s_cilsn_airtmp, hspf_scratch_storage(142))
   EQUIVALENCE(s_cilsn_dum3, hspf_scratch_storage(143))
   EQUIVALENCE(s_cilsn_airtfp, hspf_scratch_storage(144))
   EQUIVALENCE(s_cilsn_snif, hspf_scratch_storage(145))
   EQUIVALENCE(s_cilsn_dtmpg, hspf_scratch_storage(150))
   EQUIVALENCE(s_cilsn_wINmov, hspf_scratch_storage(151))
   EQUIVALENCE(s_cilsn_solrad, hspf_scratch_storage(152))
   EQUIVALENCE(s_cilsn_dtgfp, hspf_scratch_storage(153))
   EQUIVALENCE(s_cilsn_wINmfp, hspf_scratch_storage(154))
   EQUIVALENCE(s_cilsn_solrfp, hspf_scratch_storage(155))
   EQUIVALENCE(s_cilsn_ccfp, hspf_scratch_storage(156))
   EQUIVALENCE(s_cilsn_icefg, hspf_scratch_storage(157))
   EQUIVALENCE(s_cilsn_snopfg, hspf_scratch_storage(158))
   EQUIVALENCE(s_cilsn_vkmfg, hspf_scratch_storage(159))
   EQUIVALENCE(s_cilsn_svp, hspf_scratch_storage(160))
   EQUIVALENCE(s_cilsn_lat, hspf_scratch_storage(200))
   EQUIVALENCE(s_cilsn_melev, hspf_scratch_storage(201))
   EQUIVALENCE(s_cilsn_shade, hspf_scratch_storage(202))
   EQUIVALENCE(s_cilsn_snowcf, hspf_scratch_storage(203))
   EQUIVALENCE(s_cilsn_covINd, hspf_scratch_storage(204))
   EQUIVALENCE(s_cilsn_kmelt, hspf_scratch_storage(205))
   EQUIVALENCE(s_cilsn_tbase, hspf_scratch_storage(206))
   EQUIVALENCE(s_cilsn_rdcsn, hspf_scratch_storage(207))
   EQUIVALENCE(s_cilsn_tsnow, hspf_scratch_storage(208))
   EQUIVALENCE(s_cilsn_snoevp, hspf_scratch_storage(209))
   EQUIVALENCE(s_cilsn_ccfact, hspf_scratch_storage(210))
   EQUIVALENCE(s_cilsn_mwater, hspf_scratch_storage(211))
   EQUIVALENCE(s_cilsn_mgmelt, hspf_scratch_storage(212))
   EQUIVALENCE(s_cilsn_kmeltm, hspf_scratch_storage(213))
   EQUIVALENCE(s_cilsn_dryfg, hspf_scratch_storage(225))
   EQUIVALENCE(s_cilsn_iregfg, hspf_scratch_storage(226))
   EQUIVALENCE(s_cilsn_snoffg, hspf_scratch_storage(227))
   EQUIVALENCE(s_cilsn_raINfg, hspf_scratch_storage(228))
   EQUIVALENCE(s_cilsn_hr6fg, hspf_scratch_storage(229))
   EQUIVALENCE(s_cilsn_snwcnt, hspf_scratch_storage(230))
   EQUIVALENCE(s_cilsn_snecnt, hspf_scratch_storage(231))
   EQUIVALENCE(s_cilsn_packf, hspf_scratch_storage(233))
   EQUIVALENCE(s_cilsn_packw, hspf_scratch_storage(234))
   EQUIVALENCE(s_cilsn_packi, hspf_scratch_storage(235))
   EQUIVALENCE(s_cilsn_pdepth, hspf_scratch_storage(236))
   EQUIVALENCE(s_cilsn_covINx, hspf_scratch_storage(237))
   EQUIVALENCE(s_cilsn_neghts, hspf_scratch_storage(238))
   EQUIVALENCE(s_cilsn_xlnmlt, hspf_scratch_storage(239))
   EQUIVALENCE(s_cilsn_rdenpf, hspf_scratch_storage(240))
   EQUIVALENCE(s_cilsn_skyclr, hspf_scratch_storage(241))
   EQUIVALENCE(s_cilsn_snocov, hspf_scratch_storage(242))
   EQUIVALENCE(s_cilsn_dull, hspf_scratch_storage(243))
   EQUIVALENCE(s_cilsn_albedo, hspf_scratch_storage(244))
   EQUIVALENCE(s_cilsn_paktmp, hspf_scratch_storage(245))
   EQUIVALENCE(s_cilsn_dewtmp, hspf_scratch_storage(246))
   EQUIVALENCE(s_cilsn_snotmp, hspf_scratch_storage(247))
   EQUIVALENCE(s_cilsn_snst4, hspf_scratch_storage(248))
   EQUIVALENCE(s_cilsn_rdnsn, hspf_scratch_storage(253))
   EQUIVALENCE(s_cilsn_mneghs, hspf_scratch_storage(254))
   EQUIVALENCE(s_cilsn_packwc, hspf_scratch_storage(255))
   EQUIVALENCE(s_cilsn_neght, hspf_scratch_storage(256))
   EQUIVALENCE(s_cilsn_gmeltr, hspf_scratch_storage(257))
   EQUIVALENCE(s_cilsn_compct, hspf_scratch_storage(258))
   EQUIVALENCE(s_cilsn_snowep, hspf_scratch_storage(259))
   EQUIVALENCE(s_cilsn_mostht, hspf_scratch_storage(260))
   EQUIVALENCE(s_cilsn_vap, hspf_scratch_storage(261))
   EQUIVALENCE(s_cilsn_packfp, hspf_scratch_storage(262))
   EQUIVALENCE(s_cilsn_pffp, hspf_scratch_storage(263))
   EQUIVALENCE(s_cilsn_pwfp, hspf_scratch_storage(264))
   EQUIVALENCE(s_cilsn_pifp, hspf_scratch_storage(265))
   EQUIVALENCE(s_cilsn_pdepfp, hspf_scratch_storage(266))
   EQUIVALENCE(s_cilsn_covxfp, hspf_scratch_storage(267))
   EQUIVALENCE(s_cilsn_nhtsfp, hspf_scratch_storage(268))
   EQUIVALENCE(s_cilsn_xlnmfp, hspf_scratch_storage(269))
   EQUIVALENCE(s_cilsn_rdpffp, hspf_scratch_storage(270))
   EQUIVALENCE(s_cilsn_skycfp, hspf_scratch_storage(271))
   EQUIVALENCE(s_cilsn_snocfp, hspf_scratch_storage(272))
   EQUIVALENCE(s_cilsn_dullfp, hspf_scratch_storage(273))
   EQUIVALENCE(s_cilsn_albfp, hspf_scratch_storage(274))
   EQUIVALENCE(s_cilsn_paktfp, hspf_scratch_storage(275))
   EQUIVALENCE(s_cilsn_dewtfp, hspf_scratch_storage(276))
   EQUIVALENCE(s_cilsn_snotfp, hspf_scratch_storage(277))
   EQUIVALENCE(s_cilsn_sncf1, hspf_scratch_storage(278))
   EQUIVALENCE(s_cilsn_sncf2, hspf_scratch_storage(303))
   EQUIVALENCE(s_cilsn_raINf, hspf_scratch_storage(313))
   EQUIVALENCE(s_cilsn_snffp, hspf_scratch_storage(314))
   EQUIVALENCE(s_cilsn_prnfp, hspf_scratch_storage(315))
   EQUIVALENCE(s_cilsn_snefp, hspf_scratch_storage(316))
   EQUIVALENCE(s_cilsn_wyfp, hspf_scratch_storage(317))
   EQUIVALENCE(s_cilsn_meltfp, hspf_scratch_storage(318))
   EQUIVALENCE(s_cilsn_rnffp, hspf_scratch_storage(319))
   EQUIVALENCE(s_cilsn_dumimp, hspf_scratch_storage(320))
   EQUIVALENCE(s_cilsn_asvec, s_cilsn_airtfg), (s_cilsn_unit, s_cilsn_uunits), &
         (s_cilsn_timfg, s_cilsn_hrfg), (s_cilsn_datim, s_cilsn_yr), &
         (s_cilsn_prec, s_cilsn_snif), (s_cilsn_snpm1, s_cilsn_lat), &
         (s_cilsn_snpm2, s_cilsn_rdcsn), (s_cilsn_snst1, s_cilsn_packf), &
         (s_cilsn_snst2, s_cilsn_rdenpf), (s_cilsn_snst3, s_cilsn_paktmp), &
         (s_cilsn_pack, s_cilsn_snst4), (s_cilsn_snowf, s_cilsn_sncf1(1, 1)), &
         (s_cilsn_prain, s_cilsn_sncf1(2, 1)), (s_cilsn_snowe, s_cilsn_sncf1(3, 1)), &
         (s_cilsn_wyield, s_cilsn_sncf1(4, 1)), (s_cilsn_melt, s_cilsn_sncf1(5, 1)), &
         (s_cilsn_pakin, s_cilsn_sncf2(1, 1)), (s_cilsn_pakdif, s_cilsn_sncf2(2, 1))

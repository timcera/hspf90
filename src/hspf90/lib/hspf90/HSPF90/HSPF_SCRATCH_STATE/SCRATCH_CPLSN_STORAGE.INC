   ! CPLSN.INC
   INTEGER :: s_cplsn_airtfg, s_cplsn_snowfg, s_cplsn_pwatfg, s_cplsn_sedfg, s_cplsn_pstfg, &
         s_cplsn_pwgfg, s_cplsn_pqalfg, s_cplsn_mstlfg, s_cplsn_pestfg, s_cplsn_nitrfg, &
         s_cplsn_phosfg, s_cplsn_tracfg, s_cplsn_agfg, s_cplsn_pflag(12), s_cplsn_bflag(12), &
         s_cplsn_pivl, s_cplsn_bivl, s_cplsn_pyrend, s_cplsn_byrend, s_cplsn_perpfg, &
         s_cplsn_perbfg, &
         s_cplsn_uunits, s_cplsn_iunits, s_cplsn_ounits, s_cplsn_punit(2), s_cplsn_bunit(2), &
         s_cplsn_messu, s_cplsn_msgfl, s_cplsn_lsno, s_cplsn_lsid(5), s_cplsn_nday(12), &
         s_cplsn_ndays, s_cplsn_dumw(2), s_cplsn_hrfg, s_cplsn_dayfg, s_cplsn_stfg, s_cplsn_edayfg, &
         s_cplsn_emonfg, s_cplsn_epyrfg, s_cplsn_ebyrfg, s_cplsn_yr, s_cplsn_mon, s_cplsn_day, &
         s_cplsn_hr, s_cplsn_min, s_cplsn_ivl, s_cplsn_ivl1, s_cplsn_pivlno, s_cplsn_bivlno, &
         s_cplsn_nxtmon, s_cplsn_spafp, s_cplsn_spaknd, s_cplsn_spivl, s_cplsn_spopno, &
         s_cplsn_spout, s_cplsn_spnund, s_cplsn_dumgen(13), s_cplsn_precfp, s_cplsn_airtfp, &
         s_cplsn_dtgfp, s_cplsn_winmfp, s_cplsn_solrfp, s_cplsn_ccfp, s_cplsn_icefg, &
         s_cplsn_snopfg, &
         s_cplsn_vkmfg, s_cplsn_dryfg, s_cplsn_iregfg, s_cplsn_snoffg, s_cplsn_rainfg, &
         s_cplsn_hr6fg, s_cplsn_snwcnt(1), s_cplsn_snecnt(2), s_cplsn_packfp, s_cplsn_pffp, &
         s_cplsn_pwfp, s_cplsn_pifp, s_cplsn_pdepfp, s_cplsn_covxfp, s_cplsn_nhtsfp, &
         s_cplsn_xlnmfp, &
         s_cplsn_rdpffp, s_cplsn_skycfp, s_cplsn_snocfp, s_cplsn_dullfp, s_cplsn_albfp, &
         s_cplsn_paktfp, s_cplsn_dewtfp, s_cplsn_snotfp, s_cplsn_snffp, s_cplsn_prnfp, &
         s_cplsn_snefp, s_cplsn_wyfp, s_cplsn_meltfp, s_cplsn_rnffp
   REAL :: s_cplsn_delt, s_cplsn_delt60, s_cplsn_delt5, s_cplsn_airtmp, s_cplsn_snif(5), &
         s_cplsn_dtmpg, s_cplsn_winmov, s_cplsn_solrad, s_cplsn_svp(40), s_cplsn_lat, &
         s_cplsn_melev, &
         s_cplsn_shade, s_cplsn_snowcf, s_cplsn_covind, s_cplsn_kmelt, s_cplsn_tbase, &
         s_cplsn_rdcsn, s_cplsn_tsnow, s_cplsn_snoevp, s_cplsn_ccfact, s_cplsn_mwater, &
         s_cplsn_mgmelt, s_cplsn_kmeltm(12), s_cplsn_packf, s_cplsn_packw, s_cplsn_packi, &
         s_cplsn_pdepth, s_cplsn_covinx, s_cplsn_neghts, s_cplsn_xlnmlt, s_cplsn_rdenpf, &
         s_cplsn_skyclr, s_cplsn_snocov, s_cplsn_dull, s_cplsn_albedo, s_cplsn_paktmp, &
         s_cplsn_dewtmp, s_cplsn_snotmp, s_cplsn_snst4(5), s_cplsn_rdnsn, s_cplsn_mneghs, &
         s_cplsn_packwc, s_cplsn_neght, s_cplsn_gmeltr, s_cplsn_compct, s_cplsn_snowep, &
         s_cplsn_mostht, s_cplsn_vap, s_cplsn_sncf1(5, 5), s_cplsn_sncf2(2, 5), s_cplsn_rainf
   INTEGER :: s_cplsn_dum1(3), s_cplsn_dum2(25), s_cplsn_dum3, s_cplsn_dumper(17681)
   INTEGER :: s_cplsn_asvec(12), s_cplsn_unit(7), s_cplsn_timfg(6), s_cplsn_datim(5)
   REAL :: s_cplsn_prec, s_cplsn_snpm1(7), s_cplsn_snpm2(6), s_cplsn_snst1(7), &
         s_cplsn_snst2(5), s_cplsn_snst3(3), s_cplsn_pack, s_cplsn_snowf, s_cplsn_prain, &
         s_cplsn_snowe, s_cplsn_wyield, s_cplsn_melt, s_cplsn_pakin, s_cplsn_pakdif

   PUBLIC :: &
         s_cplsn_airtfg, s_cplsn_pflag, s_cplsn_bflag, s_cplsn_uunits, s_cplsn_messu, s_cplsn_msgfl, s_cplsn_lsno, &
         s_cplsn_ndays, s_cplsn_hrfg, s_cplsn_dayfg, s_cplsn_mon, s_cplsn_day, s_cplsn_hr, s_cplsn_ivl1, &
         s_cplsn_nxtmon, s_cplsn_precfp, s_cplsn_airtfp, s_cplsn_dtgfp, s_cplsn_winmfp, s_cplsn_solrfp, &
         s_cplsn_ccfp, s_cplsn_icefg, s_cplsn_snopfg, s_cplsn_vkmfg, s_cplsn_dryfg, s_cplsn_iregfg, s_cplsn_snoffg, &
         s_cplsn_rainfg, s_cplsn_hr6fg, s_cplsn_snwcnt, s_cplsn_snecnt, s_cplsn_packfp, s_cplsn_pffp, s_cplsn_pwfp, &
         s_cplsn_pifp, s_cplsn_pdepfp, s_cplsn_covxfp, s_cplsn_nhtsfp, s_cplsn_xlnmfp, s_cplsn_rdpffp, &
         s_cplsn_skycfp, s_cplsn_snocfp, s_cplsn_dullfp, s_cplsn_albfp, s_cplsn_paktfp, s_cplsn_dewtfp, &
         s_cplsn_snotfp, s_cplsn_snffp, s_cplsn_prnfp, s_cplsn_snefp, s_cplsn_wyfp, s_cplsn_meltfp, s_cplsn_rnffp, &
         s_cplsn_delt, s_cplsn_delt60, s_cplsn_airtmp, s_cplsn_snif, s_cplsn_dtmpg, s_cplsn_winmov, s_cplsn_solrad, &
         s_cplsn_svp, s_cplsn_lat, s_cplsn_melev, s_cplsn_shade, s_cplsn_snowcf, s_cplsn_covind, s_cplsn_kmelt, &
         s_cplsn_tbase, s_cplsn_rdcsn, s_cplsn_tsnow, s_cplsn_snoevp, s_cplsn_ccfact, s_cplsn_mwater, &
         s_cplsn_mgmelt, s_cplsn_kmeltm, s_cplsn_packf, s_cplsn_packw, s_cplsn_packi, s_cplsn_pdepth, &
         s_cplsn_covinx, s_cplsn_neghts, s_cplsn_xlnmlt, s_cplsn_rdenpf, s_cplsn_skyclr, s_cplsn_snocov, &
         s_cplsn_dull, s_cplsn_albedo, s_cplsn_paktmp, s_cplsn_dewtmp, s_cplsn_snotmp, s_cplsn_snst4, &
         s_cplsn_rdnsn, s_cplsn_mneghs, s_cplsn_packwc, s_cplsn_neght, s_cplsn_gmeltr, s_cplsn_compct, &
         s_cplsn_snowep, s_cplsn_mostht, s_cplsn_vap, s_cplsn_sncf1, s_cplsn_sncf2, s_cplsn_rainf, s_cplsn_datim, &
         s_cplsn_prec, s_cplsn_snpm1, s_cplsn_snpm2, s_cplsn_snst1, s_cplsn_snst2, s_cplsn_snst3, s_cplsn_pack, &
         s_cplsn_snowf, s_cplsn_prain, s_cplsn_snowe, s_cplsn_wyield, s_cplsn_melt, s_cplsn_pakin, s_cplsn_pakdif

   EQUIVALENCE &
         (s_cplsn_airtfg, hspf_scratch_storage(1)), (s_cplsn_snowfg, hspf_scratch_storage(2)), &
         (s_cplsn_pwatfg, hspf_scratch_storage(3)), (s_cplsn_sedfg, hspf_scratch_storage(4)), &
         (s_cplsn_pstfg, hspf_scratch_storage(5)), (s_cplsn_pwgfg, hspf_scratch_storage(6)), &
         (s_cplsn_pqalfg, hspf_scratch_storage(7)), (s_cplsn_mstlfg, hspf_scratch_storage(8)), &
         (s_cplsn_pestfg, hspf_scratch_storage(9)), (s_cplsn_nitrfg, hspf_scratch_storage(10)), &
         (s_cplsn_phosfg, hspf_scratch_storage(11)), (s_cplsn_tracfg, hspf_scratch_storage(12)), &
         (s_cplsn_agfg, hspf_scratch_storage(13)), (s_cplsn_pflag, hspf_scratch_storage(14)), &
         (s_cplsn_bflag, hspf_scratch_storage(26)), (s_cplsn_pivl, hspf_scratch_storage(38)), &
         (s_cplsn_bivl, hspf_scratch_storage(39)), (s_cplsn_pyrend, hspf_scratch_storage(40)), &
         (s_cplsn_byrend, hspf_scratch_storage(41)), (s_cplsn_perpfg, hspf_scratch_storage(42)), &
         (s_cplsn_perbfg, hspf_scratch_storage(43)), (s_cplsn_uunits, hspf_scratch_storage(44)), &
         (s_cplsn_iunits, hspf_scratch_storage(45)), (s_cplsn_ounits, hspf_scratch_storage(46)), &
         (s_cplsn_punit, hspf_scratch_storage(47)), (s_cplsn_bunit, hspf_scratch_storage(49)), &
         (s_cplsn_messu, hspf_scratch_storage(51)), (s_cplsn_msgfl, hspf_scratch_storage(52)), &
         (s_cplsn_lsno, hspf_scratch_storage(53)), (s_cplsn_lsid, hspf_scratch_storage(54)), &
         (s_cplsn_delt, hspf_scratch_storage(59)), (s_cplsn_delt60, hspf_scratch_storage(60)), &
         (s_cplsn_delt5, hspf_scratch_storage(61)), (s_cplsn_nday, hspf_scratch_storage(62)), &
         (s_cplsn_ndays, hspf_scratch_storage(74)), (s_cplsn_dumw, hspf_scratch_storage(75)), &
         (s_cplsn_hrfg, hspf_scratch_storage(77)), (s_cplsn_dayfg, hspf_scratch_storage(78)), &
         (s_cplsn_stfg, hspf_scratch_storage(79)), (s_cplsn_edayfg, hspf_scratch_storage(80)), &
         (s_cplsn_emonfg, hspf_scratch_storage(81)), (s_cplsn_epyrfg, hspf_scratch_storage(82)), &
         (s_cplsn_ebyrfg, hspf_scratch_storage(83)), (s_cplsn_yr, hspf_scratch_storage(84)), &
         (s_cplsn_mon, hspf_scratch_storage(85)), (s_cplsn_day, hspf_scratch_storage(86)), &
         (s_cplsn_hr, hspf_scratch_storage(87)), (s_cplsn_min, hspf_scratch_storage(88)), &
         (s_cplsn_ivl, hspf_scratch_storage(89)), (s_cplsn_ivl1, hspf_scratch_storage(90)), &
         (s_cplsn_pivlno, hspf_scratch_storage(91)), (s_cplsn_bivlno, hspf_scratch_storage(92)), &
         (s_cplsn_nxtmon, hspf_scratch_storage(93)), (s_cplsn_spafp, hspf_scratch_storage(94)), &
         (s_cplsn_spaknd, hspf_scratch_storage(95)), (s_cplsn_spivl, hspf_scratch_storage(96)), &
         (s_cplsn_spopno, hspf_scratch_storage(97)), (s_cplsn_spout, hspf_scratch_storage(98)), &
         (s_cplsn_spnund, hspf_scratch_storage(99)), (s_cplsn_dumgen, hspf_scratch_storage(100)), &
         (s_cplsn_dum1, hspf_scratch_storage(113)), (s_cplsn_precfp, hspf_scratch_storage(116)), &
         (s_cplsn_dum2, hspf_scratch_storage(117)), (s_cplsn_airtmp, hspf_scratch_storage(142)), &
         (s_cplsn_dum3, hspf_scratch_storage(143)), (s_cplsn_airtfp, hspf_scratch_storage(144)), &
         (s_cplsn_snif, hspf_scratch_storage(145)), (s_cplsn_dtmpg, hspf_scratch_storage(150)), &
         (s_cplsn_winmov, hspf_scratch_storage(151)), (s_cplsn_solrad, hspf_scratch_storage(152)), &
         (s_cplsn_dtgfp, hspf_scratch_storage(153)), (s_cplsn_winmfp, hspf_scratch_storage(154)), &
         (s_cplsn_solrfp, hspf_scratch_storage(155)), (s_cplsn_ccfp, hspf_scratch_storage(156)), &
         (s_cplsn_icefg, hspf_scratch_storage(157)), (s_cplsn_snopfg, hspf_scratch_storage(158)), &
         (s_cplsn_vkmfg, hspf_scratch_storage(159)), (s_cplsn_svp, hspf_scratch_storage(160)), &
         (s_cplsn_lat, hspf_scratch_storage(200)), (s_cplsn_melev, hspf_scratch_storage(201)), &
         (s_cplsn_shade, hspf_scratch_storage(202)), (s_cplsn_snowcf, hspf_scratch_storage(203)), &
         (s_cplsn_covind, hspf_scratch_storage(204)), (s_cplsn_kmelt, hspf_scratch_storage(205)), &
         (s_cplsn_tbase, hspf_scratch_storage(206)), (s_cplsn_rdcsn, hspf_scratch_storage(207)), &
         (s_cplsn_tsnow, hspf_scratch_storage(208)), (s_cplsn_snoevp, hspf_scratch_storage(209)), &
         (s_cplsn_ccfact, hspf_scratch_storage(210)), (s_cplsn_mwater, hspf_scratch_storage(211)), &
         (s_cplsn_mgmelt, hspf_scratch_storage(212)), (s_cplsn_kmeltm, hspf_scratch_storage(213)), &
         (s_cplsn_dryfg, hspf_scratch_storage(225)), (s_cplsn_iregfg, hspf_scratch_storage(226)), &
         (s_cplsn_snoffg, hspf_scratch_storage(227)), (s_cplsn_rainfg, hspf_scratch_storage(228)), &
         (s_cplsn_hr6fg, hspf_scratch_storage(229)), (s_cplsn_snwcnt, hspf_scratch_storage(230)), &
         (s_cplsn_snecnt, hspf_scratch_storage(231)), (s_cplsn_packf, hspf_scratch_storage(233)), &
         (s_cplsn_packw, hspf_scratch_storage(234)), (s_cplsn_packi, hspf_scratch_storage(235)), &
         (s_cplsn_pdepth, hspf_scratch_storage(236)), (s_cplsn_covinx, hspf_scratch_storage(237)), &
         (s_cplsn_neghts, hspf_scratch_storage(238)), (s_cplsn_xlnmlt, hspf_scratch_storage(239)), &
         (s_cplsn_rdenpf, hspf_scratch_storage(240)), (s_cplsn_skyclr, hspf_scratch_storage(241)), &
         (s_cplsn_snocov, hspf_scratch_storage(242)), (s_cplsn_dull, hspf_scratch_storage(243)), &
         (s_cplsn_albedo, hspf_scratch_storage(244)), (s_cplsn_paktmp, hspf_scratch_storage(245)), &
         (s_cplsn_dewtmp, hspf_scratch_storage(246)), (s_cplsn_snotmp, hspf_scratch_storage(247)), &
         (s_cplsn_snst4, hspf_scratch_storage(248)), (s_cplsn_rdnsn, hspf_scratch_storage(253)), &
         (s_cplsn_mneghs, hspf_scratch_storage(254)), (s_cplsn_packwc, hspf_scratch_storage(255)), &
         (s_cplsn_neght, hspf_scratch_storage(256)), (s_cplsn_gmeltr, hspf_scratch_storage(257)), &
         (s_cplsn_compct, hspf_scratch_storage(258)), (s_cplsn_snowep, hspf_scratch_storage(259)), &
         (s_cplsn_mostht, hspf_scratch_storage(260)), (s_cplsn_vap, hspf_scratch_storage(261)), &
         (s_cplsn_packfp, hspf_scratch_storage(262)), (s_cplsn_pffp, hspf_scratch_storage(263)), &
         (s_cplsn_pwfp, hspf_scratch_storage(264)), (s_cplsn_pifp, hspf_scratch_storage(265)), &
         (s_cplsn_pdepfp, hspf_scratch_storage(266)), (s_cplsn_covxfp, hspf_scratch_storage(267)), &
         (s_cplsn_nhtsfp, hspf_scratch_storage(268)), (s_cplsn_xlnmfp, hspf_scratch_storage(269)), &
         (s_cplsn_rdpffp, hspf_scratch_storage(270)), (s_cplsn_skycfp, hspf_scratch_storage(271)), &
         (s_cplsn_snocfp, hspf_scratch_storage(272)), (s_cplsn_dullfp, hspf_scratch_storage(273)), &
         (s_cplsn_albfp, hspf_scratch_storage(274)), (s_cplsn_paktfp, hspf_scratch_storage(275)), &
         (s_cplsn_dewtfp, hspf_scratch_storage(276)), (s_cplsn_snotfp, hspf_scratch_storage(277)), &
         (s_cplsn_sncf1, hspf_scratch_storage(278)), (s_cplsn_sncf2, hspf_scratch_storage(303)), &
         (s_cplsn_rainf, hspf_scratch_storage(313)), (s_cplsn_snffp, hspf_scratch_storage(314)), &
         (s_cplsn_prnfp, hspf_scratch_storage(315)), (s_cplsn_snefp, hspf_scratch_storage(316)), &
         (s_cplsn_wyfp, hspf_scratch_storage(317)), (s_cplsn_meltfp, hspf_scratch_storage(318)), &
         (s_cplsn_rnffp, hspf_scratch_storage(319)), (s_cplsn_dumper, hspf_scratch_storage(320))
   EQUIVALENCE(s_cplsn_asvec, s_cplsn_airtfg), (s_cplsn_unit, s_cplsn_uunits), (s_cplsn_timfg, &
         s_cplsn_hrfg), (s_cplsn_datim, s_cplsn_yr), (s_cplsn_prec, s_cplsn_snif), (s_cplsn_snpm1, &
         s_cplsn_lat), (s_cplsn_snpm2, s_cplsn_rdcsn), (s_cplsn_snst1, s_cplsn_packf), (&
         s_cplsn_snst2, &
         s_cplsn_rdenpf), (s_cplsn_snst3, s_cplsn_paktmp), (s_cplsn_pack, &
         s_cplsn_snst4), (s_cplsn_snowf, s_cplsn_sncf1(1, 1)), (s_cplsn_prain, s_cplsn_sncf1(2, 1))&
         , (&
         s_cplsn_snowe, s_cplsn_sncf1(3, 1)), (s_cplsn_wyield, s_cplsn_sncf1(4, 1)), (s_cplsn_melt, &
         s_cplsn_sncf1(5, 1)), (s_cplsn_pakin, s_cplsn_sncf2(1, 1)), (s_cplsn_pakdif, &
         s_cplsn_sncf2(2, 1))

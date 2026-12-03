   ! CPLSE.INC
   INTEGER :: s_cplse_airtfg, s_cplse_snowfg, s_cplse_pwatfg, s_cplse_sedfg, s_cplse_pstfg, &
         s_cplse_pwgfg, s_cplse_pqalfg, s_cplse_mstlfg, s_cplse_pestfg, s_cplse_nitrfg, &
         s_cplse_phosfg, s_cplse_tracfg, s_cplse_agfg, s_cplse_pflag(12), s_cplse_bflag(12), &
         s_cplse_pivl, s_cplse_bivl, s_cplse_pyrend, s_cplse_byrend, s_cplse_perpfg, &
         s_cplse_perbfg, &
         s_cplse_uunits, s_cplse_iunits, s_cplse_ounits, s_cplse_punit(2), s_cplse_bunit(2), &
         s_cplse_messu, s_cplse_msgfl, s_cplse_lsno, s_cplse_lsid(5), s_cplse_nday(12), &
         s_cplse_ndays, s_cplse_dumw(2), s_cplse_hrfg, s_cplse_dayfg, s_cplse_stfg, s_cplse_edayfg, &
         s_cplse_emonfg, s_cplse_epyrfg, s_cplse_ebyrfg, s_cplse_yr, s_cplse_mon, s_cplse_day, &
         s_cplse_hr, s_cplse_min, s_cplse_ivl, s_cplse_ivl1, s_cplse_pivlno, s_cplse_bivlno, &
         s_cplse_nxtmon, s_cplse_spafp, s_cplse_spaknd, s_cplse_spivl, s_cplse_spopno, &
         s_cplse_spout, s_cplse_spnund, s_cplse_dumgen(13), s_cplse_precfp, s_cplse_snocfp, &
         s_cplse_rnffp, s_cplse_csnofg, s_cplse_ncanpy, s_cplse_ssfp, s_cplse_sofp, s_cplse_slsdfp, &
         s_cplse_covmfp(5), s_cplse_crvfg, s_cplse_vsivfg, s_cplse_sdopfg, s_cplse_drydfg, &
         s_cplse_detsfp, s_cplse_stcfp, s_cplse_covrfp, s_cplse_wsdfp, s_cplse_csdfp, &
         s_cplse_sosdfp, s_cplse_detfp, s_cplse_nvsifp
   REAL :: s_cplse_delt, s_cplse_delt60, s_cplse_delt5, s_cplse_preca, s_cplse_snocov, &
         s_cplse_rainf, s_cplse_surs, s_cplse_pwcf1(6, 5), s_cplse_sdif(5), s_cplse_smpf, &
         s_cplse_krer, s_cplse_jrer, s_cplse_affix, s_cplse_kser, s_cplse_jser, s_cplse_kger, &
         s_cplse_jger, s_cplse_coverm(12, 5), s_cplse_nvsim(12), s_cplse_dets, s_cplse_stcap, &
         s_cplse_cover(5), s_cplse_sdcf1(2, 5), s_cplse_sosed, s_cplse_sdcf3(2, 5)
   INTEGER :: s_cplse_dum1, s_cplse_dum2, s_cplse_dum3(125), s_cplse_dum4(29), &
         s_cplse_dum5(40), &
         s_cplse_dum6(5), s_cplse_dum7(48), s_cplse_dum8(12), s_cplse_dum9(557), &
         s_cplse_dum10(40), s_cplse_dum11(11), s_cplse_dum12(162), s_cplse_dum13(41), &
         s_cplse_dumper(16644)
   INTEGER :: s_cplse_asvec(12), s_cplse_unit(7), s_cplse_timfg(6), s_cplse_datim(5), &
         s_cplse_sedpm1(3)
   REAL :: s_cplse_suro, s_cplse_slsed, s_cplse_wssd, s_cplse_scrsd, s_cplse_det, &
         s_cplse_nvsi

   PUBLIC :: &
         s_cplse_snowfg, s_cplse_pwatfg, s_cplse_pflag, s_cplse_bflag, s_cplse_uunits, s_cplse_messu, &
         s_cplse_msgfl, s_cplse_lsno, s_cplse_ndays, s_cplse_dayfg, s_cplse_mon, s_cplse_day, s_cplse_ivl1, &
         s_cplse_nxtmon, s_cplse_precfp, s_cplse_snocfp, s_cplse_rnffp, s_cplse_csnofg, s_cplse_ncanpy, &
         s_cplse_ssfp, s_cplse_sofp, s_cplse_slsdfp, s_cplse_covmfp, s_cplse_crvfg, s_cplse_vsivfg, s_cplse_sdopfg, &
         s_cplse_drydfg, s_cplse_detsfp, s_cplse_stcfp, s_cplse_covrfp, s_cplse_wsdfp, s_cplse_csdfp, &
         s_cplse_sosdfp, s_cplse_detfp, s_cplse_nvsifp, s_cplse_delt, s_cplse_delt60, s_cplse_snocov, &
         s_cplse_rainf, s_cplse_surs, s_cplse_sdif, s_cplse_smpf, s_cplse_krer, s_cplse_jrer, s_cplse_affix, &
         s_cplse_kser, s_cplse_jser, s_cplse_kger, s_cplse_jger, s_cplse_coverm, s_cplse_nvsim, s_cplse_dets, &
         s_cplse_stcap, s_cplse_cover, s_cplse_sdcf1, s_cplse_sosed, s_cplse_sdcf3, s_cplse_datim, s_cplse_sedpm1, &
         s_cplse_suro, s_cplse_slsed, s_cplse_wssd, s_cplse_scrsd, s_cplse_det, s_cplse_nvsi

   EQUIVALENCE &
         (s_cplse_airtfg, hspf_scratch_storage(1)), (s_cplse_snowfg, hspf_scratch_storage(2)), &
         (s_cplse_pwatfg, hspf_scratch_storage(3)), (s_cplse_sedfg, hspf_scratch_storage(4)), &
         (s_cplse_pstfg, hspf_scratch_storage(5)), (s_cplse_pwgfg, hspf_scratch_storage(6)), &
         (s_cplse_pqalfg, hspf_scratch_storage(7)), (s_cplse_mstlfg, hspf_scratch_storage(8)), &
         (s_cplse_pestfg, hspf_scratch_storage(9)), (s_cplse_nitrfg, hspf_scratch_storage(10)), &
         (s_cplse_phosfg, hspf_scratch_storage(11)), (s_cplse_tracfg, hspf_scratch_storage(12)), &
         (s_cplse_agfg, hspf_scratch_storage(13)), (s_cplse_pflag, hspf_scratch_storage(14)), &
         (s_cplse_bflag, hspf_scratch_storage(26)), (s_cplse_pivl, hspf_scratch_storage(38)), &
         (s_cplse_bivl, hspf_scratch_storage(39)), (s_cplse_pyrend, hspf_scratch_storage(40)), &
         (s_cplse_byrend, hspf_scratch_storage(41)), (s_cplse_perpfg, hspf_scratch_storage(42)), &
         (s_cplse_perbfg, hspf_scratch_storage(43)), (s_cplse_uunits, hspf_scratch_storage(44)), &
         (s_cplse_iunits, hspf_scratch_storage(45)), (s_cplse_ounits, hspf_scratch_storage(46)), &
         (s_cplse_punit, hspf_scratch_storage(47)), (s_cplse_bunit, hspf_scratch_storage(49)), &
         (s_cplse_messu, hspf_scratch_storage(51)), (s_cplse_msgfl, hspf_scratch_storage(52)), &
         (s_cplse_lsno, hspf_scratch_storage(53)), (s_cplse_lsid, hspf_scratch_storage(54)), &
         (s_cplse_delt, hspf_scratch_storage(59)), (s_cplse_delt60, hspf_scratch_storage(60)), &
         (s_cplse_delt5, hspf_scratch_storage(61)), (s_cplse_nday, hspf_scratch_storage(62)), &
         (s_cplse_ndays, hspf_scratch_storage(74)), (s_cplse_dumw, hspf_scratch_storage(75)), &
         (s_cplse_hrfg, hspf_scratch_storage(77)), (s_cplse_dayfg, hspf_scratch_storage(78)), &
         (s_cplse_stfg, hspf_scratch_storage(79)), (s_cplse_edayfg, hspf_scratch_storage(80)), &
         (s_cplse_emonfg, hspf_scratch_storage(81)), (s_cplse_epyrfg, hspf_scratch_storage(82)), &
         (s_cplse_ebyrfg, hspf_scratch_storage(83)), (s_cplse_yr, hspf_scratch_storage(84)), &
         (s_cplse_mon, hspf_scratch_storage(85)), (s_cplse_day, hspf_scratch_storage(86)), &
         (s_cplse_hr, hspf_scratch_storage(87)), (s_cplse_min, hspf_scratch_storage(88)), &
         (s_cplse_ivl, hspf_scratch_storage(89)), (s_cplse_ivl1, hspf_scratch_storage(90)), &
         (s_cplse_pivlno, hspf_scratch_storage(91)), (s_cplse_bivlno, hspf_scratch_storage(92)), &
         (s_cplse_nxtmon, hspf_scratch_storage(93)), (s_cplse_spafp, hspf_scratch_storage(94)), &
         (s_cplse_spaknd, hspf_scratch_storage(95)), (s_cplse_spivl, hspf_scratch_storage(96)), &
         (s_cplse_spopno, hspf_scratch_storage(97)), (s_cplse_spout, hspf_scratch_storage(98)), &
         (s_cplse_spnund, hspf_scratch_storage(99)), (s_cplse_dumgen, hspf_scratch_storage(100)), &
         (s_cplse_dum1, hspf_scratch_storage(113)), (s_cplse_preca, hspf_scratch_storage(114)), &
         (s_cplse_dum2, hspf_scratch_storage(115)), (s_cplse_precfp, hspf_scratch_storage(116)), &
         (s_cplse_dum3, hspf_scratch_storage(117)), (s_cplse_snocov, hspf_scratch_storage(242)), &
         (s_cplse_dum4, hspf_scratch_storage(243)), (s_cplse_snocfp, hspf_scratch_storage(272)), &
         (s_cplse_dum5, hspf_scratch_storage(273)), (s_cplse_rainf, hspf_scratch_storage(313)), &
         (s_cplse_dum6, hspf_scratch_storage(314)), (s_cplse_rnffp, hspf_scratch_storage(319)), &
         (s_cplse_dum7, hspf_scratch_storage(320)), (s_cplse_csnofg, hspf_scratch_storage(368)), &
         (s_cplse_dum8, hspf_scratch_storage(369)), (s_cplse_ncanpy, hspf_scratch_storage(381)), &
         (s_cplse_dum9, hspf_scratch_storage(382)), (s_cplse_surs, hspf_scratch_storage(939)), &
         (s_cplse_dum10, hspf_scratch_storage(940)), (s_cplse_ssfp, hspf_scratch_storage(980)), &
         (s_cplse_dum11, hspf_scratch_storage(981)), (s_cplse_pwcf1, hspf_scratch_storage(992)), &
         (s_cplse_dum12, hspf_scratch_storage(1022)), (s_cplse_sofp, hspf_scratch_storage(1184)), &
         (s_cplse_dum13, hspf_scratch_storage(1185)), (s_cplse_sdif, hspf_scratch_storage(1226)), &
         (s_cplse_slsdfp, hspf_scratch_storage(1231)), (s_cplse_covmfp, hspf_scratch_storage(1232))&
         , &
         (s_cplse_crvfg, hspf_scratch_storage(1237)), (s_cplse_vsivfg, hspf_scratch_storage(1238)), &
         (s_cplse_sdopfg, hspf_scratch_storage(1239)), (s_cplse_smpf, hspf_scratch_storage(1240)), &
         (s_cplse_krer, hspf_scratch_storage(1241)), (s_cplse_jrer, hspf_scratch_storage(1242)), &
         (s_cplse_affix, hspf_scratch_storage(1243)), (s_cplse_kser, hspf_scratch_storage(1244)), &
         (s_cplse_jser, hspf_scratch_storage(1245)), (s_cplse_kger, hspf_scratch_storage(1246)), &
         (s_cplse_jger, hspf_scratch_storage(1247)), (s_cplse_coverm, hspf_scratch_storage(1248)), &
         (s_cplse_nvsim, hspf_scratch_storage(1308)), (s_cplse_drydfg, hspf_scratch_storage(1320)), &
         (s_cplse_dets, hspf_scratch_storage(1321)), (s_cplse_stcap, hspf_scratch_storage(1322)), &
         (s_cplse_cover, hspf_scratch_storage(1323)), (s_cplse_detsfp, hspf_scratch_storage(1328)), &
         (s_cplse_stcfp, hspf_scratch_storage(1329)), (s_cplse_covrfp, hspf_scratch_storage(1330)), &
         (s_cplse_sdcf1, hspf_scratch_storage(1331)), (s_cplse_sosed, hspf_scratch_storage(1341)), &
         (s_cplse_sdcf3, hspf_scratch_storage(1342)), (s_cplse_wsdfp, hspf_scratch_storage(1352)), &
         (s_cplse_csdfp, hspf_scratch_storage(1353)), (s_cplse_sosdfp, hspf_scratch_storage(1354)), &
         (s_cplse_detfp, hspf_scratch_storage(1355)), (s_cplse_nvsifp, hspf_scratch_storage(1356)), &
         (s_cplse_dumper, hspf_scratch_storage(1357))
   EQUIVALENCE(s_cplse_asvec, s_cplse_airtfg), (s_cplse_unit, s_cplse_uunits), (s_cplse_timfg, &
         s_cplse_hrfg), (s_cplse_datim, s_cplse_yr), (s_cplse_suro, s_cplse_pwcf1(2, 1)), (&
         s_cplse_slsed, &
         s_cplse_sdif), (s_cplse_sedpm1, s_cplse_crvfg), (s_cplse_wssd, &
         s_cplse_sdcf1(1, 1)), (s_cplse_scrsd, s_cplse_sdcf1(2, 1)), (s_cplse_det, s_cplse_sdcf3(1, &
         1)), (s_cplse_nvsi, s_cplse_sdcf3(2, 1))

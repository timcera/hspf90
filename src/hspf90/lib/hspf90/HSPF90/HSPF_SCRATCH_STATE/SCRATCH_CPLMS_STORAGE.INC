   ! CPLMS.INC
   INTEGER :: s_cplms_airtfg, s_cplms_snowfg, s_cplms_pwatfg, s_cplms_sedfg, s_cplms_pstfg, &
         s_cplms_pwgfg, s_cplms_pqalfg, s_cplms_mstlfg, s_cplms_pestfg, s_cplms_nitrfg, &
         s_cplms_phosfg, s_cplms_tracfg, s_cplms_agfg, s_cplms_pflag(12), s_cplms_bflag(12), &
         s_cplms_pivl, s_cplms_bivl, s_cplms_pyrend, s_cplms_byrend, s_cplms_perpfg, &
         s_cplms_perbfg, s_cplms_uunits, s_cplms_iunits, s_cplms_ounits, s_cplms_punit(2), &
         s_cplms_bunit(2), s_cplms_messu, s_cplms_msgfl, s_cplms_lsno, s_cplms_lsid(5), &
         s_cplms_nday(12), s_cplms_ndays, s_cplms_dumw(2), s_cplms_hrfg, s_cplms_dayfg, &
         s_cplms_stfg, s_cplms_edayfg, s_cplms_emonfg, s_cplms_epyrfg, s_cplms_ebyrfg, &
         s_cplms_yr, s_cplms_mon, s_cplms_day, s_cplms_hr, s_cplms_min, s_cplms_ivl, &
         s_cplms_ivl1, s_cplms_pivlno, s_cplms_bivlno, s_cplms_nxtmon, s_cplms_spafp, &
         s_cplms_spaknd, s_cplms_spivl, s_cplms_spopno, s_cplms_spout, s_cplms_spnund, &
         s_cplms_dumgen(13), s_cplms_vuzfg, s_cplms_ssfp, s_cplms_uzsfp, s_cplms_isfp, &
         s_cplms_lzsfp, s_cplms_agwsfp, s_cplms_sofp, s_cplms_iofp, s_cplms_aofp, &
         s_cplms_igifp, s_cplms_iifp, s_cplms_uzifp, s_cplms_inffp, s_cplms_pcfp, s_cplms_aifp, &
         s_cplms_surifp, s_cplms_irdmfp, s_cplms_mstfp(5), s_cplms_fracfp(8)
   REAL :: s_cplms_delt, s_cplms_delt60, s_cplms_delt5, s_cplms_lzsn, s_cplms_uzsnm(12), &
         s_cplms_surs, s_cplms_uzs, s_cplms_ifws, s_cplms_lzs, s_cplms_agws, s_cplms_uzsn, &
         s_cplms_surss, s_cplms_pwcf1(6, 5), s_cplms_pwcf5(6, 5), s_cplms_suri, s_cplms_cfinma, &
         s_cplms_slmpf, s_cplms_ulpf, s_cplms_llpf, s_cplms_mst(5), s_cplms_frac(8)
   INTEGER :: s_cplms_dum1(259), s_cplms_dum2(167), s_cplms_dum3(91), s_cplms_dum4(295), &
         s_cplms_dum5(15), s_cplms_dum6(4), s_cplms_dum7(15), s_cplms_dum8(7), s_cplms_dum9(60), &
         s_cplms_dum10(15), s_cplms_dum11(56), s_cplms_dum12, s_cplms_dum13(19), s_cplms_dum14, &
         s_cplms_dum15(2414), s_cplms_dumper(14341)
   INTEGER :: s_cplms_asvec(12), s_cplms_unit(7), s_cplms_timfg(6), s_cplms_datim(5)
   REAL :: s_cplms_suro, s_cplms_ifwo, s_cplms_agwo, s_cplms_igwi, s_cplms_ifwi, s_cplms_uzi, &
         s_cplms_infil, s_cplms_perc, s_cplms_agwi, s_cplms_mstpm(3)

   PUBLIC :: &
         s_cplms_pwatfg, s_cplms_pflag, s_cplms_bflag, s_cplms_uunits, s_cplms_messu, s_cplms_msgfl, s_cplms_lsno, &
         s_cplms_ndays, s_cplms_dayfg, s_cplms_mon, s_cplms_day, s_cplms_ivl1, s_cplms_nxtmon, s_cplms_vuzfg, &
         s_cplms_ssfp, s_cplms_uzsfp, s_cplms_isfp, s_cplms_lzsfp, s_cplms_agwsfp, s_cplms_sofp, s_cplms_iofp, &
         s_cplms_aofp, s_cplms_igifp, s_cplms_iifp, s_cplms_uzifp, s_cplms_inffp, s_cplms_pcfp, s_cplms_aifp, &
         s_cplms_surifp, s_cplms_mstfp, s_cplms_fracfp, s_cplms_lzsn, s_cplms_uzsnm, s_cplms_surs, s_cplms_uzs, &
         s_cplms_ifws, s_cplms_lzs, s_cplms_agws, s_cplms_uzsn, s_cplms_surss, s_cplms_suri, s_cplms_cfinma, &
         s_cplms_slmpf, s_cplms_ulpf, s_cplms_llpf, s_cplms_mst, s_cplms_frac, s_cplms_datim, s_cplms_suro, &
         s_cplms_ifwo, s_cplms_agwo, s_cplms_igwi, s_cplms_ifwi, s_cplms_uzi, s_cplms_infil, s_cplms_perc, &
         s_cplms_agwi, s_cplms_mstpm

   EQUIVALENCE &
         (s_cplms_airtfg, hspf_scratch_storage(1)), (s_cplms_snowfg, hspf_scratch_storage(2)), &
         (s_cplms_pwatfg, hspf_scratch_storage(3)), (s_cplms_sedfg, hspf_scratch_storage(4)), &
         (s_cplms_pstfg, hspf_scratch_storage(5)), (s_cplms_pwgfg, hspf_scratch_storage(6)), &
         (s_cplms_pqalfg, hspf_scratch_storage(7)), (s_cplms_mstlfg, hspf_scratch_storage(8)), &
         (s_cplms_pestfg, hspf_scratch_storage(9)), (s_cplms_nitrfg, hspf_scratch_storage(10)), &
         (s_cplms_phosfg, hspf_scratch_storage(11)), (s_cplms_tracfg, hspf_scratch_storage(12)), &
         (s_cplms_agfg, hspf_scratch_storage(13)), (s_cplms_pflag, hspf_scratch_storage(14)), &
         (s_cplms_bflag, hspf_scratch_storage(26)), (s_cplms_pivl, hspf_scratch_storage(38)), &
         (s_cplms_bivl, hspf_scratch_storage(39)), (s_cplms_pyrend, hspf_scratch_storage(40)), &
         (s_cplms_byrend, hspf_scratch_storage(41)), (s_cplms_perpfg, hspf_scratch_storage(42)), &
         (s_cplms_perbfg, hspf_scratch_storage(43)), (s_cplms_uunits, hspf_scratch_storage(44)), &
         (s_cplms_iunits, hspf_scratch_storage(45)), (s_cplms_ounits, hspf_scratch_storage(46)), &
         (s_cplms_punit, hspf_scratch_storage(47)), (s_cplms_bunit, hspf_scratch_storage(49)), &
         (s_cplms_messu, hspf_scratch_storage(51)), (s_cplms_msgfl, hspf_scratch_storage(52)), &
         (s_cplms_lsno, hspf_scratch_storage(53)), (s_cplms_lsid, hspf_scratch_storage(54)), &
         (s_cplms_delt, hspf_scratch_storage(59)), (s_cplms_delt60, hspf_scratch_storage(60)), &
         (s_cplms_delt5, hspf_scratch_storage(61)), (s_cplms_nday, hspf_scratch_storage(62)), &
         (s_cplms_ndays, hspf_scratch_storage(74)), (s_cplms_dumw, hspf_scratch_storage(75)), &
         (s_cplms_hrfg, hspf_scratch_storage(77)), (s_cplms_dayfg, hspf_scratch_storage(78)), &
         (s_cplms_stfg, hspf_scratch_storage(79)), (s_cplms_edayfg, hspf_scratch_storage(80)), &
         (s_cplms_emonfg, hspf_scratch_storage(81)), (s_cplms_epyrfg, hspf_scratch_storage(82)), &
         (s_cplms_ebyrfg, hspf_scratch_storage(83)), (s_cplms_yr, hspf_scratch_storage(84)), &
         (s_cplms_mon, hspf_scratch_storage(85)), (s_cplms_day, hspf_scratch_storage(86)), &
         (s_cplms_hr, hspf_scratch_storage(87)), (s_cplms_min, hspf_scratch_storage(88)), &
         (s_cplms_ivl, hspf_scratch_storage(89)), (s_cplms_ivl1, hspf_scratch_storage(90)), &
         (s_cplms_pivlno, hspf_scratch_storage(91)), (s_cplms_bivlno, hspf_scratch_storage(92)), &
         (s_cplms_nxtmon, hspf_scratch_storage(93)), (s_cplms_spafp, hspf_scratch_storage(94)), &
         (s_cplms_spaknd, hspf_scratch_storage(95)), (s_cplms_spivl, hspf_scratch_storage(96)), &
         (s_cplms_spopno, hspf_scratch_storage(97)), (s_cplms_spout, hspf_scratch_storage(98)), &
         (s_cplms_spnund, hspf_scratch_storage(99)), (s_cplms_dumgen, hspf_scratch_storage(100)), &
         (s_cplms_dum1, hspf_scratch_storage(113)), (s_cplms_vuzfg, hspf_scratch_storage(372)), &
         (s_cplms_dum2, hspf_scratch_storage(373)), (s_cplms_lzsn, hspf_scratch_storage(540)), &
         (s_cplms_dum3, hspf_scratch_storage(541)), (s_cplms_uzsnm, hspf_scratch_storage(632)), &
         (s_cplms_dum4, hspf_scratch_storage(644)), (s_cplms_surs, hspf_scratch_storage(939)), &
         (s_cplms_uzs, hspf_scratch_storage(940)), (s_cplms_ifws, hspf_scratch_storage(941)), &
         (s_cplms_lzs, hspf_scratch_storage(942)), (s_cplms_agws, hspf_scratch_storage(943)), &
         (s_cplms_dum5, hspf_scratch_storage(944)), (s_cplms_uzsn, hspf_scratch_storage(959)), &
         (s_cplms_dum6, hspf_scratch_storage(960)), (s_cplms_surss, hspf_scratch_storage(964)), &
         (s_cplms_dum7, hspf_scratch_storage(965)), (s_cplms_ssfp, hspf_scratch_storage(980)), &
         (s_cplms_uzsfp, hspf_scratch_storage(981)), (s_cplms_isfp, hspf_scratch_storage(982)), &
         (s_cplms_lzsfp, hspf_scratch_storage(983)), (s_cplms_agwsfp, hspf_scratch_storage(984)), &
         (s_cplms_dum8, hspf_scratch_storage(985)), (s_cplms_pwcf1, hspf_scratch_storage(992)), &
         (s_cplms_dum9, hspf_scratch_storage(1022)), (s_cplms_pwcf5, hspf_scratch_storage(1082)), &
         (s_cplms_dum10, hspf_scratch_storage(1112)), (s_cplms_suri, hspf_scratch_storage(1127)), &
         (s_cplms_dum11, hspf_scratch_storage(1128)), (s_cplms_sofp, hspf_scratch_storage(1184)), &
         (s_cplms_iofp, hspf_scratch_storage(1185)), (s_cplms_aofp, hspf_scratch_storage(1186)), &
         (s_cplms_dum12, hspf_scratch_storage(1187)), (s_cplms_igifp, hspf_scratch_storage(1188)), &
         (s_cplms_dum13, hspf_scratch_storage(1189)), (s_cplms_iifp, hspf_scratch_storage(1208)), &
         (s_cplms_uzifp, hspf_scratch_storage(1209)), (s_cplms_inffp, hspf_scratch_storage(1210)), &
         (s_cplms_pcfp, hspf_scratch_storage(1211)), (s_cplms_dum14, hspf_scratch_storage(1212)), &
         (s_cplms_aifp, hspf_scratch_storage(1213)), (s_cplms_surifp, hspf_scratch_storage(1214)), &
         (s_cplms_irdmfp, hspf_scratch_storage(1215)), (s_cplms_dum15, hspf_scratch_storage(1216)), &
         (s_cplms_cfinma, hspf_scratch_storage(3630)), (s_cplms_slmpf, hspf_scratch_storage(3631)), &
         (s_cplms_ulpf, hspf_scratch_storage(3632)), (s_cplms_llpf, hspf_scratch_storage(3633)), &
         (s_cplms_mst, hspf_scratch_storage(3634)), (s_cplms_frac, hspf_scratch_storage(3639)), &
         (s_cplms_mstfp, hspf_scratch_storage(3647)), (s_cplms_fracfp, hspf_scratch_storage(3652)), &
         (s_cplms_dumper, hspf_scratch_storage(3660))
   EQUIVALENCE(s_cplms_asvec, s_cplms_airtfg), (s_cplms_unit, s_cplms_uunits), (s_cplms_timfg, &
         s_cplms_hrfg), (s_cplms_datim, s_cplms_yr), (s_cplms_suro, s_cplms_pwcf1(2, 1)), (&
         s_cplms_ifwo, &
         s_cplms_pwcf1(3, 1)), (s_cplms_agwo, s_cplms_pwcf1(4, 1)), (s_cplms_igwi, &
         s_cplms_pwcf1(6, 1)), (s_cplms_ifwi, s_cplms_pwcf5(1, 1)), (s_cplms_uzi, s_cplms_pwcf5(2, &
         1)), (s_cplms_infil, s_cplms_pwcf5(3, 1)), (s_cplms_perc, s_cplms_pwcf5(4, 1)), (&
         s_cplms_agwi, &
         s_cplms_pwcf5(6, 1)), (s_cplms_mstpm, s_cplms_slmpf)

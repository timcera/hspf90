   ! CPLPH.INC
   INTEGER :: s_cplph_airtfg, s_cplph_snowfg, s_cplph_pwatfg, s_cplph_sedfg, s_cplph_pstfg, &
         s_cplph_pwgfg, s_cplph_pqalfg, s_cplph_mstlfg, s_cplph_pestfg, s_cplph_nitrfg, &
         s_cplph_phosfg, s_cplph_tracfg, s_cplph_agfg, s_cplph_pflag(12), s_cplph_bflag(12), &
         s_cplph_pivl, s_cplph_bivl, s_cplph_pyrend, s_cplph_byrend, s_cplph_perpfg, &
         s_cplph_perbfg, s_cplph_uunits, s_cplph_iunits, s_cplph_ounits, s_cplph_punit(2), &
         s_cplph_bunit(2), s_cplph_messu, s_cplph_msgfl, s_cplph_lsno, s_cplph_lsid(5), &
         s_cplph_nday(12), s_cplph_ndays, s_cplph_dumw(2), s_cplph_hrfg, s_cplph_dayfg, &
         s_cplph_stfg, s_cplph_edayfg, s_cplph_emonfg, s_cplph_epyrfg, s_cplph_ebyrfg, &
         s_cplph_yr, s_cplph_mon, s_cplph_day, s_cplph_hr, s_cplph_min, s_cplph_ivl, &
         s_cplph_ivl1, s_cplph_pivlno, s_cplph_bivlno, s_cplph_nxtmon, s_cplph_spafp, &
         s_cplph_spaknd, s_cplph_spivl, s_cplph_spopno, s_cplph_spout, s_cplph_spnund, &
         s_cplph_dumgen(13), s_cplph_precfp, s_cplph_ncrp, s_cplph_crpdat(4, 3), s_cplph_sosdfp, &
         s_cplph_sltfp, s_cplph_ultfp, s_cplph_lgtfp, s_cplph_mstfp(5), s_cplph_fracfp(8), &
         s_cplph_aggtfg, s_cplph_pswcnt(6), s_cplph_nuptfg, s_cplph_crpday(13, 3), &
         s_cplph_phoifx(3), s_cplph_lip4sx(5), s_cplph_lisdpx(2), s_cplph_phaffp(2, 2), &
         s_cplph_phacfp(2, 2), s_cplph_vputfg, s_cplph_forpfg, s_cplph_itmaxp, s_cplph_bnump, &
         s_cplph_cnump, s_cplph_puptfg, s_cplph_phadfg(8), s_cplph_bivlp, s_cplph_civlp, &
         s_cplph_pwcnt(7), s_cplph_pecnt(1), s_cplph_spfp(4), s_cplph_upfp(4), s_cplph_ipfp, &
         s_cplph_lpfp(4), s_cplph_apfp(4), s_cplph_tpfp(4), s_cplph_tphfp(5), s_cplph_tphofp, &
         s_cplph_pdfctx(5), s_cplph_puptgx(4), s_cplph_sdpfp(2), s_cplph_tsp4sx(5), &
         s_cplph_ssp4sx(3), s_cplph_p4imbx(5), s_cplph_orpmnx(5), s_cplph_osdpfp, s_cplph_popfp, &
         s_cplph_phaddx(2, 2), s_cplph_phadwx(2, 2), s_cplph_phadpx(2, 2)
   REAL :: s_cplph_delt, s_cplph_delt60, s_cplph_delt5, s_cplph_snif(5), s_cplph_soild(4), &
         s_cplph_slme, s_cplph_slsm, s_cplph_ulsm, s_cplph_llsm, s_cplph_alsm, s_cplph_wiltpt(4), &
         s_cplph_surs, s_cplph_uzs, s_cplph_lzs, s_cplph_agws, s_cplph_sosed, s_cplph_sltmp, &
         s_cplph_ultmp, s_cplph_lgtmp, s_cplph_mst(5), s_cplph_frac(8), s_cplph_crpfrc(13, 3), &
         s_cplph_phoif(3, 5), s_cplph_pholif(5, 5), s_cplph_psdif(2, 5), s_cplph_puptgt, &
         s_cplph_pmxrat, s_cplph_phafxm(12, 2, 2), s_cplph_phacnm(12, 2, 2), s_cplph_skplpm(12), &
         s_cplph_ukplpm(12), s_cplph_lkplpm(12), s_cplph_akplpm(12), s_cplph_puptfm(12), &
         s_cplph_spuptm(12), s_cplph_upuptm(12), s_cplph_lpuptm(12), s_cplph_apuptm(12), &
         s_cplph_gppm(6), s_cplph_sppm(8), s_cplph_uppm(8), s_cplph_lppm(8), s_cplph_appm(8), &
         s_cplph_sp(4), s_cplph_up(4), s_cplph_ip, s_cplph_lp(4), s_cplph_ap(4), s_cplph_tp(4), &
         s_cplph_tpho(5), s_cplph_totp(5), s_cplph_spdfc, s_cplph_updfc, s_cplph_lpdfc, &
         s_cplph_apdfc, s_cplph_tpdfc, s_cplph_skplp, s_cplph_ukplp, s_cplph_lkplp, s_cplph_akplp, &
         s_cplph_spuptg, s_cplph_upuptg, s_cplph_lpuptg, s_cplph_apuptg, s_cplph_spputg, &
         s_cplph_upputg, s_cplph_lpputg, s_cplph_apputg, s_cplph_sprxf(5), s_cplph_uprxf(5), &
         s_cplph_lprxf(5), s_cplph_aprxf(5), s_cplph_pcfx1(2, 5), s_cplph_pcfx2(5, 5), &
         s_cplph_pcfx3(3, 5), s_cplph_pcfx4(5, 5), s_cplph_pcfx5(5, 5), s_cplph_sosedp, &
         s_cplph_pophos, s_cplph_pcfx6(2, 2, 5), s_cplph_pcfx7(2, 2, 5), s_cplph_phadep(2, 2)
   INTEGER :: s_cplph_dum1(3), s_cplph_dum2(28), s_cplph_dum3(249), s_cplph_dum4(400), &
         s_cplph_dum5(114), s_cplph_dum6, s_cplph_dum7(397), s_cplph_dum8(12), s_cplph_dum9(79), &
         s_cplph_dum10(8), s_cplph_dum11(2186), s_cplph_dum12(505), s_cplph_dum13(780), &
         s_cplph_dum14(16), s_cplph_dum15(1700), s_cplph_dumper(10634)
   INTEGER :: s_cplph_asvec(12), s_cplph_unit(7), s_cplph_timfg(6), s_cplph_datim(5), &
         s_cplph_phofg(6)
   REAL :: s_cplph_prec, s_cplph_soilm(5), s_cplph_lip4s(5), s_cplph_lisedp(2), &
         s_cplph_pyldpm(2), s_cplph_totpho, s_cplph_pdfct(5), s_cplph_kplp(4), s_cplph_puptg(4), &
         s_cplph_sedp(2), s_cplph_tsp4s(5), s_cplph_ssp4s(3), s_cplph_p4imb(5), s_cplph_orpmn(5), &
         s_cplph_phaddr(2, 2), s_cplph_phadwt(2, 2)

   PUBLIC :: &
         s_cplph_sedfg, s_cplph_pstfg, s_cplph_mstlfg, s_cplph_pestfg, s_cplph_nitrfg, s_cplph_pflag, &
         s_cplph_bflag, s_cplph_uunits, s_cplph_messu, s_cplph_msgfl, s_cplph_lsno, s_cplph_nday, s_cplph_ndays, &
         s_cplph_dayfg, s_cplph_stfg, s_cplph_yr, s_cplph_mon, s_cplph_day, s_cplph_ivl1, s_cplph_nxtmon, &
         s_cplph_precfp, s_cplph_ncrp, s_cplph_crpdat, s_cplph_sosdfp, s_cplph_sltfp, s_cplph_ultfp, s_cplph_lgtfp, &
         s_cplph_mstfp, s_cplph_fracfp, s_cplph_pswcnt, s_cplph_nuptfg, s_cplph_crpday, s_cplph_phoifx, &
         s_cplph_lip4sx, s_cplph_lisdpx, s_cplph_phaffp, s_cplph_phacfp, s_cplph_vputfg, s_cplph_forpfg, &
         s_cplph_itmaxp, s_cplph_bnump, s_cplph_cnump, s_cplph_puptfg, s_cplph_phadfg, s_cplph_bivlp, &
         s_cplph_civlp, s_cplph_pwcnt, s_cplph_pecnt, s_cplph_spfp, s_cplph_upfp, s_cplph_ipfp, s_cplph_lpfp, &
         s_cplph_apfp, s_cplph_tpfp, s_cplph_tphfp, s_cplph_tphofp, s_cplph_pdfctx, s_cplph_puptgx, s_cplph_sdpfp, &
         s_cplph_tsp4sx, s_cplph_ssp4sx, s_cplph_p4imbx, s_cplph_orpmnx, s_cplph_osdpfp, s_cplph_popfp, &
         s_cplph_phaddx, s_cplph_phadwx, s_cplph_phadpx, s_cplph_delt60, s_cplph_soild, s_cplph_slme, s_cplph_slsm, &
         s_cplph_ulsm, s_cplph_llsm, s_cplph_alsm, s_cplph_wiltpt, s_cplph_surs, s_cplph_uzs, s_cplph_lzs, &
         s_cplph_agws, s_cplph_sosed, s_cplph_sltmp, s_cplph_ultmp, s_cplph_lgtmp, s_cplph_mst, s_cplph_frac, &
         s_cplph_crpfrc, s_cplph_phoif, s_cplph_pholif, s_cplph_psdif, s_cplph_puptgt, s_cplph_pmxrat, &
         s_cplph_phafxm, s_cplph_phacnm, s_cplph_skplpm, s_cplph_ukplpm, s_cplph_lkplpm, s_cplph_akplpm, &
         s_cplph_puptfm, s_cplph_spuptm, s_cplph_upuptm, s_cplph_lpuptm, s_cplph_apuptm, s_cplph_gppm, &
         s_cplph_sppm, s_cplph_uppm, s_cplph_lppm, s_cplph_appm, s_cplph_sp, s_cplph_up, s_cplph_ip, s_cplph_lp, &
         s_cplph_ap, s_cplph_tp, s_cplph_tpho, s_cplph_totp, s_cplph_spdfc, s_cplph_updfc, s_cplph_lpdfc, &
         s_cplph_apdfc, s_cplph_tpdfc, s_cplph_skplp, s_cplph_ukplp, s_cplph_lkplp, s_cplph_akplp, s_cplph_spuptg, &
         s_cplph_upuptg, s_cplph_lpuptg, s_cplph_apuptg, s_cplph_spputg, s_cplph_upputg, s_cplph_lpputg, &
         s_cplph_apputg, s_cplph_sprxf, s_cplph_uprxf, s_cplph_lprxf, s_cplph_aprxf, s_cplph_pcfx1, s_cplph_pcfx2, &
         s_cplph_pcfx3, s_cplph_pcfx4, s_cplph_pcfx5, s_cplph_sosedp, s_cplph_pophos, s_cplph_pcfx6, s_cplph_pcfx7, &
         s_cplph_phadep, s_cplph_datim, s_cplph_phofg, s_cplph_prec, s_cplph_soilm, s_cplph_lip4s, s_cplph_lisedp, &
         s_cplph_pyldpm, s_cplph_totpho, s_cplph_pdfct, s_cplph_kplp, s_cplph_puptg, s_cplph_sedp, s_cplph_tsp4s, &
         s_cplph_ssp4s, s_cplph_p4imb, s_cplph_orpmn, s_cplph_phaddr, s_cplph_phadwt

   EQUIVALENCE &
         (s_cplph_airtfg, hspf_scratch_storage(1)), (s_cplph_snowfg, hspf_scratch_storage(2)), &
         (s_cplph_pwatfg, hspf_scratch_storage(3)), (s_cplph_sedfg, hspf_scratch_storage(4)), &
         (s_cplph_pstfg, hspf_scratch_storage(5)), (s_cplph_pwgfg, hspf_scratch_storage(6)), &
         (s_cplph_pqalfg, hspf_scratch_storage(7)), (s_cplph_mstlfg, hspf_scratch_storage(8)), &
         (s_cplph_pestfg, hspf_scratch_storage(9)), (s_cplph_nitrfg, hspf_scratch_storage(10)), &
         (s_cplph_phosfg, hspf_scratch_storage(11)), (s_cplph_tracfg, hspf_scratch_storage(12)), &
         (s_cplph_agfg, hspf_scratch_storage(13)), (s_cplph_pflag, hspf_scratch_storage(14)), &
         (s_cplph_bflag, hspf_scratch_storage(26)), (s_cplph_pivl, hspf_scratch_storage(38)), &
         (s_cplph_bivl, hspf_scratch_storage(39)), (s_cplph_pyrend, hspf_scratch_storage(40)), &
         (s_cplph_byrend, hspf_scratch_storage(41)), (s_cplph_perpfg, hspf_scratch_storage(42)), &
         (s_cplph_perbfg, hspf_scratch_storage(43)), (s_cplph_uunits, hspf_scratch_storage(44)), &
         (s_cplph_iunits, hspf_scratch_storage(45)), (s_cplph_ounits, hspf_scratch_storage(46)), &
         (s_cplph_punit, hspf_scratch_storage(47)), (s_cplph_bunit, hspf_scratch_storage(49)), &
         (s_cplph_messu, hspf_scratch_storage(51)), (s_cplph_msgfl, hspf_scratch_storage(52)), &
         (s_cplph_lsno, hspf_scratch_storage(53)), (s_cplph_lsid, hspf_scratch_storage(54)), &
         (s_cplph_delt, hspf_scratch_storage(59)), (s_cplph_delt60, hspf_scratch_storage(60)), &
         (s_cplph_delt5, hspf_scratch_storage(61)), (s_cplph_nday, hspf_scratch_storage(62)), &
         (s_cplph_ndays, hspf_scratch_storage(74)), (s_cplph_dumw, hspf_scratch_storage(75)), &
         (s_cplph_hrfg, hspf_scratch_storage(77)), (s_cplph_dayfg, hspf_scratch_storage(78)), &
         (s_cplph_stfg, hspf_scratch_storage(79)), (s_cplph_edayfg, hspf_scratch_storage(80)), &
         (s_cplph_emonfg, hspf_scratch_storage(81)), (s_cplph_epyrfg, hspf_scratch_storage(82)), &
         (s_cplph_ebyrfg, hspf_scratch_storage(83)), (s_cplph_yr, hspf_scratch_storage(84)), &
         (s_cplph_mon, hspf_scratch_storage(85)), (s_cplph_day, hspf_scratch_storage(86)), &
         (s_cplph_hr, hspf_scratch_storage(87)), (s_cplph_min, hspf_scratch_storage(88)), &
         (s_cplph_ivl, hspf_scratch_storage(89)), (s_cplph_ivl1, hspf_scratch_storage(90)), &
         (s_cplph_pivlno, hspf_scratch_storage(91)), (s_cplph_bivlno, hspf_scratch_storage(92)), &
         (s_cplph_nxtmon, hspf_scratch_storage(93)), (s_cplph_spafp, hspf_scratch_storage(94)), &
         (s_cplph_spaknd, hspf_scratch_storage(95)), (s_cplph_spivl, hspf_scratch_storage(96)), &
         (s_cplph_spopno, hspf_scratch_storage(97)), (s_cplph_spout, hspf_scratch_storage(98)), &
         (s_cplph_spnund, hspf_scratch_storage(99)), (s_cplph_dumgen, hspf_scratch_storage(100)), &
         (s_cplph_dum1, hspf_scratch_storage(113)), (s_cplph_precfp, hspf_scratch_storage(116)), &
         (s_cplph_dum2, hspf_scratch_storage(117)), (s_cplph_snif, hspf_scratch_storage(145)), &
         (s_cplph_dum3, hspf_scratch_storage(150)), (s_cplph_ncrp, hspf_scratch_storage(399)), &
         (s_cplph_crpdat, hspf_scratch_storage(400)), (s_cplph_dum4, hspf_scratch_storage(412)), &
         (s_cplph_soild, hspf_scratch_storage(812)), (s_cplph_slme, hspf_scratch_storage(816)), &
         (s_cplph_slsm, hspf_scratch_storage(817)), (s_cplph_ulsm, hspf_scratch_storage(818)), &
         (s_cplph_llsm, hspf_scratch_storage(819)), (s_cplph_alsm, hspf_scratch_storage(820)), &
         (s_cplph_wiltpt, hspf_scratch_storage(821)), (s_cplph_dum5, hspf_scratch_storage(825)), &
         (s_cplph_surs, hspf_scratch_storage(939)), (s_cplph_uzs, hspf_scratch_storage(940)), &
         (s_cplph_dum6, hspf_scratch_storage(941)), (s_cplph_lzs, hspf_scratch_storage(942)), &
         (s_cplph_agws, hspf_scratch_storage(943)), (s_cplph_dum7, hspf_scratch_storage(944)), &
         (s_cplph_sosed, hspf_scratch_storage(1341)), (s_cplph_dum8, hspf_scratch_storage(1342)), &
         (s_cplph_sosdfp, hspf_scratch_storage(1354)), (s_cplph_dum9, hspf_scratch_storage(1355)), &
         (s_cplph_sltmp, hspf_scratch_storage(1434)), (s_cplph_ultmp, hspf_scratch_storage(1435)), &
         (s_cplph_lgtmp, hspf_scratch_storage(1436)), (s_cplph_dum10, hspf_scratch_storage(1437)), &
         (s_cplph_sltfp, hspf_scratch_storage(1445)), (s_cplph_ultfp, hspf_scratch_storage(1446)), &
         (s_cplph_lgtfp, hspf_scratch_storage(1447)), (s_cplph_dum11, hspf_scratch_storage(1448)), &
         (s_cplph_mst, hspf_scratch_storage(3634)), (s_cplph_frac, hspf_scratch_storage(3639)), &
         (s_cplph_mstfp, hspf_scratch_storage(3647)), (s_cplph_fracfp, hspf_scratch_storage(3652)), &
         (s_cplph_dum12, hspf_scratch_storage(3660)), (s_cplph_aggtfg, hspf_scratch_storage(4165)), &
         (s_cplph_pswcnt, hspf_scratch_storage(4166)), (s_cplph_dum13, hspf_scratch_storage(4172)), &
         (s_cplph_nuptfg, hspf_scratch_storage(4952)), (s_cplph_dum14, hspf_scratch_storage(4953)), &
         (s_cplph_crpday, hspf_scratch_storage(4969)), (s_cplph_crpfrc, hspf_scratch_storage(5008))&
         , &
         (s_cplph_dum15, hspf_scratch_storage(5047)), (s_cplph_phoif, hspf_scratch_storage(6747)), &
         (s_cplph_phoifx, hspf_scratch_storage(6762)), (s_cplph_pholif, hspf_scratch_storage(6765))&
         , &
         (s_cplph_psdif, hspf_scratch_storage(6790)), (s_cplph_lip4sx, hspf_scratch_storage(6800)), &
         (s_cplph_lisdpx, hspf_scratch_storage(6805)), (s_cplph_phaffp, hspf_scratch_storage(6807))&
         , &
         (s_cplph_phacfp, hspf_scratch_storage(6811)), (s_cplph_vputfg, hspf_scratch_storage(6815))&
         , &
         (s_cplph_forpfg, hspf_scratch_storage(6816)), (s_cplph_itmaxp, hspf_scratch_storage(6817))&
         , &
         (s_cplph_bnump, hspf_scratch_storage(6818)), (s_cplph_cnump, hspf_scratch_storage(6819)), &
         (s_cplph_puptfg, hspf_scratch_storage(6820)), (s_cplph_phadfg, hspf_scratch_storage(6821))&
         , &
         (s_cplph_puptgt, hspf_scratch_storage(6829)), (s_cplph_pmxrat, hspf_scratch_storage(6830))&
         , &
         (s_cplph_phafxm, hspf_scratch_storage(6831)), (s_cplph_phacnm, hspf_scratch_storage(6879))&
         , &
         (s_cplph_skplpm, hspf_scratch_storage(6927)), (s_cplph_ukplpm, hspf_scratch_storage(6939))&
         , &
         (s_cplph_lkplpm, hspf_scratch_storage(6951)), (s_cplph_akplpm, hspf_scratch_storage(6963))&
         , &
         (s_cplph_puptfm, hspf_scratch_storage(6975)), (s_cplph_spuptm, hspf_scratch_storage(6987))&
         , &
         (s_cplph_upuptm, hspf_scratch_storage(6999)), (s_cplph_lpuptm, hspf_scratch_storage(7011))&
         , &
         (s_cplph_apuptm, hspf_scratch_storage(7023)), (s_cplph_gppm, hspf_scratch_storage(7035)), &
         (s_cplph_sppm, hspf_scratch_storage(7041)), (s_cplph_uppm, hspf_scratch_storage(7049)), &
         (s_cplph_lppm, hspf_scratch_storage(7057)), (s_cplph_appm, hspf_scratch_storage(7065)), &
         (s_cplph_bivlp, hspf_scratch_storage(7073)), (s_cplph_civlp, hspf_scratch_storage(7074)), &
         (s_cplph_pwcnt, hspf_scratch_storage(7075)), (s_cplph_pecnt, hspf_scratch_storage(7082)), &
         (s_cplph_sp, hspf_scratch_storage(7083)), (s_cplph_up, hspf_scratch_storage(7087)), &
         (s_cplph_ip, hspf_scratch_storage(7091)), (s_cplph_lp, hspf_scratch_storage(7092)), &
         (s_cplph_ap, hspf_scratch_storage(7096)), (s_cplph_tp, hspf_scratch_storage(7100)), &
         (s_cplph_tpho, hspf_scratch_storage(7104)), (s_cplph_totp, hspf_scratch_storage(7109)), &
         (s_cplph_spdfc, hspf_scratch_storage(7114)), (s_cplph_updfc, hspf_scratch_storage(7115)), &
         (s_cplph_lpdfc, hspf_scratch_storage(7116)), (s_cplph_apdfc, hspf_scratch_storage(7117)), &
         (s_cplph_tpdfc, hspf_scratch_storage(7118)), (s_cplph_spfp, hspf_scratch_storage(7119)), &
         (s_cplph_upfp, hspf_scratch_storage(7123)), (s_cplph_ipfp, hspf_scratch_storage(7127)), &
         (s_cplph_lpfp, hspf_scratch_storage(7128)), (s_cplph_apfp, hspf_scratch_storage(7132)), &
         (s_cplph_tpfp, hspf_scratch_storage(7136)), (s_cplph_tphfp, hspf_scratch_storage(7140)), &
         (s_cplph_tphofp, hspf_scratch_storage(7145)), (s_cplph_pdfctx, hspf_scratch_storage(7146))&
         , &
         (s_cplph_skplp, hspf_scratch_storage(7151)), (s_cplph_ukplp, hspf_scratch_storage(7152)), &
         (s_cplph_lkplp, hspf_scratch_storage(7153)), (s_cplph_akplp, hspf_scratch_storage(7154)), &
         (s_cplph_spuptg, hspf_scratch_storage(7155)), (s_cplph_upuptg, hspf_scratch_storage(7156))&
         , &
         (s_cplph_lpuptg, hspf_scratch_storage(7157)), (s_cplph_apuptg, hspf_scratch_storage(7158))&
         , &
         (s_cplph_puptgx, hspf_scratch_storage(7159)), (s_cplph_spputg, hspf_scratch_storage(7163))&
         , &
         (s_cplph_upputg, hspf_scratch_storage(7164)), (s_cplph_lpputg, hspf_scratch_storage(7165))&
         , &
         (s_cplph_apputg, hspf_scratch_storage(7166)), (s_cplph_sprxf, hspf_scratch_storage(7167)), &
         (s_cplph_uprxf, hspf_scratch_storage(7172)), (s_cplph_lprxf, hspf_scratch_storage(7177)), &
         (s_cplph_aprxf, hspf_scratch_storage(7182)), (s_cplph_pcfx1, hspf_scratch_storage(7187)), &
         (s_cplph_pcfx2, hspf_scratch_storage(7197)), (s_cplph_pcfx3, hspf_scratch_storage(7222)), &
         (s_cplph_pcfx4, hspf_scratch_storage(7237)), (s_cplph_pcfx5, hspf_scratch_storage(7262)), &
         (s_cplph_sosedp, hspf_scratch_storage(7287)), (s_cplph_pophos, hspf_scratch_storage(7288))&
         , &
         (s_cplph_pcfx6, hspf_scratch_storage(7289)), (s_cplph_pcfx7, hspf_scratch_storage(7309)), &
         (s_cplph_phadep, hspf_scratch_storage(7329)), (s_cplph_sdpfp, hspf_scratch_storage(7333)), &
         (s_cplph_tsp4sx, hspf_scratch_storage(7335)), (s_cplph_ssp4sx, hspf_scratch_storage(7340))&
         , &
         (s_cplph_p4imbx, hspf_scratch_storage(7343)), (s_cplph_orpmnx, hspf_scratch_storage(7348))&
         , &
         (s_cplph_osdpfp, hspf_scratch_storage(7353)), (s_cplph_popfp, hspf_scratch_storage(7354)), &
         (s_cplph_phaddx, hspf_scratch_storage(7355)), (s_cplph_phadwx, hspf_scratch_storage(7359))&
         , &
         (s_cplph_phadpx, hspf_scratch_storage(7363)), (s_cplph_dumper, hspf_scratch_storage(7367))
   EQUIVALENCE(s_cplph_asvec, s_cplph_airtfg), (s_cplph_unit, s_cplph_uunits), (s_cplph_timfg, &
         s_cplph_hrfg), (s_cplph_datim, s_cplph_yr), (s_cplph_prec, s_cplph_snif), (s_cplph_soilm, &
         s_cplph_slme), (s_cplph_lip4s, s_cplph_pholif(1, 1)), (s_cplph_lisedp, s_cplph_psdif(1, 1)&
         ), (&
         s_cplph_phofg, s_cplph_vputfg), (s_cplph_pyldpm, s_cplph_puptgt), (s_cplph_totpho, &
         s_cplph_totp(1)), (s_cplph_pdfct, s_cplph_spdfc), (s_cplph_kplp, s_cplph_skplp), (&
         s_cplph_puptg, &
         s_cplph_spuptg), (s_cplph_sedp, s_cplph_pcfx1(1, 1)), (s_cplph_tsp4s, &
         s_cplph_pcfx2(1, 1)), (s_cplph_ssp4s, s_cplph_pcfx3(1, 1)), (s_cplph_p4imb, s_cplph_pcfx4(&
         1, 1)), (&
         s_cplph_orpmn, s_cplph_pcfx5(1, 1)), (s_cplph_phaddr, s_cplph_pcfx6(1, 1, 1)), (&
         s_cplph_phadwt, &
         s_cplph_pcfx7(1, 1, 1))

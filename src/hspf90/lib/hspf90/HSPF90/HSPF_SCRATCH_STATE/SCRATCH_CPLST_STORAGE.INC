   ! CPLST.INC
   INTEGER :: s_cplst_airtfg, s_cplst_snowfg, s_cplst_pwatfg, s_cplst_sedfg, s_cplst_pstfg, &
         s_cplst_pwgfg, s_cplst_pqalfg, s_cplst_mstlfg, s_cplst_pestfg, s_cplst_nitrfg, &
         s_cplst_phosfg, s_cplst_tracfg, s_cplst_agfg, s_cplst_pflag(12), s_cplst_bflag(12), &
         s_cplst_pivl, s_cplst_bivl, s_cplst_pyrend, s_cplst_byrend, s_cplst_perpfg, &
         s_cplst_perbfg, &
         s_cplst_uunits, s_cplst_iunits, s_cplst_ounits, s_cplst_punit(2), s_cplst_bunit(2), &
         s_cplst_messu, s_cplst_msgfl, s_cplst_lsno, s_cplst_lsid(5), s_cplst_nday(12), &
         s_cplst_ndays, s_cplst_dumw(2), s_cplst_hrfg, s_cplst_dayfg, s_cplst_stfg, s_cplst_edayfg, &
         s_cplst_emonfg, s_cplst_epyrfg, s_cplst_ebyrfg, s_cplst_yr, s_cplst_mon, s_cplst_day, &
         s_cplst_hr, s_cplst_min, s_cplst_ivl, s_cplst_ivl1, s_cplst_pivlno, s_cplst_bivlno, &
         s_cplst_nxtmon, s_cplst_spafp, s_cplst_spaknd, s_cplst_spivl, s_cplst_spopno, &
         s_cplst_spout, s_cplst_spnund, s_cplst_dumgen(13), s_cplst_airtfp, s_cplst_sltvfg, &
         s_cplst_ultvfg, s_cplst_lgtvfg, s_cplst_tsopfg, s_cplst_airtcx, s_cplst_sltfp, &
         s_cplst_ultfp, s_cplst_lgtfp
   REAL :: s_cplst_delt, s_cplst_delt60, s_cplst_delt5, s_cplst_airtmp, s_cplst_airts, &
         s_cplst_asltm(12), s_cplst_bsltm(12), s_cplst_ultp1m(12), s_cplst_ultp2m(12), &
         s_cplst_lgtp1m(12), s_cplst_lgtp2m(12), s_cplst_airtc, s_cplst_sltmp, s_cplst_ultmp, &
         s_cplst_lgtmp, s_cplst_airtcs, s_cplst_aslt, s_cplst_bslt, s_cplst_ultp1, s_cplst_ultp2, &
         s_cplst_lgtp1, s_cplst_lgtp2
   INTEGER :: s_cplst_dum1(29), s_cplst_dum2(1212), s_cplst_dumper(16553)
   INTEGER :: s_cplst_asvec(12), s_cplst_unit(7), s_cplst_timfg(6), s_cplst_datim(5), &
         s_cplst_ptpm1(4), s_cplst_ptstfp(4)
   REAL :: s_cplst_ptst1(4), s_cplst_ptst2(6)

   PUBLIC :: &
         s_cplst_airtfg, s_cplst_bflag, s_cplst_uunits, s_cplst_messu, s_cplst_msgfl, s_cplst_lsno, s_cplst_ndays, &
         s_cplst_hrfg, s_cplst_dayfg, s_cplst_stfg, s_cplst_mon, s_cplst_day, s_cplst_ivl1, s_cplst_nxtmon, &
         s_cplst_airtfp, s_cplst_sltvfg, s_cplst_ultvfg, s_cplst_lgtvfg, s_cplst_tsopfg, s_cplst_airtcx, &
         s_cplst_sltfp, s_cplst_ultfp, s_cplst_lgtfp, s_cplst_airtmp, s_cplst_airts, s_cplst_asltm, s_cplst_bsltm, &
         s_cplst_ultp1m, s_cplst_ultp2m, s_cplst_lgtp1m, s_cplst_lgtp2m, s_cplst_airtc, s_cplst_sltmp, &
         s_cplst_ultmp, s_cplst_lgtmp, s_cplst_airtcs, s_cplst_aslt, s_cplst_bslt, s_cplst_ultp1, s_cplst_ultp2, &
         s_cplst_lgtp1, s_cplst_lgtp2, s_cplst_datim, s_cplst_ptpm1, s_cplst_ptst1, s_cplst_ptst2

   EQUIVALENCE &
         (s_cplst_airtfg, hspf_scratch_storage(1)), (s_cplst_snowfg, hspf_scratch_storage(2)), &
         (s_cplst_pwatfg, hspf_scratch_storage(3)), (s_cplst_sedfg, hspf_scratch_storage(4)), &
         (s_cplst_pstfg, hspf_scratch_storage(5)), (s_cplst_pwgfg, hspf_scratch_storage(6)), &
         (s_cplst_pqalfg, hspf_scratch_storage(7)), (s_cplst_mstlfg, hspf_scratch_storage(8)), &
         (s_cplst_pestfg, hspf_scratch_storage(9)), (s_cplst_nitrfg, hspf_scratch_storage(10)), &
         (s_cplst_phosfg, hspf_scratch_storage(11)), (s_cplst_tracfg, hspf_scratch_storage(12)), &
         (s_cplst_agfg, hspf_scratch_storage(13)), (s_cplst_pflag, hspf_scratch_storage(14)), &
         (s_cplst_bflag, hspf_scratch_storage(26)), (s_cplst_pivl, hspf_scratch_storage(38)), &
         (s_cplst_bivl, hspf_scratch_storage(39)), (s_cplst_pyrend, hspf_scratch_storage(40)), &
         (s_cplst_byrend, hspf_scratch_storage(41)), (s_cplst_perpfg, hspf_scratch_storage(42)), &
         (s_cplst_perbfg, hspf_scratch_storage(43)), (s_cplst_uunits, hspf_scratch_storage(44)), &
         (s_cplst_iunits, hspf_scratch_storage(45)), (s_cplst_ounits, hspf_scratch_storage(46)), &
         (s_cplst_punit, hspf_scratch_storage(47)), (s_cplst_bunit, hspf_scratch_storage(49)), &
         (s_cplst_messu, hspf_scratch_storage(51)), (s_cplst_msgfl, hspf_scratch_storage(52)), &
         (s_cplst_lsno, hspf_scratch_storage(53)), (s_cplst_lsid, hspf_scratch_storage(54)), &
         (s_cplst_delt, hspf_scratch_storage(59)), (s_cplst_delt60, hspf_scratch_storage(60)), &
         (s_cplst_delt5, hspf_scratch_storage(61)), (s_cplst_nday, hspf_scratch_storage(62)), &
         (s_cplst_ndays, hspf_scratch_storage(74)), (s_cplst_dumw, hspf_scratch_storage(75)), &
         (s_cplst_hrfg, hspf_scratch_storage(77)), (s_cplst_dayfg, hspf_scratch_storage(78)), &
         (s_cplst_stfg, hspf_scratch_storage(79)), (s_cplst_edayfg, hspf_scratch_storage(80)), &
         (s_cplst_emonfg, hspf_scratch_storage(81)), (s_cplst_epyrfg, hspf_scratch_storage(82)), &
         (s_cplst_ebyrfg, hspf_scratch_storage(83)), (s_cplst_yr, hspf_scratch_storage(84)), &
         (s_cplst_mon, hspf_scratch_storage(85)), (s_cplst_day, hspf_scratch_storage(86)), &
         (s_cplst_hr, hspf_scratch_storage(87)), (s_cplst_min, hspf_scratch_storage(88)), &
         (s_cplst_ivl, hspf_scratch_storage(89)), (s_cplst_ivl1, hspf_scratch_storage(90)), &
         (s_cplst_pivlno, hspf_scratch_storage(91)), (s_cplst_bivlno, hspf_scratch_storage(92)), &
         (s_cplst_nxtmon, hspf_scratch_storage(93)), (s_cplst_spafp, hspf_scratch_storage(94)), &
         (s_cplst_spaknd, hspf_scratch_storage(95)), (s_cplst_spivl, hspf_scratch_storage(96)), &
         (s_cplst_spopno, hspf_scratch_storage(97)), (s_cplst_spout, hspf_scratch_storage(98)), &
         (s_cplst_spnund, hspf_scratch_storage(99)), (s_cplst_dumgen, hspf_scratch_storage(100)), &
         (s_cplst_dum1, hspf_scratch_storage(113)), (s_cplst_airtmp, hspf_scratch_storage(142)), &
         (s_cplst_airts, hspf_scratch_storage(143)), (s_cplst_airtfp, hspf_scratch_storage(144)), &
         (s_cplst_dum2, hspf_scratch_storage(145)), (s_cplst_sltvfg, hspf_scratch_storage(1357)), &
         (s_cplst_ultvfg, hspf_scratch_storage(1358)), (s_cplst_lgtvfg, hspf_scratch_storage(1359))&
         , &
         (s_cplst_tsopfg, hspf_scratch_storage(1360)), (s_cplst_asltm, hspf_scratch_storage(1361)), &
         (s_cplst_bsltm, hspf_scratch_storage(1373)), (s_cplst_ultp1m, hspf_scratch_storage(1385)), &
         (s_cplst_ultp2m, hspf_scratch_storage(1397)), (s_cplst_lgtp1m, hspf_scratch_storage(1409))&
         , &
         (s_cplst_lgtp2m, hspf_scratch_storage(1421)), (s_cplst_airtc, hspf_scratch_storage(1433)), &
         (s_cplst_sltmp, hspf_scratch_storage(1434)), (s_cplst_ultmp, hspf_scratch_storage(1435)), &
         (s_cplst_lgtmp, hspf_scratch_storage(1436)), (s_cplst_airtcs, hspf_scratch_storage(1437)), &
         (s_cplst_aslt, hspf_scratch_storage(1438)), (s_cplst_bslt, hspf_scratch_storage(1439)), &
         (s_cplst_ultp1, hspf_scratch_storage(1440)), (s_cplst_ultp2, hspf_scratch_storage(1441)), &
         (s_cplst_lgtp1, hspf_scratch_storage(1442)), (s_cplst_lgtp2, hspf_scratch_storage(1443)), &
         (s_cplst_airtcx, hspf_scratch_storage(1444)), (s_cplst_sltfp, hspf_scratch_storage(1445)), &
         (s_cplst_ultfp, hspf_scratch_storage(1446)), (s_cplst_lgtfp, hspf_scratch_storage(1447)), &
         (s_cplst_dumper, hspf_scratch_storage(1448))
   EQUIVALENCE(s_cplst_asvec, s_cplst_airtfg), (s_cplst_unit, s_cplst_uunits), (s_cplst_timfg, &
         s_cplst_hrfg), (s_cplst_datim, s_cplst_yr), (s_cplst_ptpm1, s_cplst_sltvfg), (&
         s_cplst_ptst1, &
         s_cplst_airtc), (s_cplst_ptst2, s_cplst_aslt), (s_cplst_ptstfp, &
         s_cplst_airtcx)

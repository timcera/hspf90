   ! CRHHT.INC
   INTEGER :: s_crhht_hydrfg, s_crhht_adfg, s_crhht_consfg, s_crhht_htfg, s_crhht_sedfg, &
         s_crhht_gqfg, s_crhht_oxfg, s_crhht_nutfg, s_crhht_plkfg, s_crhht_phfg, s_crhht_acidfg, &
         s_crhht_dumz(2), s_crhht_pflag(11), s_crhht_bflag(11), s_crhht_dumy(1), s_crhht_pivl, &
         s_crhht_bivl, s_crhht_pyrend, s_crhht_byrend, s_crhht_rchpfg, s_crhht_rchbfg, &
         s_crhht_uunits, s_crhht_iunits, s_crhht_ounits, s_crhht_punit(2), s_crhht_bunit(2), &
         s_crhht_messu, s_crhht_msgfl, s_crhht_rchno, s_crhht_rchid(5), s_crhht_nday(12), &
         s_crhht_ndays, s_crhht_lkfg, s_crhht_nexits, s_crhht_hrfg, s_crhht_dayfg, s_crhht_stfg, &
         s_crhht_edayfg, s_crhht_emonfg, s_crhht_epyrfg, s_crhht_ebyrfg, s_crhht_yr, s_crhht_mon, &
         s_crhht_day, s_crhht_hr, s_crhht_min, s_crhht_ivl, s_crhht_ivl1, s_crhht_pivlno, &
         s_crhht_bivlno, s_crhht_nxtmon, s_crhht_spafp, s_crhht_spaknd, s_crhht_spivl, &
         s_crhht_spopno, s_crhht_spout, s_crhht_spnund, s_crhht_dumgen(13), s_crhht_precfp, &
         s_crhht_volfp, s_crhht_avdfp, s_crhht_ihtfp, s_crhht_rchtfp, s_crhht_solfp, s_crhht_ccfp, &
         s_crhht_dewfp, s_crhht_gatfp, s_crhht_wdfp, s_crhht_dsolfp, s_crhht_bedflg, s_crhht_tgflg, &
         s_crhht_tstop, s_crhht_shadfg, s_crhht_tgrndx, s_crhht_htwcnt, s_crhht_twfp, &
         s_crhht_airtfp, s_crhht_shdfp, s_crhht_athtfp, s_crhht_rohtfp, s_crhht_ohtfp(mxexit), &
         s_crhht_htcf4x(7)
   REAL :: s_crhht_delt, s_crhht_delt60, s_crhht_delts, s_crhht_prec, s_crhht_avdep, &
         s_crhht_srovol, s_crhht_erovol, s_crhht_sovol(mxexit), s_crhht_eovol(mxexit), &
         s_crhht_htif(5), &
         s_crhht_solrad, s_crhht_cloud, s_crhht_dewtmp, s_crhht_gatmp, s_crhht_wind, &
         s_crhht_dsolar, s_crhht_elev, s_crhht_eldat, s_crhht_cfsaex, s_crhht_katrad, &
         s_crhht_kcond, &
         s_crhht_kevap, s_crhht_lapse(24), s_crhht_cfpres, s_crhht_muddep, s_crhht_kmud, &
         s_crhht_kgrnd, s_crhht_tgrndm(12), s_crhht_delh(100), s_crhht_tgrnd, s_crhht_deltt(100), &
         s_crhht_tmud, s_crhht_tmuddt, s_crhht_tw, s_crhht_airtmp, s_crhht_shdfac, &
         s_crhht_htcf2(2, 5), s_crhht_htcf3(mxexit, 5), s_crhht_htcf4(7, 5)
   REAL(KIND=REAL64) :: s_crhht_vol, s_crhht_vols, s_crhht_htst(5)
   INTEGER :: s_crhht_dum1(505), s_crhht_dum2(207), s_crhht_dum3(3051), s_crhht_dum4(712), &
         s_crhht_dum5(110), s_crhht_dum6(602), s_crhht_dum7(8088), s_crhht_dum8(1091), &
         s_crhht_dumrch(39128)
   INTEGER :: s_crhht_asvec(11), s_crhht_unit(7), s_crhht_timfg(6), s_crhht_datim(5)
   REAL :: s_crhht_iheat, s_crhht_htpm(6), s_crhht_htst2(2), s_crhht_htexch, &
         s_crhht_roheat, &
         s_crhht_oheat(mxexit), s_crhht_qtotal, s_crhht_qsolar, s_crhht_qlongw, s_crhht_qevap, &
         s_crhht_qcon, s_crhht_qprec, s_crhht_qbed
   REAL(KIND=REAL64) :: s_crhht_rheat

   PUBLIC :: &
         s_crhht_hydrfg, s_crhht_adfg, s_crhht_pflag, s_crhht_bflag, s_crhht_uunits, s_crhht_iunits, s_crhht_messu, &
         s_crhht_msgfl, s_crhht_rchno, s_crhht_ndays, s_crhht_nexits, s_crhht_dayfg, s_crhht_mon, s_crhht_day, &
         s_crhht_hr, s_crhht_ivl1, s_crhht_nxtmon, s_crhht_precfp, s_crhht_avdfp, s_crhht_ihtfp, s_crhht_rchtfp, &
         s_crhht_solfp, s_crhht_ccfp, s_crhht_dewfp, s_crhht_gatfp, s_crhht_wdfp, s_crhht_dsolfp, s_crhht_bedflg, &
         s_crhht_tgflg, s_crhht_tstop, s_crhht_shadfg, s_crhht_tgrndx, s_crhht_htwcnt, s_crhht_twfp, &
         s_crhht_airtfp, s_crhht_shdfp, s_crhht_athtfp, s_crhht_rohtfp, s_crhht_ohtfp, s_crhht_htcf4x, &
         s_crhht_delt, s_crhht_delt60, s_crhht_prec, s_crhht_avdep, s_crhht_srovol, s_crhht_erovol, s_crhht_sovol, &
         s_crhht_eovol, s_crhht_htif, s_crhht_solrad, s_crhht_cloud, s_crhht_dewtmp, s_crhht_gatmp, s_crhht_wind, &
         s_crhht_dsolar, s_crhht_elev, s_crhht_eldat, s_crhht_cfsaex, s_crhht_katrad, s_crhht_kcond, s_crhht_kevap, &
         s_crhht_lapse, s_crhht_cfpres, s_crhht_muddep, s_crhht_kmud, s_crhht_kgrnd, s_crhht_tgrndm, s_crhht_delh, &
         s_crhht_tgrnd, s_crhht_deltt, s_crhht_tmud, s_crhht_tmuddt, s_crhht_tw, s_crhht_airtmp, s_crhht_shdfac, &
         s_crhht_htcf2, s_crhht_htcf3, s_crhht_htcf4, s_crhht_vol, s_crhht_vols, s_crhht_htst, s_crhht_datim, &
         s_crhht_iheat, s_crhht_htpm, s_crhht_htst2, s_crhht_htexch, s_crhht_roheat, s_crhht_oheat, s_crhht_qtotal, &
         s_crhht_qsolar, s_crhht_qlongw, s_crhht_qevap, s_crhht_qcon, s_crhht_qprec, s_crhht_qbed, s_crhht_rheat

   EQUIVALENCE &
         (s_crhht_hydrfg, hspf_scratch_storage(1)), (s_crhht_adfg, hspf_scratch_storage(2)), &
         (s_crhht_consfg, hspf_scratch_storage(3)), (s_crhht_htfg, hspf_scratch_storage(4)), &
         (s_crhht_sedfg, hspf_scratch_storage(5)), (s_crhht_gqfg, hspf_scratch_storage(6)), &
         (s_crhht_oxfg, hspf_scratch_storage(7)), (s_crhht_nutfg, hspf_scratch_storage(8)), &
         (s_crhht_plkfg, hspf_scratch_storage(9)), (s_crhht_phfg, hspf_scratch_storage(10)), &
         (s_crhht_acidfg, hspf_scratch_storage(11)), (s_crhht_dumz, hspf_scratch_storage(12)), &
         (s_crhht_pflag, hspf_scratch_storage(14)), (s_crhht_bflag, hspf_scratch_storage(25)), &
         (s_crhht_dumy, hspf_scratch_storage(36)), (s_crhht_pivl, hspf_scratch_storage(37)), &
         (s_crhht_bivl, hspf_scratch_storage(38)), (s_crhht_pyrend, hspf_scratch_storage(39)), &
         (s_crhht_byrend, hspf_scratch_storage(40)), (s_crhht_rchpfg, hspf_scratch_storage(41)), &
         (s_crhht_rchbfg, hspf_scratch_storage(42)), (s_crhht_uunits, hspf_scratch_storage(43)), &
         (s_crhht_iunits, hspf_scratch_storage(44)), (s_crhht_ounits, hspf_scratch_storage(45)), &
         (s_crhht_punit, hspf_scratch_storage(46)), (s_crhht_bunit, hspf_scratch_storage(48)), &
         (s_crhht_messu, hspf_scratch_storage(50)), (s_crhht_msgfl, hspf_scratch_storage(51)), &
         (s_crhht_rchno, hspf_scratch_storage(52)), (s_crhht_rchid, hspf_scratch_storage(53)), &
         (s_crhht_delt, hspf_scratch_storage(58)), (s_crhht_delt60, hspf_scratch_storage(59)), &
         (s_crhht_delts, hspf_scratch_storage(60)), (s_crhht_nday, hspf_scratch_storage(61)), &
         (s_crhht_ndays, hspf_scratch_storage(73)), (s_crhht_lkfg, hspf_scratch_storage(74)), &
         (s_crhht_nexits, hspf_scratch_storage(75)), (s_crhht_hrfg, hspf_scratch_storage(76)), &
         (s_crhht_dayfg, hspf_scratch_storage(77)), (s_crhht_stfg, hspf_scratch_storage(78)), &
         (s_crhht_edayfg, hspf_scratch_storage(79)), (s_crhht_emonfg, hspf_scratch_storage(80)), &
         (s_crhht_epyrfg, hspf_scratch_storage(81)), (s_crhht_ebyrfg, hspf_scratch_storage(82)), &
         (s_crhht_yr, hspf_scratch_storage(83)), (s_crhht_mon, hspf_scratch_storage(84)), &
         (s_crhht_day, hspf_scratch_storage(85)), (s_crhht_hr, hspf_scratch_storage(86)), &
         (s_crhht_min, hspf_scratch_storage(87)), (s_crhht_ivl, hspf_scratch_storage(88)), &
         (s_crhht_ivl1, hspf_scratch_storage(89)), (s_crhht_pivlno, hspf_scratch_storage(90)), &
         (s_crhht_bivlno, hspf_scratch_storage(91)), (s_crhht_nxtmon, hspf_scratch_storage(92)), &
         (s_crhht_spafp, hspf_scratch_storage(93)), (s_crhht_spaknd, hspf_scratch_storage(94)), &
         (s_crhht_spivl, hspf_scratch_storage(95)), (s_crhht_spopno, hspf_scratch_storage(96)), &
         (s_crhht_spout, hspf_scratch_storage(97)), (s_crhht_spnund, hspf_scratch_storage(98)), &
         (s_crhht_dumgen, hspf_scratch_storage(99)), (s_crhht_dum1, hspf_scratch_storage(112)), &
         (s_crhht_prec, hspf_scratch_storage(617)), (s_crhht_dum2, hspf_scratch_storage(618)), &
         (s_crhht_precfp, hspf_scratch_storage(825)), (s_crhht_dum3, hspf_scratch_storage(826)), &
         (s_crhht_vol, hspf_scratch_storage(3877)), (s_crhht_vols, hspf_scratch_storage(3879)), &
         (s_crhht_dum4, hspf_scratch_storage(3881)), (s_crhht_avdep, hspf_scratch_storage(4593)), &
         (s_crhht_dum5, hspf_scratch_storage(4594)), (s_crhht_volfp, hspf_scratch_storage(4704)), &
         (s_crhht_dum6, hspf_scratch_storage(4705)), (s_crhht_avdfp, hspf_scratch_storage(5307)), &
         (s_crhht_dum7, hspf_scratch_storage(5308)), (s_crhht_srovol, hspf_scratch_storage(13396)), &
         (s_crhht_erovol, hspf_scratch_storage(13397)), (s_crhht_sovol, hspf_scratch_storage(13398)&
         ), &
         (s_crhht_eovol, hspf_scratch_storage(13403)), (s_crhht_dum8, hspf_scratch_storage(13408)), &
         (s_crhht_htif, hspf_scratch_storage(14499)), (s_crhht_solrad, hspf_scratch_storage(14504))&
         , &
         (s_crhht_cloud, hspf_scratch_storage(14505)), (s_crhht_dewtmp, hspf_scratch_storage(14506)&
         ), &
         (s_crhht_gatmp, hspf_scratch_storage(14507)), (s_crhht_wind, hspf_scratch_storage(14508)), &
         (s_crhht_dsolar, hspf_scratch_storage(14509)), (s_crhht_ihtfp, hspf_scratch_storage(14510)&
         ), &
         (s_crhht_rchtfp, hspf_scratch_storage(14511)), (s_crhht_solfp, hspf_scratch_storage(14512)&
         ), &
         (s_crhht_ccfp, hspf_scratch_storage(14513)), (s_crhht_dewfp, hspf_scratch_storage(14514)), &
         (s_crhht_gatfp, hspf_scratch_storage(14515)), (s_crhht_wdfp, hspf_scratch_storage(14516)), &
         (s_crhht_dsolfp, hspf_scratch_storage(14517)), &
         (s_crhht_bedflg, hspf_scratch_storage(14518)), &
         (s_crhht_tgflg, hspf_scratch_storage(14519)), (s_crhht_tstop, hspf_scratch_storage(14520))&
         , &
         (s_crhht_shadfg, hspf_scratch_storage(14521)), (s_crhht_elev, hspf_scratch_storage(14522))&
         , &
         (s_crhht_eldat, hspf_scratch_storage(14523)), (s_crhht_cfsaex, hspf_scratch_storage(14524)&
         ), &
         (s_crhht_katrad, hspf_scratch_storage(14525)), (s_crhht_kcond, hspf_scratch_storage(14526)&
         ), &
         (s_crhht_kevap, hspf_scratch_storage(14527)), (s_crhht_lapse, hspf_scratch_storage(14528))&
         , &
         (s_crhht_cfpres, hspf_scratch_storage(14552)), &
         (s_crhht_muddep, hspf_scratch_storage(14553)), &
         (s_crhht_kmud, hspf_scratch_storage(14554)), (s_crhht_kgrnd, hspf_scratch_storage(14555)), &
         (s_crhht_tgrndm, hspf_scratch_storage(14556)), (s_crhht_delh, hspf_scratch_storage(14568))&
         , &
         (s_crhht_tgrndx, hspf_scratch_storage(14668)), &
         (s_crhht_htwcnt, hspf_scratch_storage(14669)), &
         (s_crhht_tgrnd, hspf_scratch_storage(14670)), (s_crhht_deltt, hspf_scratch_storage(14671))&
         , &
         (s_crhht_tmud, hspf_scratch_storage(14771)), (s_crhht_tmuddt, hspf_scratch_storage(14772))&
         , &
         (s_crhht_htst, hspf_scratch_storage(14773)), (s_crhht_tw, hspf_scratch_storage(14783)), &
         (s_crhht_airtmp, hspf_scratch_storage(14784)), (s_crhht_twfp, hspf_scratch_storage(14785))&
         , &
         (s_crhht_airtfp, hspf_scratch_storage(14786)), &
         (s_crhht_shdfac, hspf_scratch_storage(14787)), &
         (s_crhht_shdfp, hspf_scratch_storage(14788)), (s_crhht_htcf2, hspf_scratch_storage(14789))&
         , &
         (s_crhht_athtfp, hspf_scratch_storage(14799)), &
         (s_crhht_rohtfp, hspf_scratch_storage(14800)), &
         (s_crhht_htcf3, hspf_scratch_storage(14801)), (s_crhht_ohtfp, hspf_scratch_storage(14826))&
         , &
         (s_crhht_htcf4, hspf_scratch_storage(14831)), (s_crhht_htcf4x, hspf_scratch_storage(14866)&
         ), &
         (s_crhht_dumrch, hspf_scratch_storage(14873))
   EQUIVALENCE(s_crhht_asvec, s_crhht_hydrfg), (s_crhht_unit, s_crhht_uunits), (s_crhht_timfg, &
         s_crhht_hrfg), (s_crhht_datim, s_crhht_yr), (s_crhht_iheat, s_crhht_htif(1)), (&
         s_crhht_htpm, &
         s_crhht_elev), (s_crhht_rheat, s_crhht_htst(1)), (s_crhht_htst2, s_crhht_tw), (&
         s_crhht_htexch, &
         s_crhht_htcf2(1, 1)), (s_crhht_roheat, s_crhht_htcf2(2, 1)), (s_crhht_oheat, s_crhht_htcf3&
         (1, 1)), (&
         s_crhht_qtotal, s_crhht_htcf4(1, 1)), (s_crhht_qsolar, s_crhht_htcf4(2, 1)), (&
         s_crhht_qlongw, &
         s_crhht_htcf4(3, 1)), (s_crhht_qevap, s_crhht_htcf4(4, 1)), &
         (s_crhht_qcon, s_crhht_htcf4(5, 1)), (&
         s_crhht_qprec, &
         s_crhht_htcf4(6, 1)), (s_crhht_qbed, s_crhht_htcf4(7, 1))

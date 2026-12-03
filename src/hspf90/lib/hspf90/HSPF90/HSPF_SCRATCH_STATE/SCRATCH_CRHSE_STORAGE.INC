   ! CRHSE.INC
   INTEGER :: s_crhse_hydrfg, s_crhse_adfg, s_crhse_consfg, s_crhse_htfg, s_crhse_sedfg, &
         s_crhse_gqfg, s_crhse_oxfg, s_crhse_nutfg, s_crhse_plkfg, s_crhse_phfg, s_crhse_acidfg, &
         s_crhse_dumz(2), s_crhse_pflag(11), s_crhse_bflag(11), s_crhse_dumy(1), s_crhse_pivl, &
         s_crhse_bivl, s_crhse_pyrend, s_crhse_byrend, s_crhse_rchpfg, s_crhse_rchbfg, &
         s_crhse_uunits, s_crhse_iunits, s_crhse_ounits, s_crhse_punit(2), s_crhse_bunit(2), &
         s_crhse_messu, s_crhse_msgfl, s_crhse_rchno, s_crhse_rchid(5), s_crhse_nday(12), &
         s_crhse_ndays, s_crhse_lkfg, s_crhse_nexits, s_crhse_hrfg, s_crhse_dayfg, s_crhse_stfg, &
         s_crhse_edayfg, s_crhse_emonfg, s_crhse_epyrfg, s_crhse_ebyrfg, s_crhse_yr, s_crhse_mon, &
         s_crhse_day, s_crhse_hr, s_crhse_min, s_crhse_ivl, s_crhse_ivl1, s_crhse_pivlno, &
         s_crhse_bivlno, s_crhse_nxtmon, s_crhse_spafp, s_crhse_spaknd, s_crhse_spivl, &
         s_crhse_spopno, s_crhse_spout, s_crhse_spnund, s_crhse_dumgen(13), s_crhse_aux3fg, &
         s_crhse_volfp, s_crhse_avdfp, s_crhse_twidfp, s_crhse_hradfp, s_crhse_avvfp, s_crhse_taufp&
         , &
         s_crhse_rofp, s_crhse_twfp, s_crhse_sdiffp(3), s_crhse_rcsdfp(4), s_crhse_sandfg, &
         s_crhse_sdwct1(2, 3), s_crhse_sdwct2(2), s_crhse_sdecnt(3), s_crhse_dumrsd, s_crhse_rsedfp&
         (10), &
         s_crhse_ssedfp(4), s_crhse_tsedfp(3), s_crhse_bddpfp, s_crhse_depsfp(4), &
         s_crhse_rosdfp(4), s_crhse_osedfp(mxexit, 4)
   REAL :: s_crhse_delt, s_crhse_delt60, s_crhse_delts, s_crhse_delth, s_crhse_db50, &
         s_crhse_len, s_crhse_stcor, s_crhse_slope, s_crhse_avdep, s_crhse_twid, s_crhse_hrad, &
         s_crhse_avvel, s_crhse_tau, s_crhse_ro, s_crhse_srovol, s_crhse_erovol, s_crhse_sovol(&
         MXEXIT), &
         s_crhse_eovol(MXEXIT), s_crhse_tw, s_crhse_sdif(4, 5), s_crhse_sdpm(6, 3), &
         s_crhse_bedwid, s_crhse_bedwrn, s_crhse_por, s_crhse_db50e, s_crhse_db50m, s_crhse_wsande, &
         s_crhse_rsed(10), s_crhse_ssed(4), s_crhse_tsed(3), s_crhse_beddep, s_crhse_sdcf1(4, 5), &
         s_crhse_sdcf2(4, 5), s_crhse_sdcf3(MXEXIT, 4, 5)
   REAL(KIND=REAL64) :: s_crhse_vol, s_crhse_vols, s_crhse_sdst(3, 5)
   INTEGER :: s_crhse_dum1(2239), s_crhse_dum2(504), s_crhse_dum3(1003), s_crhse_dum4(13), &
         s_crhse_dum5(712), s_crhse_dum6, s_crhse_dum7(2), s_crhse_dum8(102), s_crhse_dum9(602), &
         s_crhse_dum10, s_crhse_dum11(2), s_crhse_dum12(8080), s_crhse_dum13(1375), s_crhse_dum14, &
         s_crhse_dum15(87), s_crhse_dumrch(38830)
   INTEGER :: s_crhse_asvec(11), s_crhse_unit(7), s_crhse_timfg(6), s_crhse_datim(5)
   REAL :: s_crhse_ised(4), s_crhse_sdgpm(3), s_crhse_depscr(4), s_crhse_rosed(4), &
         s_crhse_osed(mxexit, 4)
   REAL(KIND=REAL64) :: s_crhse_rssed(3)

   PUBLIC :: &
         s_crhse_hydrfg, s_crhse_htfg, s_crhse_sedfg, s_crhse_pflag, s_crhse_bflag, s_crhse_uunits, s_crhse_messu, &
         s_crhse_msgfl, s_crhse_rchno, s_crhse_nexits, s_crhse_ivl1, s_crhse_aux3fg, s_crhse_avdfp, s_crhse_twidfp, &
         s_crhse_hradfp, s_crhse_avvfp, s_crhse_taufp, s_crhse_twfp, s_crhse_sdiffp, s_crhse_rcsdfp, &
         s_crhse_sandfg, s_crhse_sdwct1, s_crhse_sdwct2, s_crhse_sdecnt, s_crhse_rsedfp, s_crhse_ssedfp, &
         s_crhse_tsedfp, s_crhse_bddpfp, s_crhse_depsfp, s_crhse_rosdfp, s_crhse_osedfp, s_crhse_delt60, &
         s_crhse_delts, s_crhse_delth, s_crhse_db50, s_crhse_len, s_crhse_stcor, s_crhse_slope, s_crhse_avdep, &
         s_crhse_twid, s_crhse_hrad, s_crhse_avvel, s_crhse_tau, s_crhse_ro, s_crhse_srovol, s_crhse_erovol, &
         s_crhse_sovol, s_crhse_eovol, s_crhse_tw, s_crhse_sdif, s_crhse_sdpm, s_crhse_bedwid, s_crhse_bedwrn, &
         s_crhse_por, s_crhse_db50e, s_crhse_db50m, s_crhse_wsande, s_crhse_rsed, s_crhse_ssed, s_crhse_tsed, &
         s_crhse_beddep, s_crhse_sdcf1, s_crhse_sdcf2, s_crhse_sdcf3, s_crhse_vol, s_crhse_vols, s_crhse_sdst, &
         s_crhse_datim, s_crhse_ised, s_crhse_sdgpm, s_crhse_depscr, s_crhse_rosed, s_crhse_osed, s_crhse_rssed

   EQUIVALENCE &
         (s_crhse_hydrfg, hspf_scratch_storage(1)), (s_crhse_adfg, hspf_scratch_storage(2)), &
         (s_crhse_consfg, hspf_scratch_storage(3)), (s_crhse_htfg, hspf_scratch_storage(4)), &
         (s_crhse_sedfg, hspf_scratch_storage(5)), (s_crhse_gqfg, hspf_scratch_storage(6)), &
         (s_crhse_oxfg, hspf_scratch_storage(7)), (s_crhse_nutfg, hspf_scratch_storage(8)), &
         (s_crhse_plkfg, hspf_scratch_storage(9)), (s_crhse_phfg, hspf_scratch_storage(10)), &
         (s_crhse_acidfg, hspf_scratch_storage(11)), (s_crhse_dumz, hspf_scratch_storage(12)), &
         (s_crhse_pflag, hspf_scratch_storage(14)), (s_crhse_bflag, hspf_scratch_storage(25)), &
         (s_crhse_dumy, hspf_scratch_storage(36)), (s_crhse_pivl, hspf_scratch_storage(37)), &
         (s_crhse_bivl, hspf_scratch_storage(38)), (s_crhse_pyrend, hspf_scratch_storage(39)), &
         (s_crhse_byrend, hspf_scratch_storage(40)), (s_crhse_rchpfg, hspf_scratch_storage(41)), &
         (s_crhse_rchbfg, hspf_scratch_storage(42)), (s_crhse_uunits, hspf_scratch_storage(43)), &
         (s_crhse_iunits, hspf_scratch_storage(44)), (s_crhse_ounits, hspf_scratch_storage(45)), &
         (s_crhse_punit, hspf_scratch_storage(46)), (s_crhse_bunit, hspf_scratch_storage(48)), &
         (s_crhse_messu, hspf_scratch_storage(50)), (s_crhse_msgfl, hspf_scratch_storage(51)), &
         (s_crhse_rchno, hspf_scratch_storage(52)), (s_crhse_rchid, hspf_scratch_storage(53)), &
         (s_crhse_delt, hspf_scratch_storage(58)), (s_crhse_delt60, hspf_scratch_storage(59)), &
         (s_crhse_delts, hspf_scratch_storage(60)), (s_crhse_nday, hspf_scratch_storage(61)), &
         (s_crhse_ndays, hspf_scratch_storage(73)), (s_crhse_lkfg, hspf_scratch_storage(74)), &
         (s_crhse_nexits, hspf_scratch_storage(75)), (s_crhse_hrfg, hspf_scratch_storage(76)), &
         (s_crhse_dayfg, hspf_scratch_storage(77)), (s_crhse_stfg, hspf_scratch_storage(78)), &
         (s_crhse_edayfg, hspf_scratch_storage(79)), (s_crhse_emonfg, hspf_scratch_storage(80)), &
         (s_crhse_epyrfg, hspf_scratch_storage(81)), (s_crhse_ebyrfg, hspf_scratch_storage(82)), &
         (s_crhse_yr, hspf_scratch_storage(83)), (s_crhse_mon, hspf_scratch_storage(84)), &
         (s_crhse_day, hspf_scratch_storage(85)), (s_crhse_hr, hspf_scratch_storage(86)), &
         (s_crhse_min, hspf_scratch_storage(87)), (s_crhse_ivl, hspf_scratch_storage(88)), &
         (s_crhse_ivl1, hspf_scratch_storage(89)), (s_crhse_pivlno, hspf_scratch_storage(90)), &
         (s_crhse_bivlno, hspf_scratch_storage(91)), (s_crhse_nxtmon, hspf_scratch_storage(92)), &
         (s_crhse_spafp, hspf_scratch_storage(93)), (s_crhse_spaknd, hspf_scratch_storage(94)), &
         (s_crhse_spivl, hspf_scratch_storage(95)), (s_crhse_spopno, hspf_scratch_storage(96)), &
         (s_crhse_spout, hspf_scratch_storage(97)), (s_crhse_spnund, hspf_scratch_storage(98)), &
         (s_crhse_dumgen, hspf_scratch_storage(99)), (s_crhse_dum1, hspf_scratch_storage(112)), &
         (s_crhse_aux3fg, hspf_scratch_storage(2351)), (s_crhse_dum2, hspf_scratch_storage(2352)), &
         (s_crhse_delth, hspf_scratch_storage(2856)), (s_crhse_db50, hspf_scratch_storage(2857)), &
         (s_crhse_dum3, hspf_scratch_storage(2858)), (s_crhse_len, hspf_scratch_storage(3861)), &
         (s_crhse_stcor, hspf_scratch_storage(3862)), (s_crhse_slope, hspf_scratch_storage(3863)), &
         (s_crhse_dum4, hspf_scratch_storage(3864)), (s_crhse_vol, hspf_scratch_storage(3877)), &
         (s_crhse_vols, hspf_scratch_storage(3879)), (s_crhse_dum5, hspf_scratch_storage(3881)), &
         (s_crhse_avdep, hspf_scratch_storage(4593)), (s_crhse_twid, hspf_scratch_storage(4594)), &
         (s_crhse_hrad, hspf_scratch_storage(4595)), (s_crhse_dum6, hspf_scratch_storage(4596)), &
         (s_crhse_avvel, hspf_scratch_storage(4597)), (s_crhse_dum7, hspf_scratch_storage(4598)), &
         (s_crhse_tau, hspf_scratch_storage(4600)), (s_crhse_ro, hspf_scratch_storage(4601)), &
         (s_crhse_dum8, hspf_scratch_storage(4602)), (s_crhse_volfp, hspf_scratch_storage(4704)), &
         (s_crhse_dum9, hspf_scratch_storage(4705)), (s_crhse_avdfp, hspf_scratch_storage(5307)), &
         (s_crhse_twidfp, hspf_scratch_storage(5308)), (s_crhse_hradfp, hspf_scratch_storage(5309))&
         , &
         (s_crhse_dum10, hspf_scratch_storage(5310)), (s_crhse_avvfp, hspf_scratch_storage(5311)), &
         (s_crhse_dum11, hspf_scratch_storage(5312)), (s_crhse_taufp, hspf_scratch_storage(5314)), &
         (s_crhse_rofp, hspf_scratch_storage(5315)), (s_crhse_dum12, hspf_scratch_storage(5316)), &
         (s_crhse_srovol, hspf_scratch_storage(13396)), &
         (s_crhse_erovol, hspf_scratch_storage(13397)), &
         (s_crhse_sovol, hspf_scratch_storage(13398)), (s_crhse_eovol, hspf_scratch_storage(13403))&
         , &
         (s_crhse_dum13, hspf_scratch_storage(13408)), (s_crhse_tw, hspf_scratch_storage(14783)), &
         (s_crhse_dum14, hspf_scratch_storage(14784)), (s_crhse_twfp, hspf_scratch_storage(14785)), &
         (s_crhse_dum15, hspf_scratch_storage(14786)), (s_crhse_sdif, hspf_scratch_storage(14873)), &
         (s_crhse_sdiffp, hspf_scratch_storage(14893)), &
         (s_crhse_rcsdfp, hspf_scratch_storage(14896)), &
         (s_crhse_sandfg, hspf_scratch_storage(14900)), (s_crhse_sdpm, hspf_scratch_storage(14901))&
         , &
         (s_crhse_bedwid, hspf_scratch_storage(14919)), &
         (s_crhse_bedwrn, hspf_scratch_storage(14920)), &
         (s_crhse_por, hspf_scratch_storage(14921)), (s_crhse_db50e, hspf_scratch_storage(14922)), &
         (s_crhse_db50m, hspf_scratch_storage(14923)), (s_crhse_wsande, hspf_scratch_storage(14924)&
         ), &
         (s_crhse_sdwct1, hspf_scratch_storage(14925)), &
         (s_crhse_sdwct2, hspf_scratch_storage(14931)), &
         (s_crhse_sdecnt, hspf_scratch_storage(14933)), &
         (s_crhse_dumrsd, hspf_scratch_storage(14936)), &
         (s_crhse_sdst, hspf_scratch_storage(14937)), (s_crhse_rsed, hspf_scratch_storage(14967)), &
         (s_crhse_ssed, hspf_scratch_storage(14977)), (s_crhse_tsed, hspf_scratch_storage(14981)), &
         (s_crhse_beddep, hspf_scratch_storage(14984)), &
         (s_crhse_rsedfp, hspf_scratch_storage(14985)), &
         (s_crhse_ssedfp, hspf_scratch_storage(14995)), &
         (s_crhse_tsedfp, hspf_scratch_storage(14999)), &
         (s_crhse_bddpfp, hspf_scratch_storage(15002)), (s_crhse_sdcf1, hspf_scratch_storage(15003)&
         ), &
         (s_crhse_sdcf2, hspf_scratch_storage(15023)), (s_crhse_depsfp, hspf_scratch_storage(15043)&
         ), &
         (s_crhse_rosdfp, hspf_scratch_storage(15047)), (s_crhse_sdcf3, hspf_scratch_storage(15051)&
         ), &
         (s_crhse_osedfp, hspf_scratch_storage(15151)), &
         (s_crhse_dumrch, hspf_scratch_storage(15171))
   EQUIVALENCE(s_crhse_asvec, s_crhse_hydrfg), (s_crhse_unit, s_crhse_uunits), (s_crhse_timfg, &
         s_crhse_hrfg), (s_crhse_datim, s_crhse_yr), (s_crhse_ised, s_crhse_sdif(1, 1)), (&
         s_crhse_sdgpm, &
         s_crhse_bedwid), (s_crhse_rssed, s_crhse_sdst(1, 1)), (s_crhse_depscr, &
         s_crhse_sdcf1(1, 1)), (s_crhse_rosed, s_crhse_sdcf2(1, 1)), &
         (s_crhse_osed, s_crhse_sdcf3(1, 1, 1))

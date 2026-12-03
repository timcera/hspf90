   ! CRHRQ.INC
   INTEGER :: s_crhrq_hydrfg, s_crhrq_adfg, s_crhrq_consfg, s_crhrq_htfg, s_crhrq_sedfg, &
         s_crhrq_gqfg, s_crhrq_oxfg, s_crhrq_nutfg, s_crhrq_plkfg, s_crhrq_phfg, s_crhrq_acidfg, &
         s_crhrq_dumz(2), s_crhrq_pflag(11), s_crhrq_bflag(11), s_crhrq_dumy(1), s_crhrq_pivl, &
         s_crhrq_bivl, s_crhrq_pyrend, s_crhrq_byrend, s_crhrq_rchpfg, s_crhrq_rchbfg, &
         s_crhrq_uunits, s_crhrq_iunits, s_crhrq_ounits, s_crhrq_punit(2), s_crhrq_bunit(2), &
         s_crhrq_messu, s_crhrq_msgfl, s_crhrq_rchno, s_crhrq_rchid(5), s_crhrq_nday(12), &
         s_crhrq_ndays, s_crhrq_lkfg, s_crhrq_nexits, s_crhrq_hrfg, s_crhrq_dayfg, s_crhrq_stfg, &
         s_crhrq_edayfg, s_crhrq_emonfg, s_crhrq_epyrfg, s_crhrq_ebyrfg, s_crhrq_yr, s_crhrq_mon, &
         s_crhrq_day, s_crhrq_hr, s_crhrq_min, s_crhrq_ivl, s_crhrq_ivl1, s_crhrq_pivlno, &
         s_crhrq_bivlno, s_crhrq_nxtmon, s_crhrq_spafp, s_crhrq_spaknd, s_crhrq_spivl, &
         s_crhrq_spopno, s_crhrq_spout, s_crhrq_spnund, s_crhrq_dumgen(13), s_crhrq_volfp, &
         s_crhrq_avdfp, s_crhrq_avvfp, s_crhrq_twfp, s_crhrq_benrfg, s_crhrq_tamfg, s_crhrq_no2fg, &
         s_crhrq_po4fg, s_crhrq_amvfg, s_crhrq_denfg, s_crhrq_adnhfg, s_crhrq_adpofg
   REAL :: s_crhrq_delt, s_crhrq_delt60, s_crhrq_delts, s_crhrq_avdep, s_crhrq_avvel, &
         s_crhrq_tw, s_crhrq_scrvel, s_crhrq_scrmul, s_crhrq_rqflid(2), s_crhrq_scrfac, &
         s_crhrq_depcor, s_crhrq_avdepe, s_crhrq_avvele, s_crhrq_supsat, s_crhrq_dox, s_crhrq_bod, &
         s_crhrq_oxst2(2, 5), s_crhrq_satdo, s_crhrq_oxcf3(9, 5), s_crhrq_no3, s_crhrq_tam, &
         s_crhrq_no2, s_crhrq_po4, s_crhrq_nh4, s_crhrq_nh3, s_crhrq_rno3, s_crhrq_rtam, &
         s_crhrq_rno2, s_crhrq_rpo4, s_crhrq_rnh4, s_crhrq_rnh3, s_crhrq_rsnh4(12), s_crhrq_rspo4(&
         12), &
         s_crhrq_nust(4, 5)
   REAL(KIND=REAL64) :: s_crhrq_vol, s_crhrq_vols
   INTEGER :: s_crhrq_dum1(3765), s_crhrq_dum2(712), s_crhrq_dum3(3), s_crhrq_dum4(106), &
         s_crhrq_dum5(602), s_crhrq_dum6(3), s_crhrq_dum7(9471), s_crhrq_dum8, s_crhrq_dum9(4800), &
         s_crhrq_dum10(19), s_crhrq_dum11(13), s_crhrq_dum12(77), s_crhrq_dum13(159), s_crhrq_dum14&
         (111), &
         s_crhrq_dum15(6), s_crhrq_dumrch(33899)
   INTEGER :: s_crhrq_asvec(11), s_crhrq_unit(7), s_crhrq_timfg(6), s_crhrq_datim(5), &
         s_crhrq_nupm1(7)
   REAL :: s_crhrq_scrpm(2), s_crhrq_oxst(2), s_crhrq_rdox, s_crhrq_rbod, s_crhrq_readox, &
         s_crhrq_boddox, s_crhrq_bendox, s_crhrq_nitdox, s_crhrq_phydox, s_crhrq_zoodox, &
         s_crhrq_baldox, s_crhrq_totdox, s_crhrq_dnust(6), s_crhrq_dnust2(6), s_crhrq_rrno3, &
         s_crhrq_rrtam, s_crhrq_rrno2, s_crhrq_rrpo4

   PUBLIC :: &
         s_crhrq_hydrfg, s_crhrq_htfg, s_crhrq_nutfg, s_crhrq_plkfg, s_crhrq_phfg, s_crhrq_uunits, s_crhrq_messu, &
         s_crhrq_msgfl, s_crhrq_rchno, s_crhrq_ivl1, s_crhrq_avdfp, s_crhrq_avvfp, s_crhrq_twfp, s_crhrq_benrfg, &
         s_crhrq_adnhfg, s_crhrq_adpofg, s_crhrq_avdep, s_crhrq_avvel, s_crhrq_tw, s_crhrq_scrvel, s_crhrq_scrmul, &
         s_crhrq_rqflid, s_crhrq_scrfac, s_crhrq_depcor, s_crhrq_avdepe, s_crhrq_avvele, s_crhrq_supsat, &
         s_crhrq_dox, s_crhrq_bod, s_crhrq_satdo, s_crhrq_no3, s_crhrq_tam, s_crhrq_no2, s_crhrq_po4, s_crhrq_nh4, &
         s_crhrq_nh3, s_crhrq_rno3, s_crhrq_rtam, s_crhrq_rno2, s_crhrq_rpo4, s_crhrq_rnh4, s_crhrq_rnh3, &
         s_crhrq_rsnh4, s_crhrq_rspo4, s_crhrq_vol, s_crhrq_datim, s_crhrq_scrpm, s_crhrq_rdox, s_crhrq_rbod, &
         s_crhrq_readox, s_crhrq_boddox, s_crhrq_bendox, s_crhrq_nitdox, s_crhrq_phydox, s_crhrq_zoodox, &
         s_crhrq_baldox, s_crhrq_totdox, s_crhrq_rrno3, s_crhrq_rrtam, s_crhrq_rrno2, s_crhrq_rrpo4

   EQUIVALENCE &
         (s_crhrq_hydrfg, hspf_scratch_storage(1)), (s_crhrq_adfg, hspf_scratch_storage(2)), &
         (s_crhrq_consfg, hspf_scratch_storage(3)), (s_crhrq_htfg, hspf_scratch_storage(4)), &
         (s_crhrq_sedfg, hspf_scratch_storage(5)), (s_crhrq_gqfg, hspf_scratch_storage(6)), &
         (s_crhrq_oxfg, hspf_scratch_storage(7)), (s_crhrq_nutfg, hspf_scratch_storage(8)), &
         (s_crhrq_plkfg, hspf_scratch_storage(9)), (s_crhrq_phfg, hspf_scratch_storage(10)), &
         (s_crhrq_acidfg, hspf_scratch_storage(11)), (s_crhrq_dumz, hspf_scratch_storage(12)), &
         (s_crhrq_pflag, hspf_scratch_storage(14)), (s_crhrq_bflag, hspf_scratch_storage(25)), &
         (s_crhrq_dumy, hspf_scratch_storage(36)), (s_crhrq_pivl, hspf_scratch_storage(37)), &
         (s_crhrq_bivl, hspf_scratch_storage(38)), (s_crhrq_pyrend, hspf_scratch_storage(39)), &
         (s_crhrq_byrend, hspf_scratch_storage(40)), (s_crhrq_rchpfg, hspf_scratch_storage(41)), &
         (s_crhrq_rchbfg, hspf_scratch_storage(42)), (s_crhrq_uunits, hspf_scratch_storage(43)), &
         (s_crhrq_iunits, hspf_scratch_storage(44)), (s_crhrq_ounits, hspf_scratch_storage(45)), &
         (s_crhrq_punit, hspf_scratch_storage(46)), (s_crhrq_bunit, hspf_scratch_storage(48)), &
         (s_crhrq_messu, hspf_scratch_storage(50)), (s_crhrq_msgfl, hspf_scratch_storage(51)), &
         (s_crhrq_rchno, hspf_scratch_storage(52)), (s_crhrq_rchid, hspf_scratch_storage(53)), &
         (s_crhrq_delt, hspf_scratch_storage(58)), (s_crhrq_delt60, hspf_scratch_storage(59)), &
         (s_crhrq_delts, hspf_scratch_storage(60)), (s_crhrq_nday, hspf_scratch_storage(61)), &
         (s_crhrq_ndays, hspf_scratch_storage(73)), (s_crhrq_lkfg, hspf_scratch_storage(74)), &
         (s_crhrq_nexits, hspf_scratch_storage(75)), (s_crhrq_hrfg, hspf_scratch_storage(76)), &
         (s_crhrq_dayfg, hspf_scratch_storage(77)), (s_crhrq_stfg, hspf_scratch_storage(78)), &
         (s_crhrq_edayfg, hspf_scratch_storage(79)), (s_crhrq_emonfg, hspf_scratch_storage(80)), &
         (s_crhrq_epyrfg, hspf_scratch_storage(81)), (s_crhrq_ebyrfg, hspf_scratch_storage(82)), &
         (s_crhrq_yr, hspf_scratch_storage(83)), (s_crhrq_mon, hspf_scratch_storage(84)), &
         (s_crhrq_day, hspf_scratch_storage(85)), (s_crhrq_hr, hspf_scratch_storage(86)), &
         (s_crhrq_min, hspf_scratch_storage(87)), (s_crhrq_ivl, hspf_scratch_storage(88)), &
         (s_crhrq_ivl1, hspf_scratch_storage(89)), (s_crhrq_pivlno, hspf_scratch_storage(90)), &
         (s_crhrq_bivlno, hspf_scratch_storage(91)), (s_crhrq_nxtmon, hspf_scratch_storage(92)), &
         (s_crhrq_spafp, hspf_scratch_storage(93)), (s_crhrq_spaknd, hspf_scratch_storage(94)), &
         (s_crhrq_spivl, hspf_scratch_storage(95)), (s_crhrq_spopno, hspf_scratch_storage(96)), &
         (s_crhrq_spout, hspf_scratch_storage(97)), (s_crhrq_spnund, hspf_scratch_storage(98)), &
         (s_crhrq_dumgen, hspf_scratch_storage(99)), (s_crhrq_dum1, hspf_scratch_storage(112)), &
         (s_crhrq_vol, hspf_scratch_storage(3877)), (s_crhrq_vols, hspf_scratch_storage(3879)), &
         (s_crhrq_dum2, hspf_scratch_storage(3881)), (s_crhrq_avdep, hspf_scratch_storage(4593)), &
         (s_crhrq_dum3, hspf_scratch_storage(4594)), (s_crhrq_avvel, hspf_scratch_storage(4597)), &
         (s_crhrq_dum4, hspf_scratch_storage(4598)), (s_crhrq_volfp, hspf_scratch_storage(4704)), &
         (s_crhrq_dum5, hspf_scratch_storage(4705)), (s_crhrq_avdfp, hspf_scratch_storage(5307)), &
         (s_crhrq_dum6, hspf_scratch_storage(5308)), (s_crhrq_avvfp, hspf_scratch_storage(5311)), &
         (s_crhrq_dum7, hspf_scratch_storage(5312)), (s_crhrq_tw, hspf_scratch_storage(14783)), &
         (s_crhrq_dum8, hspf_scratch_storage(14784)), (s_crhrq_twfp, hspf_scratch_storage(14785)), &
         (s_crhrq_dum9, hspf_scratch_storage(14786)), (s_crhrq_benrfg, hspf_scratch_storage(19586))&
         , &
         (s_crhrq_scrvel, hspf_scratch_storage(19587)), &
         (s_crhrq_scrmul, hspf_scratch_storage(19588)), &
         (s_crhrq_rqflid, hspf_scratch_storage(19589)), &
         (s_crhrq_scrfac, hspf_scratch_storage(19591)), &
         (s_crhrq_depcor, hspf_scratch_storage(19592)), &
         (s_crhrq_avdepe, hspf_scratch_storage(19593)), &
         (s_crhrq_avvele, hspf_scratch_storage(19594)), (s_crhrq_dum10, hspf_scratch_storage(19595)&
         ), &
         (s_crhrq_supsat, hspf_scratch_storage(19614)), (s_crhrq_dum11, hspf_scratch_storage(19615)&
         ), &
         (s_crhrq_dox, hspf_scratch_storage(19628)), (s_crhrq_bod, hspf_scratch_storage(19629)), &
         (s_crhrq_oxst2, hspf_scratch_storage(19630)), (s_crhrq_satdo, hspf_scratch_storage(19640))&
         , &
         (s_crhrq_dum12, hspf_scratch_storage(19641)), (s_crhrq_oxcf3, hspf_scratch_storage(19718))&
         , &
         (s_crhrq_dum13, hspf_scratch_storage(19763)), (s_crhrq_tamfg, hspf_scratch_storage(19922))&
         , &
         (s_crhrq_no2fg, hspf_scratch_storage(19923)), (s_crhrq_po4fg, hspf_scratch_storage(19924))&
         , &
         (s_crhrq_amvfg, hspf_scratch_storage(19925)), (s_crhrq_denfg, hspf_scratch_storage(19926))&
         , &
         (s_crhrq_adnhfg, hspf_scratch_storage(19927)), &
         (s_crhrq_adpofg, hspf_scratch_storage(19928)), &
         (s_crhrq_dum14, hspf_scratch_storage(19929)), (s_crhrq_no3, hspf_scratch_storage(20040)), &
         (s_crhrq_tam, hspf_scratch_storage(20041)), (s_crhrq_no2, hspf_scratch_storage(20042)), &
         (s_crhrq_po4, hspf_scratch_storage(20043)), (s_crhrq_nh4, hspf_scratch_storage(20044)), &
         (s_crhrq_nh3, hspf_scratch_storage(20045)), (s_crhrq_dum15, hspf_scratch_storage(20046)), &
         (s_crhrq_rno3, hspf_scratch_storage(20052)), (s_crhrq_rtam, hspf_scratch_storage(20053)), &
         (s_crhrq_rno2, hspf_scratch_storage(20054)), (s_crhrq_rpo4, hspf_scratch_storage(20055)), &
         (s_crhrq_rnh4, hspf_scratch_storage(20056)), (s_crhrq_rnh3, hspf_scratch_storage(20057)), &
         (s_crhrq_rsnh4, hspf_scratch_storage(20058)), (s_crhrq_rspo4, hspf_scratch_storage(20070))&
         , &
         (s_crhrq_nust, hspf_scratch_storage(20082)), (s_crhrq_dumrch, hspf_scratch_storage(20102))
   EQUIVALENCE(s_crhrq_asvec, s_crhrq_hydrfg), (s_crhrq_unit, s_crhrq_uunits), (s_crhrq_timfg, &
         s_crhrq_hrfg), (s_crhrq_datim, s_crhrq_yr), (s_crhrq_scrpm, s_crhrq_scrvel), (s_crhrq_oxst&
         , &
         s_crhrq_dox), (s_crhrq_rdox, s_crhrq_oxst2(1, 1)), (s_crhrq_rbod, s_crhrq_oxst2(2, 1)), &
         (s_crhrq_readox, s_crhrq_oxcf3(1, 1)), (s_crhrq_boddox, s_crhrq_oxcf3(2, 1)), (&
         s_crhrq_bendox, &
         s_crhrq_oxcf3(3, 1)), (s_crhrq_nitdox, s_crhrq_oxcf3(4, 1)), (s_crhrq_phydox, &
         s_crhrq_oxcf3(5, 1)), &
         (s_crhrq_zoodox, s_crhrq_oxcf3(6, 1)), (s_crhrq_baldox, s_crhrq_oxcf3(7, 1)), (&
         s_crhrq_totdox, &
         s_crhrq_oxcf3(8, 1)), (s_crhrq_nupm1, s_crhrq_tamfg), (s_crhrq_dnust, s_crhrq_no3), (&
         s_crhrq_dnust2, &
         s_crhrq_rno3), (s_crhrq_rrno3, s_crhrq_nust(1, 1)), (s_crhrq_rrtam, s_crhrq_nust(2, 1)), (&
         s_crhrq_rrno2, s_crhrq_nust(3, 1)), (s_crhrq_rrpo4, s_crhrq_nust(4, 1))

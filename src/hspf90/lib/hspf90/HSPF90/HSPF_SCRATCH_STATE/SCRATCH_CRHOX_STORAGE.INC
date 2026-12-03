   ! CRHOX.INC
   INTEGER :: s_crhox_hydrfg, s_crhox_adfg, s_crhox_consfg, s_crhox_htfg, s_crhox_sedfg, &
         s_crhox_gqfg, s_crhox_oxfg, s_crhox_nutfg, s_crhox_plkfg, s_crhox_phfg, s_crhox_acidfg, &
         s_crhox_dumz(2), s_crhox_pflag(11), s_crhox_bflag(11), s_crhox_dumy(1), s_crhox_pivl, &
         s_crhox_bivl, s_crhox_pyrend, s_crhox_byrend, s_crhox_rchpfg, s_crhox_rchbfg, &
         s_crhox_uunits, s_crhox_iunits, s_crhox_ounits, s_crhox_punit(2), s_crhox_bunit(2), &
         s_crhox_messu, s_crhox_msgfl, s_crhox_rchno, s_crhox_rchid(5), s_crhox_nday(12), &
         s_crhox_ndays, s_crhox_lkfg, s_crhox_nexits, s_crhox_hrfg, s_crhox_dayfg, s_crhox_stfg, &
         s_crhox_edayfg, s_crhox_emonfg, s_crhox_epyrfg, s_crhox_ebyrfg, s_crhox_yr, s_crhox_mon, &
         s_crhox_day, s_crhox_hr, s_crhox_min, s_crhox_ivl, s_crhox_ivl1, s_crhox_pivlno, &
         s_crhox_bivlno, s_crhox_nxtmon, s_crhox_spafp, s_crhox_spaknd, s_crhox_spivl, &
         s_crhox_spopno, s_crhox_spout, s_crhox_spnund, s_crhox_dumgen(13), s_crhox_precfp, &
         s_crhox_volfp, s_crhox_safp, s_crhox_gatfp, s_crhox_wdfp, s_crhox_twfp, s_crhox_gqalfg(7), &
         s_crhox_benrfg, s_crhox_oxifx(2), s_crhox_rcoxfp(2), s_crhox_reamfg, s_crhox_dopfg, &
         s_crhox_oxwcnt, s_crhox_dofp, s_crhox_bodfp, s_crhox_satfp, s_crhox_oxcf1x(2), &
         s_crhox_oxcf2x(mxexit, 2), s_crhox_oxcf3x(9), s_crhox_oxcf4x(8)
   REAL :: s_crhox_delt, s_crhox_delt60, s_crhox_delts, s_crhox_prec, s_crhox_delth, &
         s_crhox_len, s_crhox_stcor, s_crhox_sarea, s_crhox_srovol, s_crhox_erovol, s_crhox_sovol(&
         MXEXIT), &
         s_crhox_eovol(MXEXIT), s_crhox_gatmp, s_crhox_wind, s_crhox_elev, s_crhox_cfpres, &
         s_crhox_tw, s_crhox_scrfac, s_crhox_depcor, s_crhox_avdepe, s_crhox_avvele, &
         s_crhox_oxif(2, 5), &
         s_crhox_kbod20, s_crhox_tcbod, s_crhox_kodset, s_crhox_supsat, s_crhox_cforea, &
         s_crhox_reakt, s_crhox_benod, s_crhox_tcben, s_crhox_expod, s_crhox_brbod(2), &
         s_crhox_exprel, s_crhox_tcginv, s_crhox_reak, s_crhox_expred, s_crhox_exprev, s_crhox_dox, &
         s_crhox_bod, s_crhox_oxst2(2, 5), s_crhox_satdo, s_crhox_oxcf1(2, 5), s_crhox_korea, &
         s_crhox_bodox, s_crhox_oxcf2(mxexit, 2, 5), s_crhox_oxcf3(9, 5), s_crhox_oxcf4(8, 5)
   REAL(KIND=REAL64) :: s_crhox_vol, s_crhox_vols
   INTEGER :: s_crhox_dum1(505), s_crhox_dum2(207), s_crhox_dum3(2030), s_crhox_dum4(1004), &
         s_crhox_dum5(14), s_crhox_dum6(715), s_crhox_dum7(107), s_crhox_dum8(605), s_crhox_dum9(&
         8085), &
         s_crhox_dum10(1099), s_crhox_dum11(6), s_crhox_dum12(5), s_crhox_dum13(29), &
         s_crhox_dum14(230), s_crhox_dum15, s_crhox_dum16(809), s_crhox_dum17(3984), s_crhox_dum18(&
         4), &
         s_crhox_dumrch(34181)
   INTEGER :: s_crhox_asvec(11), s_crhox_unit(7), s_crhox_timfg(6), s_crhox_datim(5), &
         s_crhox_idofp, s_crhox_iodfp, s_crhox_oxstx(2), s_crhox_rodofp, s_crhox_roodfp, &
         s_crhox_odofp(mxexit), s_crhox_oodfp(mxexit)
   REAL :: s_crhox_idox, s_crhox_ibod, s_crhox_oxpm2(4), s_crhox_oxpm3(6), s_crhox_oxpm4(4)&
         , &
         s_crhox_oxst(2), s_crhox_rdox, s_crhox_rbod, s_crhox_rodox, s_crhox_robod, s_crhox_odox(&
         mxexit), &
         s_crhox_obod(mxexit), s_crhox_readox, s_crhox_boddox, s_crhox_bendox, &
         s_crhox_nitdox, s_crhox_phydox, s_crhox_zoodox, s_crhox_baldox, s_crhox_totdox, &
         s_crhox_prcdox, s_crhox_decbod, s_crhox_bnrbod, s_crhox_snkbod, s_crhox_denbod, &
         s_crhox_phybod, s_crhox_zoobod, s_crhox_balbod, s_crhox_totbod

   PUBLIC :: &
         s_crhox_hydrfg, s_crhox_htfg, s_crhox_gqfg, s_crhox_oxfg, s_crhox_pflag, s_crhox_bflag, s_crhox_uunits, &
         s_crhox_messu, s_crhox_msgfl, s_crhox_rchno, s_crhox_lkfg, s_crhox_nexits, s_crhox_ivl1, s_crhox_precfp, &
         s_crhox_gatfp, s_crhox_wdfp, s_crhox_gqalfg, s_crhox_benrfg, s_crhox_rcoxfp, s_crhox_reamfg, &
         s_crhox_dopfg, s_crhox_oxwcnt, s_crhox_satfp, s_crhox_oxcf1x, s_crhox_oxcf2x, s_crhox_oxcf3x, &
         s_crhox_oxcf4x, s_crhox_delt60, s_crhox_delts, s_crhox_prec, s_crhox_delth, s_crhox_len, s_crhox_stcor, &
         s_crhox_sarea, s_crhox_srovol, s_crhox_erovol, s_crhox_sovol, s_crhox_eovol, s_crhox_gatmp, s_crhox_wind, &
         s_crhox_elev, s_crhox_cfpres, s_crhox_tw, s_crhox_scrfac, s_crhox_depcor, s_crhox_avdepe, s_crhox_avvele, &
         s_crhox_oxif, s_crhox_kbod20, s_crhox_tcbod, s_crhox_kodset, s_crhox_cforea, s_crhox_reakt, s_crhox_benod, &
         s_crhox_tcben, s_crhox_expod, s_crhox_brbod, s_crhox_exprel, s_crhox_tcginv, s_crhox_reak, s_crhox_expred, &
         s_crhox_exprev, s_crhox_dox, s_crhox_bod, s_crhox_oxst2, s_crhox_satdo, s_crhox_oxcf1, s_crhox_korea, &
         s_crhox_bodox, s_crhox_oxcf2, s_crhox_oxcf3, s_crhox_oxcf4, s_crhox_vol, s_crhox_vols, s_crhox_datim, &
         s_crhox_idofp, s_crhox_iodfp, s_crhox_oxstx, s_crhox_idox, s_crhox_ibod, s_crhox_oxpm2, s_crhox_oxpm3, &
         s_crhox_oxpm4, s_crhox_oxst, s_crhox_rdox, s_crhox_rbod, s_crhox_rodox, s_crhox_robod, s_crhox_odox, &
         s_crhox_obod, s_crhox_readox, s_crhox_boddox, s_crhox_bendox, s_crhox_totdox, s_crhox_prcdox, &
         s_crhox_decbod, s_crhox_bnrbod, s_crhox_snkbod, s_crhox_totbod

   EQUIVALENCE &
         (s_crhox_hydrfg, hspf_scratch_storage(1)), (s_crhox_adfg, hspf_scratch_storage(2)), &
         (s_crhox_consfg, hspf_scratch_storage(3)), (s_crhox_htfg, hspf_scratch_storage(4)), &
         (s_crhox_sedfg, hspf_scratch_storage(5)), (s_crhox_gqfg, hspf_scratch_storage(6)), &
         (s_crhox_oxfg, hspf_scratch_storage(7)), (s_crhox_nutfg, hspf_scratch_storage(8)), &
         (s_crhox_plkfg, hspf_scratch_storage(9)), (s_crhox_phfg, hspf_scratch_storage(10)), &
         (s_crhox_acidfg, hspf_scratch_storage(11)), (s_crhox_dumz, hspf_scratch_storage(12)), &
         (s_crhox_pflag, hspf_scratch_storage(14)), (s_crhox_bflag, hspf_scratch_storage(25)), &
         (s_crhox_dumy, hspf_scratch_storage(36)), (s_crhox_pivl, hspf_scratch_storage(37)), &
         (s_crhox_bivl, hspf_scratch_storage(38)), (s_crhox_pyrend, hspf_scratch_storage(39)), &
         (s_crhox_byrend, hspf_scratch_storage(40)), (s_crhox_rchpfg, hspf_scratch_storage(41)), &
         (s_crhox_rchbfg, hspf_scratch_storage(42)), (s_crhox_uunits, hspf_scratch_storage(43)), &
         (s_crhox_iunits, hspf_scratch_storage(44)), (s_crhox_ounits, hspf_scratch_storage(45)), &
         (s_crhox_punit, hspf_scratch_storage(46)), (s_crhox_bunit, hspf_scratch_storage(48)), &
         (s_crhox_messu, hspf_scratch_storage(50)), (s_crhox_msgfl, hspf_scratch_storage(51)), &
         (s_crhox_rchno, hspf_scratch_storage(52)), (s_crhox_rchid, hspf_scratch_storage(53)), &
         (s_crhox_delt, hspf_scratch_storage(58)), (s_crhox_delt60, hspf_scratch_storage(59)), &
         (s_crhox_delts, hspf_scratch_storage(60)), (s_crhox_nday, hspf_scratch_storage(61)), &
         (s_crhox_ndays, hspf_scratch_storage(73)), (s_crhox_lkfg, hspf_scratch_storage(74)), &
         (s_crhox_nexits, hspf_scratch_storage(75)), (s_crhox_hrfg, hspf_scratch_storage(76)), &
         (s_crhox_dayfg, hspf_scratch_storage(77)), (s_crhox_stfg, hspf_scratch_storage(78)), &
         (s_crhox_edayfg, hspf_scratch_storage(79)), (s_crhox_emonfg, hspf_scratch_storage(80)), &
         (s_crhox_epyrfg, hspf_scratch_storage(81)), (s_crhox_ebyrfg, hspf_scratch_storage(82)), &
         (s_crhox_yr, hspf_scratch_storage(83)), (s_crhox_mon, hspf_scratch_storage(84)), &
         (s_crhox_day, hspf_scratch_storage(85)), (s_crhox_hr, hspf_scratch_storage(86)), &
         (s_crhox_min, hspf_scratch_storage(87)), (s_crhox_ivl, hspf_scratch_storage(88)), &
         (s_crhox_ivl1, hspf_scratch_storage(89)), (s_crhox_pivlno, hspf_scratch_storage(90)), &
         (s_crhox_bivlno, hspf_scratch_storage(91)), (s_crhox_nxtmon, hspf_scratch_storage(92)), &
         (s_crhox_spafp, hspf_scratch_storage(93)), (s_crhox_spaknd, hspf_scratch_storage(94)), &
         (s_crhox_spivl, hspf_scratch_storage(95)), (s_crhox_spopno, hspf_scratch_storage(96)), &
         (s_crhox_spout, hspf_scratch_storage(97)), (s_crhox_spnund, hspf_scratch_storage(98)), &
         (s_crhox_dumgen, hspf_scratch_storage(99)), (s_crhox_dum1, hspf_scratch_storage(112)), &
         (s_crhox_prec, hspf_scratch_storage(617)), (s_crhox_dum2, hspf_scratch_storage(618)), &
         (s_crhox_precfp, hspf_scratch_storage(825)), (s_crhox_dum3, hspf_scratch_storage(826)), &
         (s_crhox_delth, hspf_scratch_storage(2856)), (s_crhox_dum4, hspf_scratch_storage(2857)), &
         (s_crhox_len, hspf_scratch_storage(3861)), (s_crhox_stcor, hspf_scratch_storage(3862)), &
         (s_crhox_dum5, hspf_scratch_storage(3863)), (s_crhox_vol, hspf_scratch_storage(3877)), &
         (s_crhox_vols, hspf_scratch_storage(3879)), (s_crhox_dum6, hspf_scratch_storage(3881)), &
         (s_crhox_sarea, hspf_scratch_storage(4596)), (s_crhox_dum7, hspf_scratch_storage(4597)), &
         (s_crhox_volfp, hspf_scratch_storage(4704)), (s_crhox_dum8, hspf_scratch_storage(4705)), &
         (s_crhox_safp, hspf_scratch_storage(5310)), (s_crhox_dum9, hspf_scratch_storage(5311)), &
         (s_crhox_srovol, hspf_scratch_storage(13396)), &
         (s_crhox_erovol, hspf_scratch_storage(13397)), &
         (s_crhox_sovol, hspf_scratch_storage(13398)), (s_crhox_eovol, hspf_scratch_storage(13403))&
         , &
         (s_crhox_dum10, hspf_scratch_storage(13408)), (s_crhox_gatmp, hspf_scratch_storage(14507))&
         , &
         (s_crhox_wind, hspf_scratch_storage(14508)), (s_crhox_dum11, hspf_scratch_storage(14509)), &
         (s_crhox_gatfp, hspf_scratch_storage(14515)), (s_crhox_wdfp, hspf_scratch_storage(14516)), &
         (s_crhox_dum12, hspf_scratch_storage(14517)), (s_crhox_elev, hspf_scratch_storage(14522)), &
         (s_crhox_dum13, hspf_scratch_storage(14523)), (s_crhox_cfpres, hspf_scratch_storage(14552)&
         ), &
         (s_crhox_dum14, hspf_scratch_storage(14553)), (s_crhox_tw, hspf_scratch_storage(14783)), &
         (s_crhox_dum15, hspf_scratch_storage(14784)), (s_crhox_twfp, hspf_scratch_storage(14785)), &
         (s_crhox_dum16, hspf_scratch_storage(14786)), (s_crhox_gqalfg, hspf_scratch_storage(15595)&
         ), &
         (s_crhox_dum17, hspf_scratch_storage(15602)), (s_crhox_benrfg, hspf_scratch_storage(19586)&
         ), &
         (s_crhox_dum18, hspf_scratch_storage(19587)), (s_crhox_scrfac, hspf_scratch_storage(19591)&
         ), &
         (s_crhox_depcor, hspf_scratch_storage(19592)), &
         (s_crhox_avdepe, hspf_scratch_storage(19593)), &
         (s_crhox_avvele, hspf_scratch_storage(19594)), (s_crhox_oxif, hspf_scratch_storage(19595))&
         , &
         (s_crhox_oxifx, hspf_scratch_storage(19605)), (s_crhox_rcoxfp, hspf_scratch_storage(19607)&
         ), &
         (s_crhox_reamfg, hspf_scratch_storage(19609)), (s_crhox_dopfg, hspf_scratch_storage(19610)&
         ), &
         (s_crhox_kbod20, hspf_scratch_storage(19611)), (s_crhox_tcbod, hspf_scratch_storage(19612)&
         ), &
         (s_crhox_kodset, hspf_scratch_storage(19613)), &
         (s_crhox_supsat, hspf_scratch_storage(19614)), &
         (s_crhox_cforea, hspf_scratch_storage(19615)), (s_crhox_reakt, hspf_scratch_storage(19616)&
         ), &
         (s_crhox_benod, hspf_scratch_storage(19617)), (s_crhox_tcben, hspf_scratch_storage(19618))&
         , &
         (s_crhox_expod, hspf_scratch_storage(19619)), (s_crhox_brbod, hspf_scratch_storage(19620))&
         , &
         (s_crhox_exprel, hspf_scratch_storage(19622)), &
         (s_crhox_tcginv, hspf_scratch_storage(19623)), &
         (s_crhox_reak, hspf_scratch_storage(19624)), (s_crhox_expred, hspf_scratch_storage(19625))&
         , &
         (s_crhox_exprev, hspf_scratch_storage(19626)), &
         (s_crhox_oxwcnt, hspf_scratch_storage(19627)), &
         (s_crhox_dox, hspf_scratch_storage(19628)), (s_crhox_bod, hspf_scratch_storage(19629)), &
         (s_crhox_oxst2, hspf_scratch_storage(19630)), (s_crhox_satdo, hspf_scratch_storage(19640))&
         , &
         (s_crhox_dofp, hspf_scratch_storage(19641)), (s_crhox_bodfp, hspf_scratch_storage(19642)), &
         (s_crhox_satfp, hspf_scratch_storage(19643)), (s_crhox_oxcf1, hspf_scratch_storage(19644))&
         , &
         (s_crhox_oxcf1x, hspf_scratch_storage(19654)), (s_crhox_korea, hspf_scratch_storage(19656)&
         ), &
         (s_crhox_bodox, hspf_scratch_storage(19657)), (s_crhox_oxcf2, hspf_scratch_storage(19658))&
         , &
         (s_crhox_oxcf2x, hspf_scratch_storage(19708)), (s_crhox_oxcf3, hspf_scratch_storage(19718)&
         ), &
         (s_crhox_oxcf4, hspf_scratch_storage(19763)), (s_crhox_oxcf3x, hspf_scratch_storage(19803)&
         ), &
         (s_crhox_oxcf4x, hspf_scratch_storage(19812)), &
         (s_crhox_dumrch, hspf_scratch_storage(19820))
   EQUIVALENCE(s_crhox_asvec, s_crhox_hydrfg), (s_crhox_unit, s_crhox_uunits), (s_crhox_timfg, &
         s_crhox_hrfg), (s_crhox_datim, s_crhox_yr), (s_crhox_idox, s_crhox_oxif(1, 1)), (&
         s_crhox_ibod, &
         s_crhox_oxif(2, 1)), (s_crhox_idofp, s_crhox_oxifx(1)), (s_crhox_iodfp, &
         s_crhox_oxifx(2)), (s_crhox_oxpm2, s_crhox_kbod20), (s_crhox_oxpm3, s_crhox_benod), (&
         s_crhox_oxpm4, &
         s_crhox_tcginv), (s_crhox_oxst, s_crhox_dox), (s_crhox_rdox, s_crhox_oxst2(1, 1)), (&
         s_crhox_rbod, &
         s_crhox_oxst2(2, 1)), (s_crhox_oxstx, s_crhox_dofp), (s_crhox_rodox, s_crhox_oxcf1(1, 1)), &
         (&
         s_crhox_robod, s_crhox_oxcf1(2, 1)), (s_crhox_rodofp, &
         s_crhox_oxcf1x(1)), (s_crhox_roodfp, s_crhox_oxcf1x(2)), &
         (s_crhox_odox, s_crhox_oxcf2(1, 1, 1)), (&
         s_crhox_obod, s_crhox_oxcf2(1, 2, 1)), (s_crhox_odofp, s_crhox_oxcf2x(1, 1)), (&
         s_crhox_oodfp, &
         s_crhox_oxcf2x(1, 2)), (s_crhox_readox, s_crhox_oxcf3(1, 1))
   EQUIVALENCE(s_crhox_boddox, s_crhox_oxcf3(2, 1)), (s_crhox_bendox, s_crhox_oxcf3(3, 1)), (&
         s_crhox_nitdox, &
         s_crhox_oxcf3(4, 1)), (s_crhox_phydox, s_crhox_oxcf3(5, 1)), (s_crhox_zoodox, &
         s_crhox_oxcf3(6, 1)), &
         (s_crhox_baldox, s_crhox_oxcf3(7, 1)), (s_crhox_totdox, s_crhox_oxcf3(8, 1)), (&
         s_crhox_prcdox, &
         s_crhox_oxcf3(9, 1)), (s_crhox_decbod, s_crhox_oxcf4(1, 1)), (s_crhox_bnrbod, &
         s_crhox_oxcf4(2, 1)), &
         (s_crhox_snkbod, s_crhox_oxcf4(3, 1)), (s_crhox_denbod, s_crhox_oxcf4(4, 1)), (&
         s_crhox_phybod, &
         s_crhox_oxcf4(5, 1)), (s_crhox_zoobod, s_crhox_oxcf4(6, 1)), (s_crhox_balbod, &
         s_crhox_oxcf4(7, 1)), &
         (s_crhox_totbod, s_crhox_oxcf4(8, 1))

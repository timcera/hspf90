   ! CRHNU.INC
   INTEGER :: s_crhnu_hydrfg, s_crhnu_adfg, s_crhnu_consfg, s_crhnu_htfg, s_crhnu_sedfg, &
         s_crhnu_gqfg, s_crhnu_oxfg, s_crhnu_nutfg, s_crhnu_plkfg, s_crhnu_phfg, s_crhnu_acidfg, &
         s_crhnu_dumz(2), s_crhnu_pflag(11), s_crhnu_bflag(11), s_crhnu_dumy(1), s_crhnu_pivl, &
         s_crhnu_bivl, s_crhnu_pyrend, s_crhnu_byrend, s_crhnu_rchpfg, s_crhnu_rchbfg, &
         s_crhnu_uunits, s_crhnu_iunits, s_crhnu_ounits, s_crhnu_punit(2), s_crhnu_bunit(2), &
         s_crhnu_messu, s_crhnu_msgfl, s_crhnu_rchno, s_crhnu_rchid(5), s_crhnu_nday(12), &
         s_crhnu_ndays, s_crhnu_lkfg, s_crhnu_nexits, s_crhnu_hrfg, s_crhnu_dayfg, s_crhnu_stfg, &
         s_crhnu_edayfg, s_crhnu_emonfg, s_crhnu_epyrfg, s_crhnu_ebyrfg, s_crhnu_yr, s_crhnu_mon, &
         s_crhnu_day, s_crhnu_hr, s_crhnu_min, s_crhnu_ivl, s_crhnu_ivl1, s_crhnu_pivlno, &
         s_crhnu_bivlno, s_crhnu_nxtmon, s_crhnu_spafp, s_crhnu_spaknd, s_crhnu_spivl, &
         s_crhnu_spopno, s_crhnu_spout, s_crhnu_spnund, s_crhnu_dumgen(13), s_crhnu_precfp, &
         s_crhnu_volfp, s_crhnu_safp, s_crhnu_wdfp, s_crhnu_twfp, s_crhnu_ssedfp(4), s_crhnu_phvfp, &
         s_crhnu_phflag, s_crhnu_benrfg, s_crhnu_nuif1x(4), s_crhnu_rcdnux(4), &
         s_crhnu_nuif2x(3, 2), &
         s_crhnu_rcsnux(4, 2), s_crhnu_tnuifx(4), s_crhnu_nuaffp(3), s_crhnu_nuacfp(3), &
         s_crhnu_nuadfg(6), s_crhnu_tamfg, s_crhnu_no2fg, s_crhnu_po4fg, s_crhnu_amvfg, &
         s_crhnu_denfg, s_crhnu_adnhfg, s_crhnu_adpofg, s_crhnu_nuecnt(4), s_crhnu_nuwcnt(1), &
         s_crhnu_dnustx(6), s_crhnu_snh4x(3), s_crhnu_spo4x(3), s_crhnu_dnus2x(6), &
         s_crhnu_rsnh4x(12), &
         s_crhnu_rspo4x(12), s_crhnu_nustx(4), s_crhnu_nucf1x(4), s_crhnu_nucf2x(4, 2), &
         s_crhnu_tnuc1x(4), s_crhnu_nucf3x(4, 2), s_crhnu_nucf4x(7), s_crhnu_nucf5x(8), &
         s_crhnu_nucf6x(1), s_crhnu_nucf7x(6), s_crhnu_nucf8x(4, 2), s_crhnu_nucf9x(mxexit, 4), &
         s_crhnu_nuc10x(mxexit, 4, 2), s_crhnu_tnuc2x(mxexit, 4), s_crhnu_nuaddx(3), &
         s_crhnu_nuadwx(3), s_crhnu_nuadpx(3)
   REAL :: s_crhnu_delt, s_crhnu_delt60, s_crhnu_delts, s_crhnu_prec, s_crhnu_stcor, &
         s_crhnu_sarea, s_crhnu_srovol, s_crhnu_erovol, s_crhnu_sovol(mxexit), &
         s_crhnu_eovol(mxexit), &
         s_crhnu_wind, s_crhnu_tw, s_crhnu_rsed(10), s_crhnu_ssed(4), s_crhnu_sdcf1(4, 5), &
         s_crhnu_sdcf2(4, 5), s_crhnu_sdcf3(mxexit, 4, 5), s_crhnu_phval, s_crhnu_phvalm(12), &
         s_crhnu_scrfac, s_crhnu_depcor, s_crhnu_avdepe, s_crhnu_dox, s_crhnu_bod, s_crhnu_korea, &
         s_crhnu_bodox, s_crhnu_oxcf3(9, 5), s_crhnu_oxcf4(8, 5), s_crhnu_nuif1(4, 5), &
         s_crhnu_nuif2(4, 2, 5), s_crhnu_tnuif(4), s_crhnu_nuafxm(12, 3), s_crhnu_nuacnm(12, 3), &
         s_crhnu_cvbn, s_crhnu_cvbo, s_crhnu_cvbp, s_crhnu_cvbpc, s_crhnu_cvbpn, s_crhnu_bpcntc, &
         s_crhnu_cvoc, s_crhnu_cvon, s_crhnu_cvop, s_crhnu_brtam(2), s_crhnu_brpo4(2), &
         s_crhnu_anaer, s_crhnu_bnh4(3), s_crhnu_bpo4(3), s_crhnu_ktam20, s_crhnu_kno220, &
         s_crhnu_tcnit, s_crhnu_kno320, s_crhnu_tcden, s_crhnu_denoxt, s_crhnu_expnvg, &
         s_crhnu_expnvl, s_crhnu_adnhpm(3), s_crhnu_adpopm(3), s_crhnu_no3, s_crhnu_tam, &
         s_crhnu_no2, s_crhnu_po4, s_crhnu_nh4, s_crhnu_nh3, s_crhnu_snh4(3), s_crhnu_spo4(3), &
         s_crhnu_rno3, s_crhnu_rtam, s_crhnu_rno2, s_crhnu_rpo4, s_crhnu_rnh4, s_crhnu_rnh3, &
         s_crhnu_rsnh4(12), s_crhnu_rspo4(12), s_crhnu_nust(4, 5), s_crhnu_nucf1(4, 5), &
         s_crhnu_nucf2(4, 2, 5), s_crhnu_tnucf1(4), s_crhnu_nucf3(4, 2, 5), s_crhnu_nucf4(7, 5), &
         s_crhnu_nucf5(8, 5), s_crhnu_nucf6(1, 5), s_crhnu_nucf7(6, 5), s_crhnu_nucf8(4, 2, 5), &
         s_crhnu_nucf9(mxexit, 4, 5), s_crhnu_nucf10(mxexit, 4, 2, 5), s_crhnu_tnucf2(mxexit, 4), &
         s_crhnu_decco2, s_crhnu_nucf11(3, 5), s_crhnu_nucf12(3, 5), s_crhnu_nuadep(3), s_crhnu_ph
   REAL(KIND=REAL64) :: s_crhnu_vol, s_crhnu_vols
   INTEGER :: s_crhnu_dum1(505), s_crhnu_dum2(207), s_crhnu_dum3(3036), s_crhnu_dum4(14), &
         s_crhnu_dum5(715), s_crhnu_dum6(107), s_crhnu_dum7(605), s_crhnu_dum8(8085), s_crhnu_dum9(&
         1100), &
         s_crhnu_dum10(7), s_crhnu_dum11(266), s_crhnu_dum12, s_crhnu_dum13(181), &
         s_crhnu_dum14(14), s_crhnu_dum15(4), s_crhnu_dum16(8), s_crhnu_dum17(202), s_crhnu_dum18(&
         78), &
         s_crhnu_dum19(24), s_crhnu_dum20(395), s_crhnu_dum21(3721), s_crhnu_dum22(4), &
         s_crhnu_dum23(34), s_crhnu_dum24(26), s_crhnu_dum25(60), s_crhnu_dum26(17), s_crhnu_dum27(&
         1012), &
         s_crhnu_dumrch(32089)
   INTEGER :: s_crhnu_asvec(11), s_crhnu_unit(7), s_crhnu_timfg(6), s_crhnu_datim(5), &
         s_crhnu_ino3fp, s_crhnu_itamfp, s_crhnu_ino2fp, s_crhnu_ipo4fp, s_crhnu_isnhfp(4), &
         s_crhnu_ispofp(4), s_crhnu_nupm1(7)
   REAL :: s_crhnu_depscr(4), s_crhnu_rosed(4), s_crhnu_osed(mxexit, 4), s_crhnu_oxst(2), &
         s_crhnu_readox, s_crhnu_boddox, s_crhnu_bendox, s_crhnu_nitdox, s_crhnu_phydox, &
         s_crhnu_zoodox, s_crhnu_baldox, s_crhnu_totdox, s_crhnu_decbod, s_crhnu_bnrbod, &
         s_crhnu_snkbod, s_crhnu_denbod, s_crhnu_phybod, s_crhnu_zoobod, s_crhnu_balbod, &
         s_crhnu_totbod, s_crhnu_ino3, s_crhnu_itam, s_crhnu_ino2, s_crhnu_ipo4, s_crhnu_isnh4(4), &
         s_crhnu_ispo4(4), s_crhnu_nupm2(5), s_crhnu_nupm3(6), s_crhnu_nupm4(6), s_crhnu_nupm5(2), &
         s_crhnu_nuadpm(6), s_crhnu_dnust(6), s_crhnu_dnust2(6), s_crhnu_rrno3, s_crhnu_rrtam, &
         s_crhnu_rrno2, s_crhnu_rrpo4, s_crhnu_rono3, s_crhnu_rotam, s_crhnu_rono2, s_crhnu_ropo4, &
         s_crhnu_rosnh4(4), s_crhnu_rospo4(4), s_crhnu_dsnh4(4), s_crhnu_dspo4(4), s_crhnu_nitno3, &
         s_crhnu_denno3, s_crhnu_bodno3, s_crhnu_phyno3, s_crhnu_zoono3, s_crhnu_balno3, &
         s_crhnu_totno3, s_crhnu_nittam, s_crhnu_volnh3, s_crhnu_bnrtam, s_crhnu_bodtam, &
         s_crhnu_phytam, s_crhnu_zootam, s_crhnu_baltam, s_crhnu_tottam, s_crhnu_nitno2, &
         s_crhnu_bnrpo4, s_crhnu_bodpo4, s_crhnu_phypo4, s_crhnu_zoopo4, s_crhnu_balpo4, &
         s_crhnu_totpo4, s_crhnu_adnh4(4), s_crhnu_adpo4(4), s_crhnu_ono3(mxexit), s_crhnu_otam(&
         mxexit), &
         s_crhnu_ono2(mxexit), s_crhnu_opo4(mxexit), s_crhnu_osnh4(mxexit, 4), &
         s_crhnu_ospo4(mxexit, 4), s_crhnu_nuaddr(3), s_crhnu_nuadwt(3)

   PUBLIC :: &
         s_crhnu_hydrfg, s_crhnu_sedfg, s_crhnu_nutfg, s_crhnu_plkfg, s_crhnu_phfg, s_crhnu_pflag, s_crhnu_bflag, &
         s_crhnu_uunits, s_crhnu_messu, s_crhnu_msgfl, s_crhnu_rchno, s_crhnu_ndays, s_crhnu_nexits, s_crhnu_dayfg, &
         s_crhnu_mon, s_crhnu_day, s_crhnu_ivl1, s_crhnu_nxtmon, s_crhnu_precfp, s_crhnu_safp, s_crhnu_wdfp, &
         s_crhnu_phvfp, s_crhnu_phflag, s_crhnu_benrfg, s_crhnu_rcdnux, s_crhnu_rcsnux, s_crhnu_tnuifx, &
         s_crhnu_nuaffp, s_crhnu_nuacfp, s_crhnu_nuadfg, s_crhnu_tamfg, s_crhnu_no2fg, s_crhnu_po4fg, &
         s_crhnu_amvfg, s_crhnu_denfg, s_crhnu_adnhfg, s_crhnu_adpofg, s_crhnu_nuecnt, s_crhnu_nuwcnt, &
         s_crhnu_dnustx, s_crhnu_snh4x, s_crhnu_spo4x, s_crhnu_dnus2x, s_crhnu_rsnh4x, s_crhnu_rspo4x, &
         s_crhnu_nustx, s_crhnu_nucf1x, s_crhnu_nucf2x, s_crhnu_tnuc1x, s_crhnu_nucf3x, s_crhnu_nucf4x, &
         s_crhnu_nucf5x, s_crhnu_nucf6x, s_crhnu_nucf7x, s_crhnu_nucf8x, s_crhnu_nucf9x, s_crhnu_nuc10x, &
         s_crhnu_tnuc2x, s_crhnu_nuaddx, s_crhnu_nuadwx, s_crhnu_nuadpx, s_crhnu_delt60, s_crhnu_delts, &
         s_crhnu_prec, s_crhnu_stcor, s_crhnu_sarea, s_crhnu_srovol, s_crhnu_erovol, s_crhnu_sovol, s_crhnu_eovol, &
         s_crhnu_wind, s_crhnu_tw, s_crhnu_rsed, s_crhnu_phval, s_crhnu_phvalm, s_crhnu_scrfac, s_crhnu_depcor, &
         s_crhnu_avdepe, s_crhnu_dox, s_crhnu_korea, s_crhnu_bodox, s_crhnu_nuif1, s_crhnu_nuif2, s_crhnu_tnuif, &
         s_crhnu_nuafxm, s_crhnu_nuacnm, s_crhnu_cvbn, s_crhnu_cvbo, s_crhnu_cvbp, s_crhnu_cvbpc, s_crhnu_cvbpn, &
         s_crhnu_bpcntc, s_crhnu_cvoc, s_crhnu_cvon, s_crhnu_cvop, s_crhnu_brtam, s_crhnu_brpo4, s_crhnu_anaer, &
         s_crhnu_bnh4, s_crhnu_bpo4, s_crhnu_ktam20, s_crhnu_kno220, s_crhnu_tcnit, s_crhnu_kno320, s_crhnu_tcden, &
         s_crhnu_denoxt, s_crhnu_expnvg, s_crhnu_expnvl, s_crhnu_adnhpm, s_crhnu_adpopm, s_crhnu_no3, s_crhnu_tam, &
         s_crhnu_no2, s_crhnu_po4, s_crhnu_nh4, s_crhnu_nh3, s_crhnu_snh4, s_crhnu_spo4, s_crhnu_rsnh4, &
         s_crhnu_rspo4, s_crhnu_nust, s_crhnu_nucf1, s_crhnu_nucf2, s_crhnu_tnucf1, s_crhnu_nucf3, s_crhnu_nucf4, &
         s_crhnu_nucf5, s_crhnu_nucf6, s_crhnu_nucf7, s_crhnu_nucf8, s_crhnu_nucf9, s_crhnu_nucf10, s_crhnu_tnucf2, &
         s_crhnu_decco2, s_crhnu_nucf11, s_crhnu_nucf12, s_crhnu_nuadep, s_crhnu_ph, s_crhnu_vol, s_crhnu_vols, &
         s_crhnu_datim, s_crhnu_ino3fp, s_crhnu_itamfp, s_crhnu_ino2fp, s_crhnu_ipo4fp, s_crhnu_isnhfp, &
         s_crhnu_ispofp, s_crhnu_nupm1, s_crhnu_depscr, s_crhnu_rosed, s_crhnu_osed, s_crhnu_readox, &
         s_crhnu_boddox, s_crhnu_bendox, s_crhnu_nitdox, s_crhnu_totdox, s_crhnu_decbod, s_crhnu_bnrbod, &
         s_crhnu_snkbod, s_crhnu_denbod, s_crhnu_totbod, s_crhnu_ino3, s_crhnu_itam, s_crhnu_ino2, s_crhnu_ipo4, &
         s_crhnu_isnh4, s_crhnu_ispo4, s_crhnu_nupm2, s_crhnu_nupm3, s_crhnu_nupm4, s_crhnu_nupm5, s_crhnu_nuadpm, &
         s_crhnu_dnust, s_crhnu_dnust2, s_crhnu_rono3, s_crhnu_rotam, s_crhnu_rono2, s_crhnu_ropo4, s_crhnu_rosnh4, &
         s_crhnu_rospo4, s_crhnu_dsnh4, s_crhnu_dspo4, s_crhnu_nitno3, s_crhnu_denno3, s_crhnu_bodno3, &
         s_crhnu_totno3, s_crhnu_nittam, s_crhnu_volnh3, s_crhnu_bnrtam, s_crhnu_bodtam, s_crhnu_tottam, &
         s_crhnu_nitno2, s_crhnu_bnrpo4, s_crhnu_bodpo4, s_crhnu_totpo4, s_crhnu_adnh4, s_crhnu_adpo4, &
         s_crhnu_ono3, s_crhnu_otam, s_crhnu_ono2, s_crhnu_opo4, s_crhnu_osnh4, s_crhnu_ospo4, s_crhnu_nuaddr, &
         s_crhnu_nuadwt

   EQUIVALENCE &
         (s_crhnu_hydrfg, hspf_scratch_storage(1)), (s_crhnu_adfg, hspf_scratch_storage(2)), &
         (s_crhnu_consfg, hspf_scratch_storage(3)), (s_crhnu_htfg, hspf_scratch_storage(4)), &
         (s_crhnu_sedfg, hspf_scratch_storage(5)), (s_crhnu_gqfg, hspf_scratch_storage(6)), &
         (s_crhnu_oxfg, hspf_scratch_storage(7)), (s_crhnu_nutfg, hspf_scratch_storage(8)), &
         (s_crhnu_plkfg, hspf_scratch_storage(9)), (s_crhnu_phfg, hspf_scratch_storage(10)), &
         (s_crhnu_acidfg, hspf_scratch_storage(11)), (s_crhnu_dumz, hspf_scratch_storage(12)), &
         (s_crhnu_pflag, hspf_scratch_storage(14)), (s_crhnu_bflag, hspf_scratch_storage(25)), &
         (s_crhnu_dumy, hspf_scratch_storage(36)), (s_crhnu_pivl, hspf_scratch_storage(37)), &
         (s_crhnu_bivl, hspf_scratch_storage(38)), (s_crhnu_pyrend, hspf_scratch_storage(39)), &
         (s_crhnu_byrend, hspf_scratch_storage(40)), (s_crhnu_rchpfg, hspf_scratch_storage(41)), &
         (s_crhnu_rchbfg, hspf_scratch_storage(42)), (s_crhnu_uunits, hspf_scratch_storage(43)), &
         (s_crhnu_iunits, hspf_scratch_storage(44)), (s_crhnu_ounits, hspf_scratch_storage(45)), &
         (s_crhnu_punit, hspf_scratch_storage(46)), (s_crhnu_bunit, hspf_scratch_storage(48)), &
         (s_crhnu_messu, hspf_scratch_storage(50)), (s_crhnu_msgfl, hspf_scratch_storage(51)), &
         (s_crhnu_rchno, hspf_scratch_storage(52)), (s_crhnu_rchid, hspf_scratch_storage(53)), &
         (s_crhnu_delt, hspf_scratch_storage(58)), (s_crhnu_delt60, hspf_scratch_storage(59)), &
         (s_crhnu_delts, hspf_scratch_storage(60)), (s_crhnu_nday, hspf_scratch_storage(61)), &
         (s_crhnu_ndays, hspf_scratch_storage(73)), (s_crhnu_lkfg, hspf_scratch_storage(74)), &
         (s_crhnu_nexits, hspf_scratch_storage(75)), (s_crhnu_hrfg, hspf_scratch_storage(76)), &
         (s_crhnu_dayfg, hspf_scratch_storage(77)), (s_crhnu_stfg, hspf_scratch_storage(78)), &
         (s_crhnu_edayfg, hspf_scratch_storage(79)), (s_crhnu_emonfg, hspf_scratch_storage(80)), &
         (s_crhnu_epyrfg, hspf_scratch_storage(81)), (s_crhnu_ebyrfg, hspf_scratch_storage(82)), &
         (s_crhnu_yr, hspf_scratch_storage(83)), (s_crhnu_mon, hspf_scratch_storage(84)), &
         (s_crhnu_day, hspf_scratch_storage(85)), (s_crhnu_hr, hspf_scratch_storage(86)), &
         (s_crhnu_min, hspf_scratch_storage(87)), (s_crhnu_ivl, hspf_scratch_storage(88)), &
         (s_crhnu_ivl1, hspf_scratch_storage(89)), (s_crhnu_pivlno, hspf_scratch_storage(90)), &
         (s_crhnu_bivlno, hspf_scratch_storage(91)), (s_crhnu_nxtmon, hspf_scratch_storage(92)), &
         (s_crhnu_spafp, hspf_scratch_storage(93)), (s_crhnu_spaknd, hspf_scratch_storage(94)), &
         (s_crhnu_spivl, hspf_scratch_storage(95)), (s_crhnu_spopno, hspf_scratch_storage(96)), &
         (s_crhnu_spout, hspf_scratch_storage(97)), (s_crhnu_spnund, hspf_scratch_storage(98)), &
         (s_crhnu_dumgen, hspf_scratch_storage(99)), (s_crhnu_dum1, hspf_scratch_storage(112)), &
         (s_crhnu_prec, hspf_scratch_storage(617)), (s_crhnu_dum2, hspf_scratch_storage(618)), &
         (s_crhnu_precfp, hspf_scratch_storage(825)), (s_crhnu_dum3, hspf_scratch_storage(826)), &
         (s_crhnu_stcor, hspf_scratch_storage(3862)), (s_crhnu_dum4, hspf_scratch_storage(3863)), &
         (s_crhnu_vol, hspf_scratch_storage(3877)), (s_crhnu_vols, hspf_scratch_storage(3879)), &
         (s_crhnu_dum5, hspf_scratch_storage(3881)), (s_crhnu_sarea, hspf_scratch_storage(4596)), &
         (s_crhnu_dum6, hspf_scratch_storage(4597)), (s_crhnu_volfp, hspf_scratch_storage(4704)), &
         (s_crhnu_dum7, hspf_scratch_storage(4705)), (s_crhnu_safp, hspf_scratch_storage(5310)), &
         (s_crhnu_dum8, hspf_scratch_storage(5311)), (s_crhnu_srovol, hspf_scratch_storage(13396)), &
         (s_crhnu_erovol, hspf_scratch_storage(13397)), (s_crhnu_sovol, hspf_scratch_storage(13398)&
         ), &
         (s_crhnu_eovol, hspf_scratch_storage(13403)), (s_crhnu_dum9, hspf_scratch_storage(13408)), &
         (s_crhnu_wind, hspf_scratch_storage(14508)), (s_crhnu_dum10, hspf_scratch_storage(14509)), &
         (s_crhnu_wdfp, hspf_scratch_storage(14516)), (s_crhnu_dum11, hspf_scratch_storage(14517)), &
         (s_crhnu_tw, hspf_scratch_storage(14783)), (s_crhnu_dum12, hspf_scratch_storage(14784)), &
         (s_crhnu_twfp, hspf_scratch_storage(14785)), (s_crhnu_dum13, hspf_scratch_storage(14786)), &
         (s_crhnu_rsed, hspf_scratch_storage(14967)), (s_crhnu_ssed, hspf_scratch_storage(14977)), &
         (s_crhnu_dum14, hspf_scratch_storage(14981)), (s_crhnu_ssedfp, hspf_scratch_storage(14995)&
         ), &
         (s_crhnu_dum15, hspf_scratch_storage(14999)), (s_crhnu_sdcf1, hspf_scratch_storage(15003))&
         , &
         (s_crhnu_sdcf2, hspf_scratch_storage(15023)), (s_crhnu_dum16, hspf_scratch_storage(15043))&
         , &
         (s_crhnu_sdcf3, hspf_scratch_storage(15051)), (s_crhnu_dum17, hspf_scratch_storage(15151))&
         , &
         (s_crhnu_phval, hspf_scratch_storage(15353)), (s_crhnu_dum18, hspf_scratch_storage(15354))&
         , &
         (s_crhnu_phvfp, hspf_scratch_storage(15432)), (s_crhnu_dum19, hspf_scratch_storage(15433))&
         , &
         (s_crhnu_phflag, hspf_scratch_storage(15457)), (s_crhnu_dum20, hspf_scratch_storage(15458)&
         ), &
         (s_crhnu_phvalm, hspf_scratch_storage(15853)), (s_crhnu_dum21, hspf_scratch_storage(15865)&
         ), &
         (s_crhnu_benrfg, hspf_scratch_storage(19586)), (s_crhnu_dum22, hspf_scratch_storage(19587)&
         ), &
         (s_crhnu_scrfac, hspf_scratch_storage(19591)), &
         (s_crhnu_depcor, hspf_scratch_storage(19592)), &
         (s_crhnu_avdepe, hspf_scratch_storage(19593)), (s_crhnu_dum23, hspf_scratch_storage(19594)&
         ), &
         (s_crhnu_dox, hspf_scratch_storage(19628)), (s_crhnu_bod, hspf_scratch_storage(19629)), &
         (s_crhnu_dum24, hspf_scratch_storage(19630)), (s_crhnu_korea, hspf_scratch_storage(19656))&
         , &
         (s_crhnu_bodox, hspf_scratch_storage(19657)), (s_crhnu_dum25, hspf_scratch_storage(19658))&
         , &
         (s_crhnu_oxcf3, hspf_scratch_storage(19718)), (s_crhnu_oxcf4, hspf_scratch_storage(19763))&
         , &
         (s_crhnu_dum26, hspf_scratch_storage(19803)), (s_crhnu_nuif1, hspf_scratch_storage(19820))&
         , &
         (s_crhnu_nuif2, hspf_scratch_storage(19840)), (s_crhnu_tnuif, hspf_scratch_storage(19880))&
         , &
         (s_crhnu_nuif1x, hspf_scratch_storage(19884)), &
         (s_crhnu_rcdnux, hspf_scratch_storage(19888)), &
         (s_crhnu_nuif2x, hspf_scratch_storage(19892)), &
         (s_crhnu_rcsnux, hspf_scratch_storage(19898)), &
         (s_crhnu_tnuifx, hspf_scratch_storage(19906)), &
         (s_crhnu_nuaffp, hspf_scratch_storage(19910)), &
         (s_crhnu_nuacfp, hspf_scratch_storage(19913)), &
         (s_crhnu_nuadfg, hspf_scratch_storage(19916)), &
         (s_crhnu_tamfg, hspf_scratch_storage(19922)), (s_crhnu_no2fg, hspf_scratch_storage(19923))&
         , &
         (s_crhnu_po4fg, hspf_scratch_storage(19924)), (s_crhnu_amvfg, hspf_scratch_storage(19925))&
         , &
         (s_crhnu_denfg, hspf_scratch_storage(19926)), (s_crhnu_adnhfg, hspf_scratch_storage(19927)&
         ), &
         (s_crhnu_adpofg, hspf_scratch_storage(19928)), &
         (s_crhnu_nuafxm, hspf_scratch_storage(19929)), &
         (s_crhnu_nuacnm, hspf_scratch_storage(19965)), (s_crhnu_cvbn, hspf_scratch_storage(20001))&
         , &
         (s_crhnu_cvbo, hspf_scratch_storage(20002)), (s_crhnu_cvbp, hspf_scratch_storage(20003)), &
         (s_crhnu_cvbpc, hspf_scratch_storage(20004)), (s_crhnu_cvbpn, hspf_scratch_storage(20005))&
         , &
         (s_crhnu_bpcntc, hspf_scratch_storage(20006)), (s_crhnu_cvoc, hspf_scratch_storage(20007))&
         , &
         (s_crhnu_cvon, hspf_scratch_storage(20008)), (s_crhnu_cvop, hspf_scratch_storage(20009)), &
         (s_crhnu_brtam, hspf_scratch_storage(20010)), (s_crhnu_brpo4, hspf_scratch_storage(20012))&
         , &
         (s_crhnu_anaer, hspf_scratch_storage(20014)), (s_crhnu_bnh4, hspf_scratch_storage(20015)), &
         (s_crhnu_bpo4, hspf_scratch_storage(20018)), (s_crhnu_ktam20, hspf_scratch_storage(20021))&
         , &
         (s_crhnu_kno220, hspf_scratch_storage(20022)), (s_crhnu_tcnit, hspf_scratch_storage(20023)&
         ), &
         (s_crhnu_kno320, hspf_scratch_storage(20024)), (s_crhnu_tcden, hspf_scratch_storage(20025)&
         ), &
         (s_crhnu_denoxt, hspf_scratch_storage(20026)), &
         (s_crhnu_expnvg, hspf_scratch_storage(20027)), &
         (s_crhnu_expnvl, hspf_scratch_storage(20028)), &
         (s_crhnu_adnhpm, hspf_scratch_storage(20029)), &
         (s_crhnu_adpopm, hspf_scratch_storage(20032)), &
         (s_crhnu_nuecnt, hspf_scratch_storage(20035)), &
         (s_crhnu_nuwcnt, hspf_scratch_storage(20039)), (s_crhnu_no3, hspf_scratch_storage(20040)), &
         (s_crhnu_tam, hspf_scratch_storage(20041)), (s_crhnu_no2, hspf_scratch_storage(20042)), &
         (s_crhnu_po4, hspf_scratch_storage(20043)), (s_crhnu_nh4, hspf_scratch_storage(20044)), &
         (s_crhnu_nh3, hspf_scratch_storage(20045)), (s_crhnu_snh4, hspf_scratch_storage(20046)), &
         (s_crhnu_spo4, hspf_scratch_storage(20049)), (s_crhnu_rno3, hspf_scratch_storage(20052)), &
         (s_crhnu_rtam, hspf_scratch_storage(20053)), (s_crhnu_rno2, hspf_scratch_storage(20054)), &
         (s_crhnu_rpo4, hspf_scratch_storage(20055)), (s_crhnu_rnh4, hspf_scratch_storage(20056)), &
         (s_crhnu_rnh3, hspf_scratch_storage(20057)), (s_crhnu_rsnh4, hspf_scratch_storage(20058)), &
         (s_crhnu_rspo4, hspf_scratch_storage(20070)), (s_crhnu_nust, hspf_scratch_storage(20082)), &
         (s_crhnu_dnustx, hspf_scratch_storage(20102)), (s_crhnu_snh4x, hspf_scratch_storage(20108)&
         ), &
         (s_crhnu_spo4x, hspf_scratch_storage(20111)), (s_crhnu_dnus2x, hspf_scratch_storage(20114)&
         ), &
         (s_crhnu_rsnh4x, hspf_scratch_storage(20120)), &
         (s_crhnu_rspo4x, hspf_scratch_storage(20132)), &
         (s_crhnu_nustx, hspf_scratch_storage(20144)), (s_crhnu_nucf1, hspf_scratch_storage(20148))&
         , &
         (s_crhnu_nucf2, hspf_scratch_storage(20168)), (s_crhnu_tnucf1, hspf_scratch_storage(20208)&
         ), &
         (s_crhnu_nucf3, hspf_scratch_storage(20212)), (s_crhnu_nucf4, hspf_scratch_storage(20252))&
         , &
         (s_crhnu_nucf5, hspf_scratch_storage(20287)), (s_crhnu_nucf6, hspf_scratch_storage(20327))&
         , &
         (s_crhnu_nucf7, hspf_scratch_storage(20332)), (s_crhnu_nucf8, hspf_scratch_storage(20362))&
         , &
         (s_crhnu_nucf9, hspf_scratch_storage(20402)), (s_crhnu_nucf10, hspf_scratch_storage(20502)&
         ), &
         (s_crhnu_tnucf2, hspf_scratch_storage(20702)), &
         (s_crhnu_decco2, hspf_scratch_storage(20722)), &
         (s_crhnu_nucf11, hspf_scratch_storage(20723)), &
         (s_crhnu_nucf12, hspf_scratch_storage(20738)), &
         (s_crhnu_nuadep, hspf_scratch_storage(20753)), &
         (s_crhnu_nucf1x, hspf_scratch_storage(20756)), &
         (s_crhnu_nucf2x, hspf_scratch_storage(20760)), &
         (s_crhnu_tnuc1x, hspf_scratch_storage(20768)), &
         (s_crhnu_nucf3x, hspf_scratch_storage(20772)), &
         (s_crhnu_nucf4x, hspf_scratch_storage(20780)), &
         (s_crhnu_nucf5x, hspf_scratch_storage(20787)), &
         (s_crhnu_nucf6x, hspf_scratch_storage(20795)), &
         (s_crhnu_nucf7x, hspf_scratch_storage(20796)), &
         (s_crhnu_nucf8x, hspf_scratch_storage(20802)), &
         (s_crhnu_nucf9x, hspf_scratch_storage(20810)), &
         (s_crhnu_nuc10x, hspf_scratch_storage(20830)), &
         (s_crhnu_tnuc2x, hspf_scratch_storage(20870)), &
         (s_crhnu_nuaddx, hspf_scratch_storage(20890)), &
         (s_crhnu_nuadwx, hspf_scratch_storage(20893)), &
         (s_crhnu_nuadpx, hspf_scratch_storage(20896)), &
         (s_crhnu_dum27, hspf_scratch_storage(20899)), &
         (s_crhnu_ph, hspf_scratch_storage(21911)), &
         (s_crhnu_dumrch, hspf_scratch_storage(21912))
   EQUIVALENCE(s_crhnu_asvec, s_crhnu_hydrfg), (s_crhnu_unit, s_crhnu_uunits), (s_crhnu_timfg, &
         s_crhnu_hrfg), (s_crhnu_datim, s_crhnu_yr), (s_crhnu_depscr, s_crhnu_sdcf1(1, 1)), (&
         s_crhnu_rosed, &
         s_crhnu_sdcf2(1, 1)), (s_crhnu_osed, s_crhnu_sdcf3(1, 1, 1)), (s_crhnu_oxst, s_crhnu_dox), &
         (&
         s_crhnu_readox, s_crhnu_oxcf3(1, 1)), (s_crhnu_boddox, s_crhnu_oxcf3(2, 1)), (&
         s_crhnu_bendox, &
         s_crhnu_oxcf3(3, 1)), (s_crhnu_nitdox, s_crhnu_oxcf3(4, 1)), (s_crhnu_phydox, &
         s_crhnu_oxcf3(5, 1)), &
         (s_crhnu_zoodox, s_crhnu_oxcf3(6, 1)), (s_crhnu_baldox, s_crhnu_oxcf3(7, 1)), (&
         s_crhnu_totdox, &
         s_crhnu_oxcf3(8, 1)), (s_crhnu_decbod, s_crhnu_oxcf4(1, 1)), (s_crhnu_bnrbod, &
         s_crhnu_oxcf4(2, 1)), &
         (s_crhnu_snkbod, s_crhnu_oxcf4(3, 1)), (s_crhnu_denbod, s_crhnu_oxcf4(4, 1)), (&
         s_crhnu_phybod, &
         s_crhnu_oxcf4(5, 1)), (s_crhnu_zoobod, s_crhnu_oxcf4(6, 1))
   EQUIVALENCE(s_crhnu_balbod, s_crhnu_oxcf4(7, 1)), (s_crhnu_totbod, s_crhnu_oxcf4(8, 1)), (&
         s_crhnu_ino3, &
         s_crhnu_nuif1(1, 1)), (s_crhnu_itam, s_crhnu_nuif1(2, 1)), (s_crhnu_ino2, &
         s_crhnu_nuif1(3, 1)), (s_crhnu_ipo4, s_crhnu_nuif1(4, 1)), &
         (s_crhnu_isnh4, s_crhnu_nuif2(1, 1, 1)), &
         (s_crhnu_ispo4, s_crhnu_nuif2(1, 2, 1)), (s_crhnu_ino3fp, s_crhnu_nuif1x(1)), (&
         s_crhnu_itamfp, &
         s_crhnu_nuif1x(2)), (s_crhnu_ino2fp, s_crhnu_nuif1x(3)), (s_crhnu_ipo4fp, &
         s_crhnu_nuif1x(4)), (s_crhnu_isnhfp, s_crhnu_nuif2x(1, 1)), (s_crhnu_ispofp, &
         s_crhnu_nuif2x(1, 2)), (s_crhnu_nupm1, s_crhnu_tamfg), (s_crhnu_nupm2, s_crhnu_brtam(1)), &
         (s_crhnu_nupm3, s_crhnu_bnh4(1)), (s_crhnu_nupm4, s_crhnu_ktam20), (s_crhnu_nupm5, &
         s_crhnu_expnvg), (s_crhnu_nuadpm, s_crhnu_adnhpm(1)), (s_crhnu_dnust, s_crhnu_no3), (&
         s_crhnu_dnust2, &
         s_crhnu_rno3), (s_crhnu_rrno3, s_crhnu_nust(1, 1))
   EQUIVALENCE(s_crhnu_rrtam, s_crhnu_nust(2, 1)), (s_crhnu_rrno2, s_crhnu_nust(3, 1)), (&
         s_crhnu_rrpo4, &
         s_crhnu_nust(4, 1)), (s_crhnu_rono3, s_crhnu_nucf1(1, 1)), (s_crhnu_rotam, &
         s_crhnu_nucf1(2, 1)), (s_crhnu_rono2, s_crhnu_nucf1(3, 1)), (s_crhnu_ropo4, s_crhnu_nucf1(&
         4, 1)), (&
         s_crhnu_rosnh4, s_crhnu_nucf2(1, 1, 1)), (s_crhnu_rospo4, s_crhnu_nucf2(1, 2, 1)), (&
         s_crhnu_dsnh4, &
         s_crhnu_nucf3(1, 1, 1)), (s_crhnu_dspo4, s_crhnu_nucf3(1, 2, 1)), (s_crhnu_nitno3, &
         s_crhnu_nucf4(1, &
         1)), (s_crhnu_denno3, s_crhnu_nucf4(2, 1)), (s_crhnu_bodno3, s_crhnu_nucf4(3, 1)), (&
         s_crhnu_phyno3, &
         s_crhnu_nucf4(4, 1)), (s_crhnu_zoono3, s_crhnu_nucf4(5, 1)), (s_crhnu_balno3, &
         s_crhnu_nucf4(6, 1)), &
         (s_crhnu_totno3, s_crhnu_nucf4(7, 1)), (s_crhnu_nittam, s_crhnu_nucf5(1, 1)), (&
         s_crhnu_volnh3, &
         s_crhnu_nucf5(2, 1))
   EQUIVALENCE(s_crhnu_bnrtam, s_crhnu_nucf5(3, 1)), (s_crhnu_bodtam, s_crhnu_nucf5(4, 1)), (&
         s_crhnu_phytam, &
         s_crhnu_nucf5(5, 1)), (s_crhnu_zootam, s_crhnu_nucf5(6, 1)), (s_crhnu_baltam, &
         s_crhnu_nucf5(7, 1)), &
         (s_crhnu_tottam, s_crhnu_nucf5(8, 1)), (s_crhnu_nitno2, s_crhnu_nucf6(1, 1)), (&
         s_crhnu_bnrpo4, &
         s_crhnu_nucf7(1, 1)), (s_crhnu_bodpo4, s_crhnu_nucf7(2, 1)), (s_crhnu_phypo4, &
         s_crhnu_nucf7(3, 1)), &
         (s_crhnu_zoopo4, s_crhnu_nucf7(4, 1)), (s_crhnu_balpo4, s_crhnu_nucf7(5, 1)), (&
         s_crhnu_totpo4, &
         s_crhnu_nucf7(6, 1)), (s_crhnu_adnh4, s_crhnu_nucf8(1, 1, 1)), (s_crhnu_adpo4, &
         s_crhnu_nucf8(1, 2, 1)), (s_crhnu_ono3, s_crhnu_nucf9(1, 1, 1)), (s_crhnu_otam, &
         s_crhnu_nucf9(1, 2, 1)), (s_crhnu_ono2, s_crhnu_nucf9(1, 3, 1)), (s_crhnu_opo4, &
         s_crhnu_nucf9(1, 4, 1)), (s_crhnu_osnh4, s_crhnu_nucf10(1, 1, 1, 1))
   EQUIVALENCE(s_crhnu_ospo4, s_crhnu_nucf10(1, 1, 2, 1)), (s_crhnu_nuaddr, s_crhnu_nucf11(1, 1)), &
         (s_crhnu_nuadwt, s_crhnu_nucf12(1, 1))

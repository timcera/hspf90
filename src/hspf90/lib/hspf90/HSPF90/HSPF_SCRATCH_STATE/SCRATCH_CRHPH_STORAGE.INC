   ! CRHPH.INC
   INTEGER :: s_crhph_mxcons
   PARAMETER(s_crhph_mxcons=10)
   INTEGER :: s_crhph_hydrfg, s_crhph_adfg, s_crhph_consfg, s_crhph_htfg, s_crhph_sedfg, &
         s_crhph_gqfg, s_crhph_oxfg, s_crhph_nutfg, s_crhph_plkfg, s_crhph_phfg, s_crhph_acidfg, &
         s_crhph_dumz(2), s_crhph_pflag(11), s_crhph_bflag(11), s_crhph_dumy(1), s_crhph_pivl, &
         s_crhph_bivl, s_crhph_pyrend, s_crhph_byrend, s_crhph_rchpfg, s_crhph_rchbfg, &
         s_crhph_uunits, s_crhph_iunits, s_crhph_ounits, s_crhph_punit(2), s_crhph_bunit(2), &
         s_crhph_messu, s_crhph_msgfl, s_crhph_rchno, s_crhph_rchid(5), s_crhph_nday(12), &
         s_crhph_ndays, s_crhph_lkfg, s_crhph_nexits, s_crhph_hrfg, s_crhph_dayfg, s_crhph_stfg, &
         s_crhph_edayfg, s_crhph_emonfg, s_crhph_epyrfg, s_crhph_ebyrfg, s_crhph_yr, s_crhph_mon, &
         s_crhph_day, s_crhph_hr, s_crhph_min, s_crhph_ivl, s_crhph_ivl1, s_crhph_pivlno, &
         s_crhph_bivlno, s_crhph_nxtmon, s_crhph_spafp, s_crhph_spaknd, s_crhph_spivl, &
         s_crhph_spopno, s_crhph_spout, s_crhph_spnund, s_crhph_dumgen(13), s_crhph_volfp, &
         s_crhph_ncons, s_crhph_cnfp(s_crhph_mxcons), s_crhph_twfp, s_crhph_benrfg, s_crhph_dofp, &
         s_crhph_decfg, s_crhph_phifx(2), s_crhph_rcphfp(2), s_crhph_phcnt, s_crhph_alkcon, &
         s_crhph_phecnt(2), s_crhph_phstx(3), s_crhph_satcfp, s_crhph_phcf1x(2), s_crhph_phcf2x(&
         mxexit, 2), &
         s_crhph_phcf3x(7)
   REAL :: s_crhph_delt, s_crhph_delt60, s_crhph_delts, s_crhph_srovol, s_crhph_erovol, &
         s_crhph_sovol(mxexit), s_crhph_eovol(mxexit), s_crhph_cfpres, s_crhph_tw, s_crhph_scrfac, &
         s_crhph_depcor, s_crhph_avdepe, s_crhph_dox, s_crhph_korea, s_crhph_anaer, s_crhph_decco2, &
         s_crhph_pyco2, s_crhph_zoco2, s_crhph_baco2, s_crhph_phif(2, 5), s_crhph_cfcinv, &
         s_crhph_brco2(2), s_crhph_tic, s_crhph_co2, s_crhph_ph, s_crhph_satco2, &
         s_crhph_phcf1(2, 5), &
         s_crhph_phcf2(mxexit, 2, 5), s_crhph_phcf3(7, 5)
   REAL(KIND=REAL64) :: s_crhph_vol, s_crhph_vols, s_crhph_con(s_crhph_mxcons)
   INTEGER :: s_crhph_dum1(3765), s_crhph_dum2(823), s_crhph_dum3(8691), s_crhph_dum4(90), &
         s_crhph_dum5(370), s_crhph_dum6(100), s_crhph_dum7(553), s_crhph_dum8(230), s_crhph_dum9, &
         s_crhph_dum10(4800), s_crhph_dum11(4), s_crhph_dum12(34), s_crhph_dum13(12), s_crhph_dum14&
         (14), &
         s_crhph_dum15(357), s_crhph_dum16(707), s_crhph_dum17(258), s_crhph_dum18(796), &
         s_crhph_dum19(107), s_crhph_dumrch(31970)
   INTEGER :: s_crhph_asvec(11), s_crhph_unit(7), s_crhph_timfg(6), s_crhph_datim(5), &
         s_crhph_oxstx(2), s_crhph_iicfp, s_crhph_icdfp, s_crhph_phpm1(2), s_crhph_icfp, &
         s_crhph_cdfp, s_crhph_phfp, s_crhph_roicfp, s_crhph_rocdfp, s_crhph_oicfp(mxexit), &
         s_crhph_ocdfp(mxexit)
   REAL :: s_crhph_oxst(2), s_crhph_itic, s_crhph_ico2, s_crhph_phpm2(3), s_crhph_phst(3), &
         s_crhph_rotic, s_crhph_roco2, s_crhph_otic(mxexit), s_crhph_oco2(mxexit), s_crhph_bodco2, &
         s_crhph_phyco2, s_crhph_zooco2, s_crhph_balco2, s_crhph_benco2, s_crhph_invco2, &
         s_crhph_totco2

   PUBLIC :: &
         s_crhph_consfg, s_crhph_pflag, s_crhph_bflag, s_crhph_uunits, s_crhph_messu, s_crhph_msgfl, s_crhph_rchno, &
         s_crhph_nexits, s_crhph_ivl1, s_crhph_ncons, s_crhph_cnfp, s_crhph_benrfg, s_crhph_rcphfp, s_crhph_phcnt, &
         s_crhph_alkcon, s_crhph_phecnt, s_crhph_phstx, s_crhph_satcfp, s_crhph_phcf1x, s_crhph_phcf2x, &
         s_crhph_phcf3x, s_crhph_delt60, s_crhph_srovol, s_crhph_erovol, s_crhph_sovol, s_crhph_eovol, &
         s_crhph_cfpres, s_crhph_tw, s_crhph_scrfac, s_crhph_depcor, s_crhph_avdepe, s_crhph_dox, s_crhph_korea, &
         s_crhph_anaer, s_crhph_decco2, s_crhph_pyco2, s_crhph_zoco2, s_crhph_baco2, s_crhph_phif, s_crhph_cfcinv, &
         s_crhph_brco2, s_crhph_tic, s_crhph_co2, s_crhph_ph, s_crhph_satco2, s_crhph_phcf1, s_crhph_phcf2, &
         s_crhph_phcf3, s_crhph_vol, s_crhph_vols, s_crhph_con, s_crhph_datim, s_crhph_iicfp, s_crhph_icdfp, &
         s_crhph_phpm1, s_crhph_itic, s_crhph_ico2, s_crhph_phpm2, s_crhph_phst, s_crhph_rotic, s_crhph_roco2, &
         s_crhph_otic, s_crhph_oco2, s_crhph_bodco2, s_crhph_phyco2, s_crhph_zooco2, s_crhph_balco2, &
         s_crhph_benco2, s_crhph_invco2, s_crhph_totco2

   EQUIVALENCE &
         (s_crhph_hydrfg, hspf_scratch_storage(1)), (s_crhph_adfg, hspf_scratch_storage(2)), &
         (s_crhph_consfg, hspf_scratch_storage(3)), (s_crhph_htfg, hspf_scratch_storage(4)), &
         (s_crhph_sedfg, hspf_scratch_storage(5)), (s_crhph_gqfg, hspf_scratch_storage(6)), &
         (s_crhph_oxfg, hspf_scratch_storage(7)), (s_crhph_nutfg, hspf_scratch_storage(8)), &
         (s_crhph_plkfg, hspf_scratch_storage(9)), (s_crhph_phfg, hspf_scratch_storage(10)), &
         (s_crhph_acidfg, hspf_scratch_storage(11)), (s_crhph_dumz, hspf_scratch_storage(12)), &
         (s_crhph_pflag, hspf_scratch_storage(14)), (s_crhph_bflag, hspf_scratch_storage(25)), &
         (s_crhph_dumy, hspf_scratch_storage(36)), (s_crhph_pivl, hspf_scratch_storage(37)), &
         (s_crhph_bivl, hspf_scratch_storage(38)), (s_crhph_pyrend, hspf_scratch_storage(39)), &
         (s_crhph_byrend, hspf_scratch_storage(40)), (s_crhph_rchpfg, hspf_scratch_storage(41)), &
         (s_crhph_rchbfg, hspf_scratch_storage(42)), (s_crhph_uunits, hspf_scratch_storage(43)), &
         (s_crhph_iunits, hspf_scratch_storage(44)), (s_crhph_ounits, hspf_scratch_storage(45)), &
         (s_crhph_punit, hspf_scratch_storage(46)), (s_crhph_bunit, hspf_scratch_storage(48)), &
         (s_crhph_messu, hspf_scratch_storage(50)), (s_crhph_msgfl, hspf_scratch_storage(51)), &
         (s_crhph_rchno, hspf_scratch_storage(52)), (s_crhph_rchid, hspf_scratch_storage(53)), &
         (s_crhph_delt, hspf_scratch_storage(58)), (s_crhph_delt60, hspf_scratch_storage(59)), &
         (s_crhph_delts, hspf_scratch_storage(60)), (s_crhph_nday, hspf_scratch_storage(61)), &
         (s_crhph_ndays, hspf_scratch_storage(73)), (s_crhph_lkfg, hspf_scratch_storage(74)), &
         (s_crhph_nexits, hspf_scratch_storage(75)), (s_crhph_hrfg, hspf_scratch_storage(76)), &
         (s_crhph_dayfg, hspf_scratch_storage(77)), (s_crhph_stfg, hspf_scratch_storage(78)), &
         (s_crhph_edayfg, hspf_scratch_storage(79)), (s_crhph_emonfg, hspf_scratch_storage(80)), &
         (s_crhph_epyrfg, hspf_scratch_storage(81)), (s_crhph_ebyrfg, hspf_scratch_storage(82)), &
         (s_crhph_yr, hspf_scratch_storage(83)), (s_crhph_mon, hspf_scratch_storage(84)), &
         (s_crhph_day, hspf_scratch_storage(85)), (s_crhph_hr, hspf_scratch_storage(86)), &
         (s_crhph_min, hspf_scratch_storage(87)), (s_crhph_ivl, hspf_scratch_storage(88)), &
         (s_crhph_ivl1, hspf_scratch_storage(89)), (s_crhph_pivlno, hspf_scratch_storage(90)), &
         (s_crhph_bivlno, hspf_scratch_storage(91)), (s_crhph_nxtmon, hspf_scratch_storage(92)), &
         (s_crhph_spafp, hspf_scratch_storage(93)), (s_crhph_spaknd, hspf_scratch_storage(94)), &
         (s_crhph_spivl, hspf_scratch_storage(95)), (s_crhph_spopno, hspf_scratch_storage(96)), &
         (s_crhph_spout, hspf_scratch_storage(97)), (s_crhph_spnund, hspf_scratch_storage(98)), &
         (s_crhph_dumgen, hspf_scratch_storage(99)), (s_crhph_dum1, hspf_scratch_storage(112)), &
         (s_crhph_vol, hspf_scratch_storage(3877)), (s_crhph_vols, hspf_scratch_storage(3879)), &
         (s_crhph_dum2, hspf_scratch_storage(3881)), (s_crhph_volfp, hspf_scratch_storage(4704)), &
         (s_crhph_dum3, hspf_scratch_storage(4705)), (s_crhph_srovol, hspf_scratch_storage(13396)), &
         (s_crhph_erovol, hspf_scratch_storage(13397)), (s_crhph_sovol, hspf_scratch_storage(13398)&
         ), &
         (s_crhph_eovol, hspf_scratch_storage(13403)), (s_crhph_dum4, hspf_scratch_storage(13408)), &
         (s_crhph_ncons, hspf_scratch_storage(13498)), (s_crhph_dum5, hspf_scratch_storage(13499)), &
         (s_crhph_con, hspf_scratch_storage(13869)), (s_crhph_dum6, hspf_scratch_storage(13889)), &
         (s_crhph_cnfp, hspf_scratch_storage(13989)), (s_crhph_dum7, hspf_scratch_storage(13999)), &
         (s_crhph_cfpres, hspf_scratch_storage(14552)), (s_crhph_dum8, hspf_scratch_storage(14553))&
         , &
         (s_crhph_tw, hspf_scratch_storage(14783)), (s_crhph_dum9, hspf_scratch_storage(14784)), &
         (s_crhph_twfp, hspf_scratch_storage(14785)), (s_crhph_dum10, hspf_scratch_storage(14786)), &
         (s_crhph_benrfg, hspf_scratch_storage(19586)), (s_crhph_dum11, hspf_scratch_storage(19587)&
         ), &
         (s_crhph_scrfac, hspf_scratch_storage(19591)), &
         (s_crhph_depcor, hspf_scratch_storage(19592)), &
         (s_crhph_avdepe, hspf_scratch_storage(19593)), (s_crhph_dum12, hspf_scratch_storage(19594)&
         ), &
         (s_crhph_dox, hspf_scratch_storage(19628)), (s_crhph_dum13, hspf_scratch_storage(19629)), &
         (s_crhph_dofp, hspf_scratch_storage(19641)), (s_crhph_dum14, hspf_scratch_storage(19642)), &
         (s_crhph_korea, hspf_scratch_storage(19656)), (s_crhph_dum15, hspf_scratch_storage(19657))&
         , &
         (s_crhph_anaer, hspf_scratch_storage(20014)), (s_crhph_dum16, hspf_scratch_storage(20015))&
         , &
         (s_crhph_decco2, hspf_scratch_storage(20722)), (s_crhph_dum17, hspf_scratch_storage(20723)&
         ), &
         (s_crhph_decfg, hspf_scratch_storage(20981)), (s_crhph_dum18, hspf_scratch_storage(20982))&
         , &
         (s_crhph_pyco2, hspf_scratch_storage(21778)), (s_crhph_zoco2, hspf_scratch_storage(21779))&
         , &
         (s_crhph_baco2, hspf_scratch_storage(21780)), (s_crhph_dum19, hspf_scratch_storage(21781))&
         , &
         (s_crhph_phif, hspf_scratch_storage(21888)), (s_crhph_phifx, hspf_scratch_storage(21898)), &
         (s_crhph_rcphfp, hspf_scratch_storage(21900)), (s_crhph_phcnt, hspf_scratch_storage(21902)&
         ), &
         (s_crhph_alkcon, hspf_scratch_storage(21903)), &
         (s_crhph_cfcinv, hspf_scratch_storage(21904)), &
         (s_crhph_brco2, hspf_scratch_storage(21905)), (s_crhph_phecnt, hspf_scratch_storage(21907)&
         ), &
         (s_crhph_tic, hspf_scratch_storage(21909)), (s_crhph_co2, hspf_scratch_storage(21910)), &
         (s_crhph_ph, hspf_scratch_storage(21911)), (s_crhph_phstx, hspf_scratch_storage(21912)), &
         (s_crhph_satco2, hspf_scratch_storage(21915)), &
         (s_crhph_satcfp, hspf_scratch_storage(21916)), &
         (s_crhph_phcf1, hspf_scratch_storage(21917)), (s_crhph_phcf1x, hspf_scratch_storage(21927)&
         ), &
         (s_crhph_phcf2, hspf_scratch_storage(21929)), (s_crhph_phcf2x, hspf_scratch_storage(21979)&
         ), &
         (s_crhph_phcf3, hspf_scratch_storage(21989)), (s_crhph_phcf3x, hspf_scratch_storage(22024)&
         ), &
         (s_crhph_dumrch, hspf_scratch_storage(22031))
   EQUIVALENCE(s_crhph_asvec, s_crhph_hydrfg), (s_crhph_unit, s_crhph_uunits), (s_crhph_timfg, &
         s_crhph_hrfg), (s_crhph_datim, s_crhph_yr), (s_crhph_oxst, s_crhph_dox), (s_crhph_oxstx, &
         s_crhph_dofp), (s_crhph_itic, s_crhph_phif(1, 1)), (s_crhph_ico2, s_crhph_phif(2, 1)), (&
         s_crhph_iicfp, s_crhph_phifx(1)), (s_crhph_icdfp, s_crhph_phifx(2)), (s_crhph_phpm1, &
         s_crhph_phcnt), (s_crhph_phpm2, s_crhph_cfcinv), (s_crhph_phst, s_crhph_tic), (&
         s_crhph_icfp, &
         s_crhph_phstx(1)), (s_crhph_cdfp, s_crhph_phstx(2)), (s_crhph_phfp, &
         s_crhph_phstx(3)), (s_crhph_rotic, s_crhph_phcf1(1, 1)), (s_crhph_roco2, s_crhph_phcf1(2, &
         1)), (s_crhph_roicfp, s_crhph_phcf1x(1)), (s_crhph_rocdfp, s_crhph_phcf1x(2)), (&
         s_crhph_otic, &
         s_crhph_phcf2(1, 1, 1)), (s_crhph_oco2, s_crhph_phcf2(1, 2, 1)), (s_crhph_oicfp, &
         s_crhph_phcf2x(1, 1)), (s_crhph_ocdfp, s_crhph_phcf2x(1, 2))
   EQUIVALENCE(s_crhph_bodco2, s_crhph_phcf3(1, 1)), (s_crhph_phyco2, s_crhph_phcf3(2, 1)), (&
         s_crhph_zooco2, &
         s_crhph_phcf3(3, 1)), (s_crhph_balco2, s_crhph_phcf3(4, 1)), (s_crhph_benco2, &
         s_crhph_phcf3(5, 1)), &
         (s_crhph_invco2, s_crhph_phcf3(6, 1)), (s_crhph_totco2, s_crhph_phcf3(7, 1))

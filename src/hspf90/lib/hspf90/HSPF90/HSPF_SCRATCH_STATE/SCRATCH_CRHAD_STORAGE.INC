   ! CRHAD.INC
   INTEGER :: s_crhad_hydrfg, s_crhad_adfg, s_crhad_consfg, s_crhad_htfg, s_crhad_sedfg, &
         s_crhad_gqfg, s_crhad_oxfg, s_crhad_nutfg, s_crhad_plkfg, s_crhad_phfg, s_crhad_acidfg, &
         s_crhad_dumz(2), s_crhad_pflag(11), s_crhad_bflag(11), s_crhad_dumy(1), s_crhad_pivl, &
         s_crhad_bivl, s_crhad_pyrend, s_crhad_byrend, s_crhad_rchpfg, s_crhad_rchbfg, &
         s_crhad_uunits, s_crhad_iunits, s_crhad_ounits, s_crhad_punit(2), s_crhad_bunit(2), &
         s_crhad_messu, s_crhad_msgfl, s_crhad_rchno, s_crhad_rchid(5), s_crhad_nday(12), &
         s_crhad_ndays, s_crhad_lkfg, s_crhad_nexits, s_crhad_hrfg, s_crhad_dayfg, s_crhad_stfg, &
         s_crhad_edayfg, s_crhad_emonfg, s_crhad_epyrfg, s_crhad_ebyrfg, s_crhad_yr, s_crhad_mon, &
         s_crhad_day, s_crhad_hr, s_crhad_min, s_crhad_ivl, s_crhad_ivl1, s_crhad_pivlno, &
         s_crhad_bivlno, s_crhad_nxtmon, s_crhad_spafp, s_crhad_spaknd, s_crhad_spivl, &
         s_crhad_spopno, s_crhad_spout, s_crhad_spnund, s_crhad_dumgen(13), s_crhad_precfp, &
         s_crhad_volfp, s_crhad_ofp(mxexit)
   REAL :: s_crhad_delt, s_crhad_delt60, s_crhad_delts, s_crhad_prec, s_crhad_ks, &
         s_crhad_ro, s_crhad_ros, s_crhad_o(mxexit), s_crhad_os(mxexit), s_crhad_crrat, &
         s_crhad_srovol, s_crhad_erovol, s_crhad_sovol(mxexit), s_crhad_eovol(mxexit)
   REAL(KIND=REAL64) :: s_crhad_vol, s_crhad_vols
   INTEGER :: s_crhad_dum1(505), s_crhad_dum2(207), s_crhad_dum3(2015), s_crhad_dum4(1035), &
         s_crhad_dum5(720), s_crhad_dum6(101), s_crhad_dum7(711), s_crhad_dum8(500), &
         s_crhad_dum9(7464), s_crhad_dumrch(40593)
   INTEGER :: s_crhad_asvec(11), s_crhad_unit(7), s_crhad_timfg(6), s_crhad_datim(5)
   REAL :: s_crhad_arovol(2), s_crhad_aovol(mxexit, 2)

   PUBLIC :: &
         s_crhad_hydrfg, s_crhad_adfg, s_crhad_uunits, s_crhad_messu, s_crhad_msgfl, s_crhad_rchno, s_crhad_nexits, &
         s_crhad_ivl1, s_crhad_volfp, s_crhad_ofp, s_crhad_delts, s_crhad_ks, s_crhad_ro, s_crhad_ros, s_crhad_o, &
         s_crhad_os, s_crhad_crrat, s_crhad_srovol, s_crhad_erovol, s_crhad_sovol, s_crhad_eovol, s_crhad_vol, &
         s_crhad_vols, s_crhad_datim

   EQUIVALENCE &
         (s_crhad_hydrfg, hspf_scratch_storage(1)), (s_crhad_adfg, hspf_scratch_storage(2)), &
         (s_crhad_consfg, hspf_scratch_storage(3)), (s_crhad_htfg, hspf_scratch_storage(4)), &
         (s_crhad_sedfg, hspf_scratch_storage(5)), (s_crhad_gqfg, hspf_scratch_storage(6)), &
         (s_crhad_oxfg, hspf_scratch_storage(7)), (s_crhad_nutfg, hspf_scratch_storage(8)), &
         (s_crhad_plkfg, hspf_scratch_storage(9)), (s_crhad_phfg, hspf_scratch_storage(10)), &
         (s_crhad_acidfg, hspf_scratch_storage(11)), (s_crhad_dumz, hspf_scratch_storage(12)), &
         (s_crhad_pflag, hspf_scratch_storage(14)), (s_crhad_bflag, hspf_scratch_storage(25)), &
         (s_crhad_dumy, hspf_scratch_storage(36)), (s_crhad_pivl, hspf_scratch_storage(37)), &
         (s_crhad_bivl, hspf_scratch_storage(38)), (s_crhad_pyrend, hspf_scratch_storage(39)), &
         (s_crhad_byrend, hspf_scratch_storage(40)), (s_crhad_rchpfg, hspf_scratch_storage(41)), &
         (s_crhad_rchbfg, hspf_scratch_storage(42)), (s_crhad_uunits, hspf_scratch_storage(43)), &
         (s_crhad_iunits, hspf_scratch_storage(44)), (s_crhad_ounits, hspf_scratch_storage(45)), &
         (s_crhad_punit, hspf_scratch_storage(46)), (s_crhad_bunit, hspf_scratch_storage(48)), &
         (s_crhad_messu, hspf_scratch_storage(50)), (s_crhad_msgfl, hspf_scratch_storage(51)), &
         (s_crhad_rchno, hspf_scratch_storage(52)), (s_crhad_rchid, hspf_scratch_storage(53)), &
         (s_crhad_delt, hspf_scratch_storage(58)), (s_crhad_delt60, hspf_scratch_storage(59)), &
         (s_crhad_delts, hspf_scratch_storage(60)), (s_crhad_nday, hspf_scratch_storage(61)), &
         (s_crhad_ndays, hspf_scratch_storage(73)), (s_crhad_lkfg, hspf_scratch_storage(74)), &
         (s_crhad_nexits, hspf_scratch_storage(75)), (s_crhad_hrfg, hspf_scratch_storage(76)), &
         (s_crhad_dayfg, hspf_scratch_storage(77)), (s_crhad_stfg, hspf_scratch_storage(78)), &
         (s_crhad_edayfg, hspf_scratch_storage(79)), (s_crhad_emonfg, hspf_scratch_storage(80)), &
         (s_crhad_epyrfg, hspf_scratch_storage(81)), (s_crhad_ebyrfg, hspf_scratch_storage(82)), &
         (s_crhad_yr, hspf_scratch_storage(83)), (s_crhad_mon, hspf_scratch_storage(84)), &
         (s_crhad_day, hspf_scratch_storage(85)), (s_crhad_hr, hspf_scratch_storage(86)), &
         (s_crhad_min, hspf_scratch_storage(87)), (s_crhad_ivl, hspf_scratch_storage(88)), &
         (s_crhad_ivl1, hspf_scratch_storage(89)), (s_crhad_pivlno, hspf_scratch_storage(90)), &
         (s_crhad_bivlno, hspf_scratch_storage(91)), (s_crhad_nxtmon, hspf_scratch_storage(92)), &
         (s_crhad_spafp, hspf_scratch_storage(93)), (s_crhad_spaknd, hspf_scratch_storage(94)), &
         (s_crhad_spivl, hspf_scratch_storage(95)), (s_crhad_spopno, hspf_scratch_storage(96)), &
         (s_crhad_spout, hspf_scratch_storage(97)), (s_crhad_spnund, hspf_scratch_storage(98)), &
         (s_crhad_dumgen, hspf_scratch_storage(99)), (s_crhad_dum1, hspf_scratch_storage(112)), &
         (s_crhad_prec, hspf_scratch_storage(617)), (s_crhad_dum2, hspf_scratch_storage(618)), &
         (s_crhad_precfp, hspf_scratch_storage(825)), (s_crhad_dum3, hspf_scratch_storage(826)), &
         (s_crhad_ks, hspf_scratch_storage(2841)), (s_crhad_dum4, hspf_scratch_storage(2842)), &
         (s_crhad_vol, hspf_scratch_storage(3877)), (s_crhad_vols, hspf_scratch_storage(3879)), &
         (s_crhad_dum5, hspf_scratch_storage(3881)), (s_crhad_ro, hspf_scratch_storage(4601)), &
         (s_crhad_ros, hspf_scratch_storage(4602)), (s_crhad_dum6, hspf_scratch_storage(4603)), &
         (s_crhad_volfp, hspf_scratch_storage(4704)), (s_crhad_dum7, hspf_scratch_storage(4705)), &
         (s_crhad_o, hspf_scratch_storage(5416)), (s_crhad_os, hspf_scratch_storage(5421)), &
         (s_crhad_dum8, hspf_scratch_storage(5426)), (s_crhad_ofp, hspf_scratch_storage(5926)), &
         (s_crhad_dum9, hspf_scratch_storage(5931)), (s_crhad_crrat, hspf_scratch_storage(13395)), &
         (s_crhad_srovol, hspf_scratch_storage(13396)), &
         (s_crhad_erovol, hspf_scratch_storage(13397)), &
         (s_crhad_sovol, hspf_scratch_storage(13398)), &
         (s_crhad_eovol, hspf_scratch_storage(13403)), &
         (s_crhad_dumrch, hspf_scratch_storage(13408))
   EQUIVALENCE(s_crhad_asvec, s_crhad_hydrfg), (s_crhad_unit, s_crhad_uunits), (s_crhad_timfg, &
         s_crhad_hrfg), (s_crhad_datim, s_crhad_yr), (s_crhad_arovol, s_crhad_srovol), (&
         s_crhad_aovol, &
         s_crhad_sovol(1))

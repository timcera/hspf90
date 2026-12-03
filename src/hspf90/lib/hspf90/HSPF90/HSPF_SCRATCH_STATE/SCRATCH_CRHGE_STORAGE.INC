   ! CRHGE.INC
   INTEGER :: s_crhge_hydrfg, s_crhge_adfg, s_crhge_consfg, s_crhge_htfg, s_crhge_sedfg, &
         s_crhge_gqfg, s_crhge_oxfg, s_crhge_nutfg, s_crhge_plkfg, s_crhge_phfg, s_crhge_acidfg, &
         s_crhge_dumz(2), s_crhge_pflag(11), s_crhge_bflag(11), s_crhge_dumy(1), s_crhge_pivl, &
         s_crhge_bivl, s_crhge_pyrend, s_crhge_byrend, s_crhge_rchpfg, s_crhge_rchbfg, &
         s_crhge_uunits, s_crhge_iunits, s_crhge_ounits, s_crhge_punit(2), s_crhge_bunit(2), &
         s_crhge_messu, s_crhge_msgfl, s_crhge_rchno, s_crhge_rchid(5), s_crhge_nday(12), &
         s_crhge_ndays, s_crhge_lkfg, s_crhge_nexits, s_crhge_hrfg, s_crhge_dayfg, s_crhge_stfg, &
         s_crhge_edayfg, s_crhge_emonfg, s_crhge_epyrfg, s_crhge_ebyrfg, s_crhge_yr, s_crhge_mon, &
         s_crhge_day, s_crhge_hr, s_crhge_min, s_crhge_ivl, s_crhge_ivl1, s_crhge_pivlno, &
         s_crhge_bivlno, s_crhge_nxtmon, s_crhge_spafp, s_crhge_spaknd, s_crhge_spivl, &
         s_crhge_spopno, s_crhge_spout, s_crhge_spnund, s_crhge_dumgen(13)
   REAL :: s_crhge_delt, s_crhge_delt60, s_crhge_delts
   INTEGER :: s_crhge_dumrch(53889)
   INTEGER :: s_crhge_asvec(11), s_crhge_unit(7), s_crhge_timfg(6), s_crhge_datim(5)

   PUBLIC :: &
         s_crhge_hydrfg, s_crhge_adfg, s_crhge_consfg, s_crhge_htfg, s_crhge_sedfg, s_crhge_gqfg, s_crhge_oxfg, &
         s_crhge_nutfg, s_crhge_plkfg, s_crhge_phfg, s_crhge_acidfg, s_crhge_pflag, s_crhge_bflag, s_crhge_pivl, &
         s_crhge_bivl, s_crhge_pyrend, s_crhge_byrend, s_crhge_rchpfg, s_crhge_rchbfg, s_crhge_uunits, &
         s_crhge_punit, s_crhge_bunit, s_crhge_messu, s_crhge_msgfl, s_crhge_rchno, s_crhge_rchid, s_crhge_nday, &
         s_crhge_ndays, s_crhge_lkfg, s_crhge_nexits, s_crhge_hrfg, s_crhge_dayfg, s_crhge_stfg, s_crhge_edayfg, &
         s_crhge_emonfg, s_crhge_epyrfg, s_crhge_yr, s_crhge_mon, s_crhge_ivl, s_crhge_ivl1, s_crhge_pivlno, &
         s_crhge_nxtmon, s_crhge_spafp, s_crhge_spaknd, s_crhge_spivl, s_crhge_spopno, s_crhge_spout, &
         s_crhge_spnund, s_crhge_delt, s_crhge_delt60, s_crhge_delts, s_crhge_asvec, s_crhge_unit, s_crhge_datim

   EQUIVALENCE &
         (s_crhge_hydrfg, hspf_scratch_storage(1)), (s_crhge_adfg, hspf_scratch_storage(2)), &
         (s_crhge_consfg, hspf_scratch_storage(3)), (s_crhge_htfg, hspf_scratch_storage(4)), &
         (s_crhge_sedfg, hspf_scratch_storage(5)), (s_crhge_gqfg, hspf_scratch_storage(6)), &
         (s_crhge_oxfg, hspf_scratch_storage(7)), (s_crhge_nutfg, hspf_scratch_storage(8)), &
         (s_crhge_plkfg, hspf_scratch_storage(9)), (s_crhge_phfg, hspf_scratch_storage(10)), &
         (s_crhge_acidfg, hspf_scratch_storage(11)), (s_crhge_dumz, hspf_scratch_storage(12)), &
         (s_crhge_pflag, hspf_scratch_storage(14)), (s_crhge_bflag, hspf_scratch_storage(25)), &
         (s_crhge_dumy, hspf_scratch_storage(36)), (s_crhge_pivl, hspf_scratch_storage(37)), &
         (s_crhge_bivl, hspf_scratch_storage(38)), (s_crhge_pyrend, hspf_scratch_storage(39)), &
         (s_crhge_byrend, hspf_scratch_storage(40)), (s_crhge_rchpfg, hspf_scratch_storage(41)), &
         (s_crhge_rchbfg, hspf_scratch_storage(42)), (s_crhge_uunits, hspf_scratch_storage(43)), &
         (s_crhge_iunits, hspf_scratch_storage(44)), (s_crhge_ounits, hspf_scratch_storage(45)), &
         (s_crhge_punit, hspf_scratch_storage(46)), (s_crhge_bunit, hspf_scratch_storage(48)), &
         (s_crhge_messu, hspf_scratch_storage(50)), (s_crhge_msgfl, hspf_scratch_storage(51)), &
         (s_crhge_rchno, hspf_scratch_storage(52)), (s_crhge_rchid, hspf_scratch_storage(53)), &
         (s_crhge_delt, hspf_scratch_storage(58)), (s_crhge_delt60, hspf_scratch_storage(59)), &
         (s_crhge_delts, hspf_scratch_storage(60)), (s_crhge_nday, hspf_scratch_storage(61)), &
         (s_crhge_ndays, hspf_scratch_storage(73)), (s_crhge_lkfg, hspf_scratch_storage(74)), &
         (s_crhge_nexits, hspf_scratch_storage(75)), (s_crhge_hrfg, hspf_scratch_storage(76)), &
         (s_crhge_dayfg, hspf_scratch_storage(77)), (s_crhge_stfg, hspf_scratch_storage(78)), &
         (s_crhge_edayfg, hspf_scratch_storage(79)), (s_crhge_emonfg, hspf_scratch_storage(80)), &
         (s_crhge_epyrfg, hspf_scratch_storage(81)), (s_crhge_ebyrfg, hspf_scratch_storage(82)), &
         (s_crhge_yr, hspf_scratch_storage(83)), (s_crhge_mon, hspf_scratch_storage(84)), &
         (s_crhge_day, hspf_scratch_storage(85)), (s_crhge_hr, hspf_scratch_storage(86)), &
         (s_crhge_min, hspf_scratch_storage(87)), (s_crhge_ivl, hspf_scratch_storage(88)), &
         (s_crhge_ivl1, hspf_scratch_storage(89)), (s_crhge_pivlno, hspf_scratch_storage(90)), &
         (s_crhge_bivlno, hspf_scratch_storage(91)), (s_crhge_nxtmon, hspf_scratch_storage(92)), &
         (s_crhge_spafp, hspf_scratch_storage(93)), (s_crhge_spaknd, hspf_scratch_storage(94)), &
         (s_crhge_spivl, hspf_scratch_storage(95)), (s_crhge_spopno, hspf_scratch_storage(96)), &
         (s_crhge_spout, hspf_scratch_storage(97)), (s_crhge_spnund, hspf_scratch_storage(98)), &
         (s_crhge_dumgen, hspf_scratch_storage(99)), (s_crhge_dumrch, hspf_scratch_storage(112))
   EQUIVALENCE(s_crhge_asvec, s_crhge_hydrfg), (s_crhge_unit, s_crhge_uunits), (s_crhge_timfg, &
         s_crhge_hrfg), (s_crhge_datim, s_crhge_yr)

   ! CPLPG.INC
   INTEGER :: s_cplpg_airtfg, s_cplpg_snowfg, s_cplpg_pwatfg, s_cplpg_sedfg, s_cplpg_pstfg, &
         s_cplpg_pwgfg, s_cplpg_pqalfg, s_cplpg_mstlfg, s_cplpg_pestfg, s_cplpg_nitrfg, &
         s_cplpg_phosfg, s_cplpg_tracfg, s_cplpg_agfg, s_cplpg_pflag(12), s_cplpg_bflag(12), &
         s_cplpg_pivl, s_cplpg_bivl, s_cplpg_pyrend, s_cplpg_byrend, s_cplpg_perpfg, &
         s_cplpg_perbfg, s_cplpg_uunits, s_cplpg_iunits, s_cplpg_ounits, s_cplpg_punit(2), &
         s_cplpg_bunit(2), s_cplpg_messu, s_cplpg_msgfl, s_cplpg_lsno, s_cplpg_lsid(5), &
         s_cplpg_nday(12), s_cplpg_ndays, s_cplpg_dumw(2), s_cplpg_hrfg, s_cplpg_dayfg, &
         s_cplpg_stfg, s_cplpg_edayfg, s_cplpg_emonfg, s_cplpg_epyrfg, s_cplpg_ebyrfg, s_cplpg_yr, &
         s_cplpg_mon, s_cplpg_day, s_cplpg_hr, s_cplpg_min, s_cplpg_ivl, s_cplpg_ivl1, &
         s_cplpg_pivlno, s_cplpg_bivlno, s_cplpg_nxtmon, s_cplpg_spafp, s_cplpg_spaknd, &
         s_cplpg_spivl, s_cplpg_spopno, s_cplpg_spout, s_cplpg_spnund, s_cplpg_dumgen(13)
   REAL :: s_cplpg_delt, s_cplpg_delt60, s_cplpg_delt5
   INTEGER :: s_cplpg_dumper(17888)
   INTEGER :: s_cplpg_asvec(12), s_cplpg_unit(7), s_cplpg_timfg(6), s_cplpg_datim(5)

   PUBLIC :: &
         s_cplpg_airtfg, s_cplpg_snowfg, s_cplpg_pwatfg, s_cplpg_sedfg, s_cplpg_pstfg, s_cplpg_pwgfg, &
         s_cplpg_pqalfg, s_cplpg_mstlfg, s_cplpg_pestfg, s_cplpg_nitrfg, s_cplpg_phosfg, s_cplpg_tracfg, &
         s_cplpg_agfg, s_cplpg_pflag, s_cplpg_bflag, s_cplpg_pivl, s_cplpg_bivl, s_cplpg_pyrend, s_cplpg_byrend, &
         s_cplpg_perpfg, s_cplpg_perbfg, s_cplpg_uunits, s_cplpg_punit, s_cplpg_bunit, s_cplpg_messu, &
         s_cplpg_msgfl, s_cplpg_lsno, s_cplpg_lsid, s_cplpg_nday, s_cplpg_ndays, s_cplpg_hrfg, s_cplpg_dayfg, &
         s_cplpg_stfg, s_cplpg_edayfg, s_cplpg_emonfg, s_cplpg_epyrfg, s_cplpg_yr, s_cplpg_mon, s_cplpg_ivl, &
         s_cplpg_ivl1, s_cplpg_pivlno, s_cplpg_nxtmon, s_cplpg_spafp, s_cplpg_spaknd, s_cplpg_spivl, &
         s_cplpg_spopno, s_cplpg_spout, s_cplpg_spnund, s_cplpg_delt, s_cplpg_delt60, s_cplpg_delt5, s_cplpg_asvec, &
         s_cplpg_unit, s_cplpg_datim

   EQUIVALENCE &
         (s_cplpg_airtfg, hspf_scratch_storage(1)), (s_cplpg_snowfg, hspf_scratch_storage(2)), &
         (s_cplpg_pwatfg, hspf_scratch_storage(3)), (s_cplpg_sedfg, hspf_scratch_storage(4)), &
         (s_cplpg_pstfg, hspf_scratch_storage(5)), (s_cplpg_pwgfg, hspf_scratch_storage(6)), &
         (s_cplpg_pqalfg, hspf_scratch_storage(7)), (s_cplpg_mstlfg, hspf_scratch_storage(8)), &
         (s_cplpg_pestfg, hspf_scratch_storage(9)), (s_cplpg_nitrfg, hspf_scratch_storage(10)), &
         (s_cplpg_phosfg, hspf_scratch_storage(11)), (s_cplpg_tracfg, hspf_scratch_storage(12)), &
         (s_cplpg_agfg, hspf_scratch_storage(13)), (s_cplpg_pflag, hspf_scratch_storage(14)), &
         (s_cplpg_bflag, hspf_scratch_storage(26)), (s_cplpg_pivl, hspf_scratch_storage(38)), &
         (s_cplpg_bivl, hspf_scratch_storage(39)), (s_cplpg_pyrend, hspf_scratch_storage(40)), &
         (s_cplpg_byrend, hspf_scratch_storage(41)), (s_cplpg_perpfg, hspf_scratch_storage(42)), &
         (s_cplpg_perbfg, hspf_scratch_storage(43)), (s_cplpg_uunits, hspf_scratch_storage(44)), &
         (s_cplpg_iunits, hspf_scratch_storage(45)), (s_cplpg_ounits, hspf_scratch_storage(46)), &
         (s_cplpg_punit, hspf_scratch_storage(47)), (s_cplpg_bunit, hspf_scratch_storage(49)), &
         (s_cplpg_messu, hspf_scratch_storage(51)), (s_cplpg_msgfl, hspf_scratch_storage(52)), &
         (s_cplpg_lsno, hspf_scratch_storage(53)), (s_cplpg_lsid, hspf_scratch_storage(54)), &
         (s_cplpg_delt, hspf_scratch_storage(59)), (s_cplpg_delt60, hspf_scratch_storage(60)), &
         (s_cplpg_delt5, hspf_scratch_storage(61)), (s_cplpg_nday, hspf_scratch_storage(62)), &
         (s_cplpg_ndays, hspf_scratch_storage(74)), (s_cplpg_dumw, hspf_scratch_storage(75)), &
         (s_cplpg_hrfg, hspf_scratch_storage(77)), (s_cplpg_dayfg, hspf_scratch_storage(78)), &
         (s_cplpg_stfg, hspf_scratch_storage(79)), (s_cplpg_edayfg, hspf_scratch_storage(80)), &
         (s_cplpg_emonfg, hspf_scratch_storage(81)), (s_cplpg_epyrfg, hspf_scratch_storage(82)), &
         (s_cplpg_ebyrfg, hspf_scratch_storage(83)), (s_cplpg_yr, hspf_scratch_storage(84)), &
         (s_cplpg_mon, hspf_scratch_storage(85)), (s_cplpg_day, hspf_scratch_storage(86)), &
         (s_cplpg_hr, hspf_scratch_storage(87)), (s_cplpg_min, hspf_scratch_storage(88)), &
         (s_cplpg_ivl, hspf_scratch_storage(89)), (s_cplpg_ivl1, hspf_scratch_storage(90)), &
         (s_cplpg_pivlno, hspf_scratch_storage(91)), (s_cplpg_bivlno, hspf_scratch_storage(92)), &
         (s_cplpg_nxtmon, hspf_scratch_storage(93)), (s_cplpg_spafp, hspf_scratch_storage(94)), &
         (s_cplpg_spaknd, hspf_scratch_storage(95)), (s_cplpg_spivl, hspf_scratch_storage(96)), &
         (s_cplpg_spopno, hspf_scratch_storage(97)), (s_cplpg_spout, hspf_scratch_storage(98)), &
         (s_cplpg_spnund, hspf_scratch_storage(99)), (s_cplpg_dumgen, hspf_scratch_storage(100)), &
         (s_cplpg_dumper, hspf_scratch_storage(113))
   EQUIVALENCE(s_cplpg_asvec, s_cplpg_airtfg), (s_cplpg_unit, s_cplpg_uunits), (s_cplpg_timfg, &
         s_cplpg_hrfg), (s_cplpg_datim, s_cplpg_yr)

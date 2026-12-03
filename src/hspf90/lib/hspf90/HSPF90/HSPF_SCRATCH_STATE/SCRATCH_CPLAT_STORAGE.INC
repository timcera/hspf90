   ! CPLAT.INC
   INTEGER :: s_cplat_airtfg, s_cplat_snowfg, s_cplat_pwatfg, s_cplat_sedfg, s_cplat_pstfg, &
         s_cplat_pwgfg, s_cplat_pqalfg, s_cplat_mstlfg, s_cplat_pestfg, s_cplat_nitrfg, &
         s_cplat_phosfg, s_cplat_tracfg, s_cplat_agfg, s_cplat_pflag(12), s_cplat_bflag(12), &
         s_cplat_pivl, s_cplat_bivl, s_cplat_pyrend, s_cplat_byrend, s_cplat_perpfg, &
         s_cplat_perbfg, s_cplat_uunits, s_cplat_iunits, s_cplat_ounits, s_cplat_punit(2), &
         s_cplat_bunit(2), s_cplat_messu, s_cplat_msgfl, s_cplat_lsno, s_cplat_lsid(5), &
         s_cplat_nday(12), s_cplat_ndays, s_cplat_dumw(2), s_cplat_hrfg, s_cplat_dayfg, &
         s_cplat_stfg, s_cplat_edayfg, s_cplat_emonfg, s_cplat_epyrfg, s_cplat_ebyrfg, &
         s_cplat_yr, s_cplat_mon, s_cplat_day, s_cplat_hr, s_cplat_min, s_cplat_ivl, &
         s_cplat_ivl1, s_cplat_pivlno, s_cplat_bivlno, s_cplat_nxtmon, s_cplat_spafp, &
         s_cplat_spaknd, s_cplat_spivl, s_cplat_spopno, s_cplat_spout, s_cplat_spnund, &
         s_cplat_dumgen(13), s_cplat_gatfp, s_cplat_precfp, s_cplat_airtfp
   REAL :: s_cplat_delt, s_cplat_delt60, s_cplat_delt5, s_cplat_gatmp, s_cplat_preca, &
         s_cplat_lapse(24), s_cplat_eldat, s_cplat_airtmp, s_cplat_airts
   INTEGER :: s_cplat_dumper(17856)
   INTEGER :: s_cplat_asvec(12), s_cplat_unit(7), s_cplat_timfg(6), s_cplat_datim(5)

   PUBLIC :: &
         s_cplat_pflag, s_cplat_bflag, s_cplat_uunits, s_cplat_messu, s_cplat_msgfl, s_cplat_lsno, s_cplat_hrfg, &
         s_cplat_hr, s_cplat_ivl1, s_cplat_gatfp, s_cplat_precfp, s_cplat_airtfp, s_cplat_delt, s_cplat_gatmp, &
         s_cplat_preca, s_cplat_lapse, s_cplat_eldat, s_cplat_airtmp, s_cplat_airts, s_cplat_datim

   EQUIVALENCE &
         (s_cplat_airtfg, hspf_scratch_storage(1)), (s_cplat_snowfg, hspf_scratch_storage(2)), &
         (s_cplat_pwatfg, hspf_scratch_storage(3)), (s_cplat_sedfg, hspf_scratch_storage(4)), &
         (s_cplat_pstfg, hspf_scratch_storage(5)), (s_cplat_pwgfg, hspf_scratch_storage(6)), &
         (s_cplat_pqalfg, hspf_scratch_storage(7)), (s_cplat_mstlfg, hspf_scratch_storage(8)), &
         (s_cplat_pestfg, hspf_scratch_storage(9)), (s_cplat_nitrfg, hspf_scratch_storage(10)), &
         (s_cplat_phosfg, hspf_scratch_storage(11)), (s_cplat_tracfg, hspf_scratch_storage(12)), &
         (s_cplat_agfg, hspf_scratch_storage(13)), (s_cplat_pflag, hspf_scratch_storage(14)), &
         (s_cplat_bflag, hspf_scratch_storage(26)), (s_cplat_pivl, hspf_scratch_storage(38)), &
         (s_cplat_bivl, hspf_scratch_storage(39)), (s_cplat_pyrend, hspf_scratch_storage(40)), &
         (s_cplat_byrend, hspf_scratch_storage(41)), (s_cplat_perpfg, hspf_scratch_storage(42)), &
         (s_cplat_perbfg, hspf_scratch_storage(43)), (s_cplat_uunits, hspf_scratch_storage(44)), &
         (s_cplat_iunits, hspf_scratch_storage(45)), (s_cplat_ounits, hspf_scratch_storage(46)), &
         (s_cplat_punit, hspf_scratch_storage(47)), (s_cplat_bunit, hspf_scratch_storage(49)), &
         (s_cplat_messu, hspf_scratch_storage(51)), (s_cplat_msgfl, hspf_scratch_storage(52)), &
         (s_cplat_lsno, hspf_scratch_storage(53)), (s_cplat_lsid, hspf_scratch_storage(54)), &
         (s_cplat_delt, hspf_scratch_storage(59)), (s_cplat_delt60, hspf_scratch_storage(60)), &
         (s_cplat_delt5, hspf_scratch_storage(61)), (s_cplat_nday, hspf_scratch_storage(62)), &
         (s_cplat_ndays, hspf_scratch_storage(74)), (s_cplat_dumw, hspf_scratch_storage(75)), &
         (s_cplat_hrfg, hspf_scratch_storage(77)), (s_cplat_dayfg, hspf_scratch_storage(78)), &
         (s_cplat_stfg, hspf_scratch_storage(79)), (s_cplat_edayfg, hspf_scratch_storage(80)), &
         (s_cplat_emonfg, hspf_scratch_storage(81)), (s_cplat_epyrfg, hspf_scratch_storage(82)), &
         (s_cplat_ebyrfg, hspf_scratch_storage(83)), (s_cplat_yr, hspf_scratch_storage(84)), &
         (s_cplat_mon, hspf_scratch_storage(85)), (s_cplat_day, hspf_scratch_storage(86)), &
         (s_cplat_hr, hspf_scratch_storage(87)), (s_cplat_min, hspf_scratch_storage(88)), &
         (s_cplat_ivl, hspf_scratch_storage(89)), (s_cplat_ivl1, hspf_scratch_storage(90)), &
         (s_cplat_pivlno, hspf_scratch_storage(91)), (s_cplat_bivlno, hspf_scratch_storage(92)), &
         (s_cplat_nxtmon, hspf_scratch_storage(93)), (s_cplat_spafp, hspf_scratch_storage(94)), &
         (s_cplat_spaknd, hspf_scratch_storage(95)), (s_cplat_spivl, hspf_scratch_storage(96)), &
         (s_cplat_spopno, hspf_scratch_storage(97)), (s_cplat_spout, hspf_scratch_storage(98)), &
         (s_cplat_spnund, hspf_scratch_storage(99)), (s_cplat_dumgen, hspf_scratch_storage(100)), &
         (s_cplat_gatmp, hspf_scratch_storage(113)), (s_cplat_preca, hspf_scratch_storage(114)), &
         (s_cplat_gatfp, hspf_scratch_storage(115)), (s_cplat_precfp, hspf_scratch_storage(116)), &
         (s_cplat_lapse, hspf_scratch_storage(117)), (s_cplat_eldat, hspf_scratch_storage(141)), &
         (s_cplat_airtmp, hspf_scratch_storage(142)), (s_cplat_airts, hspf_scratch_storage(143)), &
         (s_cplat_airtfp, hspf_scratch_storage(144)), (s_cplat_dumper, hspf_scratch_storage(145))
   EQUIVALENCE(s_cplat_asvec, s_cplat_airtfg), (s_cplat_unit, s_cplat_uunits), (s_cplat_timfg, &
         s_cplat_hrfg), (s_cplat_datim, s_cplat_yr)

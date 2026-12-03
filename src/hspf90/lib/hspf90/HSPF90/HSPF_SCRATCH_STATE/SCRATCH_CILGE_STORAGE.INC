   ! CILGE.INC
   INTEGER :: s_cilge_airtfg, s_cilge_snowfg, s_cilge_iwatfg, s_cilge_sldfg, s_cilge_iwgfg, &
         s_cilge_iqalfg, s_cilge_dumz(7), s_cilge_pflag(6), s_cilge_bflag(6), s_cilge_dumy(12), &
         s_cilge_pivl, s_cilge_bivl, s_cilge_pyrend, s_cilge_byrend, s_cilge_imppfg, &
         s_cilge_impbfg, s_cilge_uunits, s_cilge_iunits, s_cilge_ounits, s_cilge_punit(2), &
         s_cilge_bunit(2), s_cilge_messu, s_cilge_msgfl, s_cilge_lsno, s_cilge_lsid(5), &
         s_cilge_dumx(1), s_cilge_nday(12), s_cilge_ndays, s_cilge_dumw(2), s_cilge_hrfg, &
         s_cilge_dayfg, s_cilge_stfg, s_cilge_edayfg, s_cilge_emonfg, s_cilge_epyrfg, &
         s_cilge_ebyrfg, s_cilge_yr, s_cilge_mon, s_cilge_day, s_cilge_hr, s_cilge_min, &
         s_cilge_ivl, s_cilge_ivl1, s_cilge_pivlno, s_cilge_bivlno, s_cilge_nxtmon, &
         s_cilge_spafp, s_cilge_spaknd, s_cilge_spivl, s_cilge_spopno, s_cilge_spout, &
         s_cilge_spnund, s_cilge_dumgen(13)
   REAL :: s_cilge_delt, s_cilge_delt60
   INTEGER :: s_cilge_dumimp(17888)
   INTEGER :: s_cilge_asvec(6), s_cilge_unit(7), s_cilge_timfg(6), s_cilge_datim(5)

   PUBLIC :: &
         s_cilge_airtfg, s_cilge_snowfg, s_cilge_iwatfg, s_cilge_sldfg, s_cilge_iwgfg, s_cilge_iqalfg, &
         s_cilge_pflag, s_cilge_bflag, s_cilge_pivl, s_cilge_bivl, s_cilge_pyrend, s_cilge_byrend, s_cilge_imppfg, &
         s_cilge_impbfg, s_cilge_uunits, s_cilge_punit, s_cilge_bunit, s_cilge_messu, s_cilge_msgfl, s_cilge_lsno, &
         s_cilge_lsid, s_cilge_nday, s_cilge_ndays, s_cilge_hrfg, s_cilge_dayfg, s_cilge_stfg, s_cilge_edayfg, &
         s_cilge_emonfg, s_cilge_epyrfg, s_cilge_yr, s_cilge_mon, s_cilge_ivl, s_cilge_ivl1, s_cilge_pivlno, &
         s_cilge_nxtmon, s_cilge_spafp, s_cilge_spaknd, s_cilge_spivl, s_cilge_spopno, s_cilge_spout, &
         s_cilge_spnund, s_cilge_delt, s_cilge_delt60, s_cilge_asvec, s_cilge_unit, s_cilge_datim

   EQUIVALENCE &
         (s_cilge_airtfg, hspf_scratch_storage(1)), (s_cilge_snowfg, hspf_scratch_storage(2)), &
         (s_cilge_iwatfg, hspf_scratch_storage(3)), (s_cilge_sldfg, hspf_scratch_storage(4)), &
         (s_cilge_iwgfg, hspf_scratch_storage(5)), (s_cilge_iqalfg, hspf_scratch_storage(6)), &
         (s_cilge_dumz, hspf_scratch_storage(7)), (s_cilge_pflag, hspf_scratch_storage(14)), &
         (s_cilge_bflag, hspf_scratch_storage(20)), (s_cilge_dumy, hspf_scratch_storage(26)), &
         (s_cilge_pivl, hspf_scratch_storage(38)), (s_cilge_bivl, hspf_scratch_storage(39)), &
         (s_cilge_pyrend, hspf_scratch_storage(40)), (s_cilge_byrend, hspf_scratch_storage(41)), &
         (s_cilge_imppfg, hspf_scratch_storage(42)), (s_cilge_impbfg, hspf_scratch_storage(43)), &
         (s_cilge_uunits, hspf_scratch_storage(44)), (s_cilge_iunits, hspf_scratch_storage(45)), &
         (s_cilge_ounits, hspf_scratch_storage(46)), (s_cilge_punit, hspf_scratch_storage(47)), &
         (s_cilge_bunit, hspf_scratch_storage(49)), (s_cilge_messu, hspf_scratch_storage(51)), &
         (s_cilge_msgfl, hspf_scratch_storage(52)), (s_cilge_lsno, hspf_scratch_storage(53)), &
         (s_cilge_lsid, hspf_scratch_storage(54)), (s_cilge_delt, hspf_scratch_storage(59)), &
         (s_cilge_delt60, hspf_scratch_storage(60)), (s_cilge_dumx, hspf_scratch_storage(61)), &
         (s_cilge_nday, hspf_scratch_storage(62)), (s_cilge_ndays, hspf_scratch_storage(74)), &
         (s_cilge_dumw, hspf_scratch_storage(75)), (s_cilge_hrfg, hspf_scratch_storage(77)), &
         (s_cilge_dayfg, hspf_scratch_storage(78)), (s_cilge_stfg, hspf_scratch_storage(79)), &
         (s_cilge_edayfg, hspf_scratch_storage(80)), (s_cilge_emonfg, hspf_scratch_storage(81)), &
         (s_cilge_epyrfg, hspf_scratch_storage(82)), (s_cilge_ebyrfg, hspf_scratch_storage(83)), &
         (s_cilge_yr, hspf_scratch_storage(84)), (s_cilge_mon, hspf_scratch_storage(85)), &
         (s_cilge_day, hspf_scratch_storage(86)), (s_cilge_hr, hspf_scratch_storage(87)), &
         (s_cilge_min, hspf_scratch_storage(88)), (s_cilge_ivl, hspf_scratch_storage(89)), &
         (s_cilge_ivl1, hspf_scratch_storage(90)), (s_cilge_pivlno, hspf_scratch_storage(91)), &
         (s_cilge_bivlno, hspf_scratch_storage(92)), (s_cilge_nxtmon, hspf_scratch_storage(93)), &
         (s_cilge_spafp, hspf_scratch_storage(94)), (s_cilge_spaknd, hspf_scratch_storage(95)), &
         (s_cilge_spivl, hspf_scratch_storage(96)), (s_cilge_spopno, hspf_scratch_storage(97)), &
         (s_cilge_spout, hspf_scratch_storage(98)), (s_cilge_spnund, hspf_scratch_storage(99)), &
         (s_cilge_dumgen, hspf_scratch_storage(100)), (s_cilge_dumimp, hspf_scratch_storage(113))
   EQUIVALENCE(s_cilge_asvec, s_cilge_airtfg), (s_cilge_unit, s_cilge_uunits), (s_cilge_timfg, &
         s_cilge_hrfg), (s_cilge_datim, s_cilge_yr)

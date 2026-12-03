   ! CILAT.INC
   INTEGER :: s_cilat_airtfg, s_cilat_snowfg, s_cilat_iwatfg, s_cilat_sldfg, s_cilat_iwgfg, &
         s_cilat_iqalfg, s_cilat_dumz(7), s_cilat_pflag(6), s_cilat_bflag(6), s_cilat_dumy(12), &
         s_cilat_pivl, s_cilat_bivl, s_cilat_pyrend, s_cilat_byrend, s_cilat_imppfg, s_cilat_impbfg&
         , &
         s_cilat_uunits, s_cilat_iunits, s_cilat_ounits, s_cilat_punit(2), s_cilat_bunit(2), &
         s_cilat_messu, s_cilat_msgfl, s_cilat_lsno, s_cilat_lsid(5), s_cilat_dumx(1), s_cilat_nday&
         (12), &
         s_cilat_ndays, s_cilat_dumw(2), s_cilat_hrfg, s_cilat_dayfg, s_cilat_stfg, &
         s_cilat_edayfg, s_cilat_emonfg, s_cilat_epyrfg, s_cilat_ebyrfg, s_cilat_yr, s_cilat_mon, &
         s_cilat_day, s_cilat_hr, s_cilat_min, s_cilat_ivl, s_cilat_ivl1, s_cilat_pivlno, &
         s_cilat_bivlno, s_cilat_nxtmon, s_cilat_spafp, s_cilat_spaknd, s_cilat_spivl, &
         s_cilat_spopno, s_cilat_spout, s_cilat_spnund, s_cilat_dumgen(13), s_cilat_gatfp, &
         s_cilat_precfp, s_cilat_airtfp
   REAL :: s_cilat_delt, s_cilat_delt60, s_cilat_gatmp, s_cilat_preca, s_cilat_lapse(24), &
         s_cilat_eldat, s_cilat_airtmp, s_cilat_airts
   INTEGER :: s_cilat_dumimp(17856)
   INTEGER :: s_cilat_asvec(6), s_cilat_unit(7), s_cilat_timfg(6), s_cilat_datim(5)

   PUBLIC :: &
         s_cilat_airtfg, s_cilat_snowfg, s_cilat_iwatfg, s_cilat_sldfg, s_cilat_iwgfg, s_cilat_iqalfg, &
         s_cilat_dumz, s_cilat_pflag, s_cilat_bflag, s_cilat_dumy, s_cilat_pivl, s_cilat_bivl, s_cilat_pyrend, &
         s_cilat_byrend, s_cilat_imppfg, s_cilat_impbfg, s_cilat_uunits, s_cilat_iunits, s_cilat_ounits, &
         s_cilat_punit, s_cilat_bunit, s_cilat_messu, s_cilat_msgfl, s_cilat_lsno, s_cilat_lsid, s_cilat_dumx, &
         s_cilat_nday, s_cilat_ndays, s_cilat_dumw, s_cilat_hrfg, s_cilat_dayfg, s_cilat_stfg, s_cilat_edayfg, &
         s_cilat_emonfg, s_cilat_epyrfg, s_cilat_ebyrfg, s_cilat_yr, s_cilat_mon, s_cilat_day, s_cilat_hr, &
         s_cilat_min, s_cilat_ivl, s_cilat_ivl1, s_cilat_pivlno, s_cilat_bivlno, s_cilat_nxtmon, s_cilat_spafp, &
         s_cilat_spaknd, s_cilat_spivl, s_cilat_spopno, s_cilat_spout, s_cilat_spnund, s_cilat_dumgen, &
         s_cilat_gatfp, s_cilat_precfp, s_cilat_airtfp, s_cilat_delt, s_cilat_delt60, s_cilat_gatmp, s_cilat_preca, &
         s_cilat_lapse, s_cilat_eldat, s_cilat_airtmp, s_cilat_airts, s_cilat_dumimp, s_cilat_asvec, s_cilat_unit, &
         s_cilat_timfg, s_cilat_datim

   EQUIVALENCE(s_cilat_airtfg, hspf_scratch_storage(1))
   EQUIVALENCE(s_cilat_snowfg, hspf_scratch_storage(2))
   EQUIVALENCE(s_cilat_iwatfg, hspf_scratch_storage(3))
   EQUIVALENCE(s_cilat_sldfg, hspf_scratch_storage(4))
   EQUIVALENCE(s_cilat_iwgfg, hspf_scratch_storage(5))
   EQUIVALENCE(s_cilat_iqalfg, hspf_scratch_storage(6))
   EQUIVALENCE(s_cilat_dumz, hspf_scratch_storage(7))
   EQUIVALENCE(s_cilat_pflag, hspf_scratch_storage(14))
   EQUIVALENCE(s_cilat_bflag, hspf_scratch_storage(20))
   EQUIVALENCE(s_cilat_dumy, hspf_scratch_storage(26))
   EQUIVALENCE(s_cilat_pivl, hspf_scratch_storage(38))
   EQUIVALENCE(s_cilat_bivl, hspf_scratch_storage(39))
   EQUIVALENCE(s_cilat_pyrend, hspf_scratch_storage(40))
   EQUIVALENCE(s_cilat_byrend, hspf_scratch_storage(41))
   EQUIVALENCE(s_cilat_imppfg, hspf_scratch_storage(42))
   EQUIVALENCE(s_cilat_impbfg, hspf_scratch_storage(43))
   EQUIVALENCE(s_cilat_uunits, hspf_scratch_storage(44))
   EQUIVALENCE(s_cilat_iunits, hspf_scratch_storage(45))
   EQUIVALENCE(s_cilat_ounits, hspf_scratch_storage(46))
   EQUIVALENCE(s_cilat_punit, hspf_scratch_storage(47))
   EQUIVALENCE(s_cilat_bunit, hspf_scratch_storage(49))
   EQUIVALENCE(s_cilat_messu, hspf_scratch_storage(51))
   EQUIVALENCE(s_cilat_msgfl, hspf_scratch_storage(52))
   EQUIVALENCE(s_cilat_lsno, hspf_scratch_storage(53))
   EQUIVALENCE(s_cilat_lsid, hspf_scratch_storage(54))
   EQUIVALENCE(s_cilat_delt, hspf_scratch_storage(59))
   EQUIVALENCE(s_cilat_delt60, hspf_scratch_storage(60))
   EQUIVALENCE(s_cilat_dumx, hspf_scratch_storage(61))
   EQUIVALENCE(s_cilat_nday, hspf_scratch_storage(62))
   EQUIVALENCE(s_cilat_ndays, hspf_scratch_storage(74))
   EQUIVALENCE(s_cilat_dumw, hspf_scratch_storage(75))
   EQUIVALENCE(s_cilat_hrfg, hspf_scratch_storage(77))
   EQUIVALENCE(s_cilat_dayfg, hspf_scratch_storage(78))
   EQUIVALENCE(s_cilat_stfg, hspf_scratch_storage(79))
   EQUIVALENCE(s_cilat_edayfg, hspf_scratch_storage(80))
   EQUIVALENCE(s_cilat_emonfg, hspf_scratch_storage(81))
   EQUIVALENCE(s_cilat_epyrfg, hspf_scratch_storage(82))
   EQUIVALENCE(s_cilat_ebyrfg, hspf_scratch_storage(83))
   EQUIVALENCE(s_cilat_yr, hspf_scratch_storage(84))
   EQUIVALENCE(s_cilat_mon, hspf_scratch_storage(85))
   EQUIVALENCE(s_cilat_day, hspf_scratch_storage(86))
   EQUIVALENCE(s_cilat_hr, hspf_scratch_storage(87))
   EQUIVALENCE(s_cilat_mIN, hspf_scratch_storage(88))
   EQUIVALENCE(s_cilat_ivl, hspf_scratch_storage(89))
   EQUIVALENCE(s_cilat_ivl1, hspf_scratch_storage(90))
   EQUIVALENCE(s_cilat_pivlno, hspf_scratch_storage(91))
   EQUIVALENCE(s_cilat_bivlno, hspf_scratch_storage(92))
   EQUIVALENCE(s_cilat_nxtmon, hspf_scratch_storage(93))
   EQUIVALENCE(s_cilat_spafp, hspf_scratch_storage(94))
   EQUIVALENCE(s_cilat_spaknd, hspf_scratch_storage(95))
   EQUIVALENCE(s_cilat_spivl, hspf_scratch_storage(96))
   EQUIVALENCE(s_cilat_spopno, hspf_scratch_storage(97))
   EQUIVALENCE(s_cilat_spOUT, hspf_scratch_storage(98))
   EQUIVALENCE(s_cilat_spnund, hspf_scratch_storage(99))
   EQUIVALENCE(s_cilat_dumgen, hspf_scratch_storage(100))
   EQUIVALENCE(s_cilat_gatmp, hspf_scratch_storage(113))
   EQUIVALENCE(s_cilat_preca, hspf_scratch_storage(114))
   EQUIVALENCE(s_cilat_gatfp, hspf_scratch_storage(115))
   EQUIVALENCE(s_cilat_precfp, hspf_scratch_storage(116))
   EQUIVALENCE(s_cilat_lapse, hspf_scratch_storage(117))
   EQUIVALENCE(s_cilat_eldat, hspf_scratch_storage(141))
   EQUIVALENCE(s_cilat_airtmp, hspf_scratch_storage(142))
   EQUIVALENCE(s_cilat_airts, hspf_scratch_storage(143))
   EQUIVALENCE(s_cilat_airtfp, hspf_scratch_storage(144))
   EQUIVALENCE(s_cilat_dumimp, hspf_scratch_storage(145))
   EQUIVALENCE(s_cilat_asvec, s_cilat_airtfg), (s_cilat_unit, s_cilat_uunits), (s_cilat_timfg, &
         s_cilat_hrfg), (s_cilat_datim, s_cilat_yr)

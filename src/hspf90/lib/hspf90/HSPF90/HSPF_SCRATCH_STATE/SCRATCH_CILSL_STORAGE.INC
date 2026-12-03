   ! CILSL.INC
   INTEGER :: s_cilsl_airtfg, s_cilsl_snowfg, s_cilsl_iwatfg, s_cilsl_sldfg, s_cilsl_iwgfg, &
         s_cilsl_iqalfg, s_cilsl_dumz(7), s_cilsl_pflag(6), s_cilsl_bflag(6), s_cilsl_dumy(12), &
         s_cilsl_pivl, s_cilsl_bivl, s_cilsl_pyrend, s_cilsl_byrend, s_cilsl_imppfg, &
         s_cilsl_impbfg, s_cilsl_uunits, s_cilsl_iunits, s_cilsl_ounits, s_cilsl_punit(2), &
         s_cilsl_bunit(2), s_cilsl_messu, s_cilsl_msgfl, s_cilsl_lsno, s_cilsl_lsid(5), &
         s_cilsl_dumx(1), s_cilsl_nday(12), s_cilsl_ndays, s_cilsl_dumw(2), s_cilsl_hrfg, &
         s_cilsl_dayfg, s_cilsl_stfg, s_cilsl_edayfg, s_cilsl_emonfg, s_cilsl_epyrfg, &
         s_cilsl_ebyrfg, s_cilsl_yr, s_cilsl_mon, s_cilsl_day, s_cilsl_hr, s_cilsl_min, &
         s_cilsl_ivl, s_cilsl_ivl1, s_cilsl_pivlno, s_cilsl_bivlno, s_cilsl_nxtmon, &
         s_cilsl_spafp, s_cilsl_spaknd, s_cilsl_spivl, s_cilsl_spopno, s_cilsl_spout, &
         s_cilsl_spnund, s_cilsl_dumgen(13), s_cilsl_precfp, s_cilsl_snocfp, s_cilsl_rnffp, &
         s_cilsl_ssfp, s_cilsl_sofp, s_cilsl_slsdfp, s_cilsl_vasdfg, s_cilsl_vrsdfg, &
         s_cilsl_sdopfg, s_cilsl_drydfg, s_cilsl_sldsfp, s_cilsl_sosdfp
   REAL :: s_cilsl_delt, s_cilsl_delt60, s_cilsl_snif(5), s_cilsl_snocov, s_cilsl_rainf, &
         s_cilsl_surs, s_cilsl_iwcf1(4, 5), s_cilsl_sldif(5), s_cilsl_accsdm(12), &
         s_cilsl_remsdm(12), s_cilsl_keim, s_cilsl_jeim, s_cilsl_slds, s_cilsl_accsdp, &
         s_cilsl_remsdp, s_cilsl_sdcf1(5)
   INTEGER :: s_cilsl_dum1(3), s_cilsl_dum2(28), s_cilsl_dum3(92), s_cilsl_dum4(29), &
         s_cilsl_dum5(40), s_cilsl_dum6(5), s_cilsl_dum7(45), s_cilsl_dum8(12), s_cilsl_dum9, &
         s_cilsl_dum10(13), s_cilsl_dum11(3), s_cilsl_dumimp(17538)
   INTEGER :: s_cilsl_asvec(6), s_cilsl_unit(7), s_cilsl_timfg(6), s_cilsl_datim(5), &
         s_cilsl_sldpm1(3)
   REAL :: s_cilsl_prec, s_cilsl_suro, s_cilsl_slsld, s_cilsl_sosld

   PUBLIC :: &
         s_cilsl_iwatfg, s_cilsl_pflag, s_cilsl_bflag, s_cilsl_uunits, s_cilsl_messu, s_cilsl_msgfl, s_cilsl_lsno, &
         s_cilsl_ndays, s_cilsl_dayfg, s_cilsl_mon, s_cilsl_day, s_cilsl_ivl1, s_cilsl_nxtmon, s_cilsl_precfp, &
         s_cilsl_ssfp, s_cilsl_sofp, s_cilsl_slsdfp, s_cilsl_vasdfg, s_cilsl_vrsdfg, s_cilsl_sdopfg, &
         s_cilsl_drydfg, s_cilsl_sldsfp, s_cilsl_sosdfp, s_cilsl_delt60, s_cilsl_surs, s_cilsl_sldif, &
         s_cilsl_accsdm, s_cilsl_remsdm, s_cilsl_keim, s_cilsl_jeim, s_cilsl_slds, s_cilsl_accsdp, s_cilsl_remsdp, &
         s_cilsl_sdcf1, s_cilsl_datim, s_cilsl_sldpm1, s_cilsl_prec, s_cilsl_suro, s_cilsl_slsld, s_cilsl_sosld

   EQUIVALENCE &
         (s_cilsl_airtfg, hspf_scratch_storage(1)), (s_cilsl_snowfg, hspf_scratch_storage(2)), &
         (s_cilsl_iwatfg, hspf_scratch_storage(3)), (s_cilsl_sldfg, hspf_scratch_storage(4)), &
         (s_cilsl_iwgfg, hspf_scratch_storage(5)), (s_cilsl_iqalfg, hspf_scratch_storage(6)), &
         (s_cilsl_dumz, hspf_scratch_storage(7)), (s_cilsl_pflag, hspf_scratch_storage(14)), &
         (s_cilsl_bflag, hspf_scratch_storage(20)), (s_cilsl_dumy, hspf_scratch_storage(26)), &
         (s_cilsl_pivl, hspf_scratch_storage(38)), (s_cilsl_bivl, hspf_scratch_storage(39)), &
         (s_cilsl_pyrend, hspf_scratch_storage(40)), (s_cilsl_byrend, hspf_scratch_storage(41)), &
         (s_cilsl_imppfg, hspf_scratch_storage(42)), (s_cilsl_impbfg, hspf_scratch_storage(43)), &
         (s_cilsl_uunits, hspf_scratch_storage(44)), (s_cilsl_iunits, hspf_scratch_storage(45)), &
         (s_cilsl_ounits, hspf_scratch_storage(46)), (s_cilsl_punit, hspf_scratch_storage(47)), &
         (s_cilsl_bunit, hspf_scratch_storage(49)), (s_cilsl_messu, hspf_scratch_storage(51)), &
         (s_cilsl_msgfl, hspf_scratch_storage(52)), (s_cilsl_lsno, hspf_scratch_storage(53)), &
         (s_cilsl_lsid, hspf_scratch_storage(54)), (s_cilsl_delt, hspf_scratch_storage(59)), &
         (s_cilsl_delt60, hspf_scratch_storage(60)), (s_cilsl_dumx, hspf_scratch_storage(61)), &
         (s_cilsl_nday, hspf_scratch_storage(62)), (s_cilsl_ndays, hspf_scratch_storage(74)), &
         (s_cilsl_dumw, hspf_scratch_storage(75)), (s_cilsl_hrfg, hspf_scratch_storage(77)), &
         (s_cilsl_dayfg, hspf_scratch_storage(78)), (s_cilsl_stfg, hspf_scratch_storage(79)), &
         (s_cilsl_edayfg, hspf_scratch_storage(80)), (s_cilsl_emonfg, hspf_scratch_storage(81)), &
         (s_cilsl_epyrfg, hspf_scratch_storage(82)), (s_cilsl_ebyrfg, hspf_scratch_storage(83)), &
         (s_cilsl_yr, hspf_scratch_storage(84)), (s_cilsl_mon, hspf_scratch_storage(85)), &
         (s_cilsl_day, hspf_scratch_storage(86)), (s_cilsl_hr, hspf_scratch_storage(87)), &
         (s_cilsl_min, hspf_scratch_storage(88)), (s_cilsl_ivl, hspf_scratch_storage(89)), &
         (s_cilsl_ivl1, hspf_scratch_storage(90)), (s_cilsl_pivlno, hspf_scratch_storage(91)), &
         (s_cilsl_bivlno, hspf_scratch_storage(92)), (s_cilsl_nxtmon, hspf_scratch_storage(93)), &
         (s_cilsl_spafp, hspf_scratch_storage(94)), (s_cilsl_spaknd, hspf_scratch_storage(95)), &
         (s_cilsl_spivl, hspf_scratch_storage(96)), (s_cilsl_spopno, hspf_scratch_storage(97)), &
         (s_cilsl_spout, hspf_scratch_storage(98)), (s_cilsl_spnund, hspf_scratch_storage(99)), &
         (s_cilsl_dumgen, hspf_scratch_storage(100)), (s_cilsl_dum1, hspf_scratch_storage(113)), &
         (s_cilsl_precfp, hspf_scratch_storage(116)), (s_cilsl_dum2, hspf_scratch_storage(117)), &
         (s_cilsl_snif, hspf_scratch_storage(145)), (s_cilsl_dum3, hspf_scratch_storage(150)), &
         (s_cilsl_snocov, hspf_scratch_storage(242)), (s_cilsl_dum4, hspf_scratch_storage(243)), &
         (s_cilsl_snocfp, hspf_scratch_storage(272)), (s_cilsl_dum5, hspf_scratch_storage(273)), &
         (s_cilsl_rainf, hspf_scratch_storage(313)), (s_cilsl_dum6, hspf_scratch_storage(314)), &
         (s_cilsl_rnffp, hspf_scratch_storage(319)), (s_cilsl_dum7, hspf_scratch_storage(320)), &
         (s_cilsl_surs, hspf_scratch_storage(365)), (s_cilsl_dum8, hspf_scratch_storage(366)), &
         (s_cilsl_ssfp, hspf_scratch_storage(378)), (s_cilsl_dum9, hspf_scratch_storage(379)), &
         (s_cilsl_iwcf1, hspf_scratch_storage(380)), (s_cilsl_dum10, hspf_scratch_storage(400)), &
         (s_cilsl_sofp, hspf_scratch_storage(413)), (s_cilsl_dum11, hspf_scratch_storage(414)), &
         (s_cilsl_sldif, hspf_scratch_storage(417)), (s_cilsl_slsdfp, hspf_scratch_storage(422)), &
         (s_cilsl_vasdfg, hspf_scratch_storage(423)), (s_cilsl_vrsdfg, hspf_scratch_storage(424)), &
         (s_cilsl_sdopfg, hspf_scratch_storage(425)), (s_cilsl_accsdm, hspf_scratch_storage(426)), &
         (s_cilsl_remsdm, hspf_scratch_storage(438)), (s_cilsl_keim, hspf_scratch_storage(450)), &
         (s_cilsl_jeim, hspf_scratch_storage(451)), (s_cilsl_drydfg, hspf_scratch_storage(452)), &
         (s_cilsl_slds, hspf_scratch_storage(453)), (s_cilsl_sldsfp, hspf_scratch_storage(454)), &
         (s_cilsl_accsdp, hspf_scratch_storage(455)), (s_cilsl_remsdp, hspf_scratch_storage(456)), &
         (s_cilsl_sdcf1, hspf_scratch_storage(457)), (s_cilsl_sosdfp, hspf_scratch_storage(462)), &
         (s_cilsl_dumimp, hspf_scratch_storage(463))
   EQUIVALENCE(s_cilsl_asvec, s_cilsl_airtfg), (s_cilsl_unit, s_cilsl_uunits), (s_cilsl_timfg, &
         s_cilsl_hrfg), (s_cilsl_datim, s_cilsl_yr), (s_cilsl_prec, s_cilsl_snif), (s_cilsl_suro, &
         s_cilsl_iwcf1(2, 1)), (s_cilsl_slsld, s_cilsl_sldif(1)), (s_cilsl_sldpm1, s_cilsl_vasdfg), &
         (s_cilsl_sosld, s_cilsl_sdcf1(1))

   ! CILIW.INC
   INTEGER :: s_ciliw_airtfg, s_ciliw_snowfg, s_ciliw_iwatfg, s_ciliw_sldfg, s_ciliw_iwgfg, &
         s_ciliw_iqalfg, s_ciliw_dumz(7), s_ciliw_pflag(6), s_ciliw_bflag(6), s_ciliw_dumy(12), &
         s_ciliw_pivl, s_ciliw_bivl, s_ciliw_pyrend, s_ciliw_byrend, s_ciliw_imppfg, &
         s_ciliw_impbfg, s_ciliw_uunits, s_ciliw_iunits, s_ciliw_ounits, s_ciliw_punit(2), &
         s_ciliw_bunit(2), s_ciliw_messu, s_ciliw_msgfl, s_ciliw_lsno, s_ciliw_lsid(5), &
         s_ciliw_dumx(1), s_ciliw_nday(12), s_ciliw_ndays, s_ciliw_dumw(2), s_ciliw_hrfg, &
         s_ciliw_dayfg, s_ciliw_stfg, s_ciliw_edayfg, s_ciliw_emonfg, s_ciliw_epyrfg, &
         s_ciliw_ebyrfg, s_ciliw_yr, s_ciliw_mon, s_ciliw_day, s_ciliw_hr, s_ciliw_min, &
         s_ciliw_ivl, s_ciliw_ivl1, s_ciliw_pivlno, s_ciliw_bivlno, s_ciliw_nxtmon, &
         s_ciliw_spafp, s_ciliw_spaknd, s_ciliw_spivl, s_ciliw_spopno, s_ciliw_spout, &
         s_ciliw_spnund, s_ciliw_dumgen(13), s_ciliw_precfp, s_ciliw_airtfp, s_ciliw_icefg, &
         s_ciliw_pifp, s_ciliw_snocfp, s_ciliw_wyfp, s_ciliw_rnffp, s_ciliw_slifp, &
         s_ciliw_petifp, s_ciliw_csnofg, s_ciliw_rtopfg, s_ciliw_vrsfg, s_ciliw_vnnfg, &
         s_ciliw_rtlifg, s_ciliw_smsfg, s_ciliw_fsmsfg, s_ciliw_iwwcnt(1), s_ciliw_impsfp, &
         s_ciliw_retsfp, s_ciliw_ssfp, s_ciliw_petafp, s_ciliw_supyfp, s_ciliw_sofp, &
         s_ciliw_petfp, s_ciliw_ievfp, s_ciliw_surifp
   REAL :: s_ciliw_delt, s_ciliw_delt60, s_ciliw_airtmp, s_ciliw_snif(5), s_ciliw_packi, &
         s_ciliw_snocov, s_ciliw_sncf1(5, 5), s_ciliw_rainf, s_ciliw_iwif(5), s_ciliw_petinp, &
         s_ciliw_lsur, s_ciliw_slsur, s_ciliw_petmax, s_ciliw_petmin, s_ciliw_retscm(12), &
         s_ciliw_nsurm(12), s_ciliw_rets, s_ciliw_surs, s_ciliw_iwst2, s_ciliw_iwst3(5), &
         s_ciliw_retsc, s_ciliw_nsur, s_ciliw_src, s_ciliw_dec, s_ciliw_iwcf1(4, 5), &
         s_ciliw_iwcf2(2, 5), s_ciliw_reto, s_ciliw_suri
   INTEGER :: s_ciliw_dum1(3), s_ciliw_dum2(25), s_ciliw_dum3, s_ciliw_dum4(7), s_ciliw_dum5(77), &
         s_ciliw_dum6(6), s_ciliw_dum7(22), s_ciliw_dum8(6), s_ciliw_dum9(5), s_ciliw_dum10(10), &
         s_ciliw_dum11(3), s_ciliw_dum12, s_ciliw_dumimp(17584)
   INTEGER :: s_ciliw_asvec(6), s_ciliw_unit(7), s_ciliw_timfg(6), s_ciliw_datim(5), &
         s_ciliw_iwpm1(5)
   REAL :: s_ciliw_prec, s_ciliw_wyield, s_ciliw_surli, s_ciliw_iwpm2(2), s_ciliw_iwpm3(2), &
         s_ciliw_iwst1(2), s_ciliw_imps, s_ciliw_supy, s_ciliw_suro, s_ciliw_pet, s_ciliw_impev, &
         s_ciliw_watin, s_ciliw_watdif

   PUBLIC :: &
         s_ciliw_airtfg, s_ciliw_snowfg, s_ciliw_pflag, s_ciliw_bflag, s_ciliw_uunits, s_ciliw_messu, &
         s_ciliw_msgfl, s_ciliw_lsno, s_ciliw_ndays, s_ciliw_hrfg, s_ciliw_dayfg, s_ciliw_mon, s_ciliw_day, &
         s_ciliw_ivl1, s_ciliw_nxtmon, s_ciliw_precfp, s_ciliw_airtfp, s_ciliw_snocfp, s_ciliw_wyfp, s_ciliw_rnffp, &
         s_ciliw_slifp, s_ciliw_petifp, s_ciliw_csnofg, s_ciliw_rtopfg, s_ciliw_vrsfg, s_ciliw_vnnfg, &
         s_ciliw_rtlifg, s_ciliw_smsfg, s_ciliw_fsmsfg, s_ciliw_iwwcnt, s_ciliw_impsfp, s_ciliw_retsfp, &
         s_ciliw_ssfp, s_ciliw_petafp, s_ciliw_supyfp, s_ciliw_sofp, s_ciliw_petfp, s_ciliw_ievfp, s_ciliw_surifp, &
         s_ciliw_delt60, s_ciliw_airtmp, s_ciliw_snocov, s_ciliw_rainf, s_ciliw_iwif, s_ciliw_petinp, s_ciliw_lsur, &
         s_ciliw_slsur, s_ciliw_petmax, s_ciliw_petmin, s_ciliw_retscm, s_ciliw_nsurm, s_ciliw_rets, s_ciliw_surs, &
         s_ciliw_iwst2, s_ciliw_iwst3, s_ciliw_retsc, s_ciliw_nsur, s_ciliw_src, s_ciliw_dec, s_ciliw_iwcf1, &
         s_ciliw_iwcf2, s_ciliw_reto, s_ciliw_suri, s_ciliw_datim, s_ciliw_iwpm1, s_ciliw_prec, s_ciliw_wyield, &
         s_ciliw_surli, s_ciliw_iwpm3, s_ciliw_iwst1, s_ciliw_imps, s_ciliw_supy, s_ciliw_suro, s_ciliw_pet, &
         s_ciliw_impev, s_ciliw_watin, s_ciliw_watdif

   EQUIVALENCE &
         (s_ciliw_airtfg, hspf_scratch_storage(1)), (s_ciliw_snowfg, hspf_scratch_storage(2)), &
         (s_ciliw_iwatfg, hspf_scratch_storage(3)), (s_ciliw_sldfg, hspf_scratch_storage(4)), &
         (s_ciliw_iwgfg, hspf_scratch_storage(5)), (s_ciliw_iqalfg, hspf_scratch_storage(6)), &
         (s_ciliw_dumz, hspf_scratch_storage(7)), (s_ciliw_pflag, hspf_scratch_storage(14)), &
         (s_ciliw_bflag, hspf_scratch_storage(20)), (s_ciliw_dumy, hspf_scratch_storage(26)), &
         (s_ciliw_pivl, hspf_scratch_storage(38)), (s_ciliw_bivl, hspf_scratch_storage(39)), &
         (s_ciliw_pyrend, hspf_scratch_storage(40)), (s_ciliw_byrend, hspf_scratch_storage(41)), &
         (s_ciliw_imppfg, hspf_scratch_storage(42)), (s_ciliw_impbfg, hspf_scratch_storage(43)), &
         (s_ciliw_uunits, hspf_scratch_storage(44)), (s_ciliw_iunits, hspf_scratch_storage(45)), &
         (s_ciliw_ounits, hspf_scratch_storage(46)), (s_ciliw_punit, hspf_scratch_storage(47)), &
         (s_ciliw_bunit, hspf_scratch_storage(49)), (s_ciliw_messu, hspf_scratch_storage(51)), &
         (s_ciliw_msgfl, hspf_scratch_storage(52)), (s_ciliw_lsno, hspf_scratch_storage(53)), &
         (s_ciliw_lsid, hspf_scratch_storage(54)), (s_ciliw_delt, hspf_scratch_storage(59)), &
         (s_ciliw_delt60, hspf_scratch_storage(60)), (s_ciliw_dumx, hspf_scratch_storage(61)), &
         (s_ciliw_nday, hspf_scratch_storage(62)), (s_ciliw_ndays, hspf_scratch_storage(74)), &
         (s_ciliw_dumw, hspf_scratch_storage(75)), (s_ciliw_hrfg, hspf_scratch_storage(77)), &
         (s_ciliw_dayfg, hspf_scratch_storage(78)), (s_ciliw_stfg, hspf_scratch_storage(79)), &
         (s_ciliw_edayfg, hspf_scratch_storage(80)), (s_ciliw_emonfg, hspf_scratch_storage(81)), &
         (s_ciliw_epyrfg, hspf_scratch_storage(82)), (s_ciliw_ebyrfg, hspf_scratch_storage(83)), &
         (s_ciliw_yr, hspf_scratch_storage(84)), (s_ciliw_mon, hspf_scratch_storage(85)), &
         (s_ciliw_day, hspf_scratch_storage(86)), (s_ciliw_hr, hspf_scratch_storage(87)), &
         (s_ciliw_min, hspf_scratch_storage(88)), (s_ciliw_ivl, hspf_scratch_storage(89)), &
         (s_ciliw_ivl1, hspf_scratch_storage(90)), (s_ciliw_pivlno, hspf_scratch_storage(91)), &
         (s_ciliw_bivlno, hspf_scratch_storage(92)), (s_ciliw_nxtmon, hspf_scratch_storage(93)), &
         (s_ciliw_spafp, hspf_scratch_storage(94)), (s_ciliw_spaknd, hspf_scratch_storage(95)), &
         (s_ciliw_spivl, hspf_scratch_storage(96)), (s_ciliw_spopno, hspf_scratch_storage(97)), &
         (s_ciliw_spout, hspf_scratch_storage(98)), (s_ciliw_spnund, hspf_scratch_storage(99)), &
         (s_ciliw_dumgen, hspf_scratch_storage(100)), (s_ciliw_dum1, hspf_scratch_storage(113)), &
         (s_ciliw_precfp, hspf_scratch_storage(116)), (s_ciliw_dum2, hspf_scratch_storage(117)), &
         (s_ciliw_airtmp, hspf_scratch_storage(142)), (s_ciliw_dum3, hspf_scratch_storage(143)), &
         (s_ciliw_airtfp, hspf_scratch_storage(144)), (s_ciliw_snif, hspf_scratch_storage(145)), &
         (s_ciliw_dum4, hspf_scratch_storage(150)), (s_ciliw_icefg, hspf_scratch_storage(157)), &
         (s_ciliw_dum5, hspf_scratch_storage(158)), (s_ciliw_packi, hspf_scratch_storage(235)), &
         (s_ciliw_dum6, hspf_scratch_storage(236)), (s_ciliw_snocov, hspf_scratch_storage(242)), &
         (s_ciliw_dum7, hspf_scratch_storage(243)), (s_ciliw_pifp, hspf_scratch_storage(265)), &
         (s_ciliw_dum8, hspf_scratch_storage(266)), (s_ciliw_snocfp, hspf_scratch_storage(272)), &
         (s_ciliw_dum9, hspf_scratch_storage(273)), (s_ciliw_sncf1, hspf_scratch_storage(278)), &
         (s_ciliw_dum10, hspf_scratch_storage(303)), (s_ciliw_rainf, hspf_scratch_storage(313)), &
         (s_ciliw_dum11, hspf_scratch_storage(314)), (s_ciliw_wyfp, hspf_scratch_storage(317)), &
         (s_ciliw_dum12, hspf_scratch_storage(318)), (s_ciliw_rnffp, hspf_scratch_storage(319)), &
         (s_ciliw_iwif, hspf_scratch_storage(320)), (s_ciliw_petinp, hspf_scratch_storage(325)), &
         (s_ciliw_slifp, hspf_scratch_storage(326)), (s_ciliw_petifp, hspf_scratch_storage(327)), &
         (s_ciliw_csnofg, hspf_scratch_storage(328)), (s_ciliw_rtopfg, hspf_scratch_storage(329)), &
         (s_ciliw_vrsfg, hspf_scratch_storage(330)), (s_ciliw_vnnfg, hspf_scratch_storage(331)), &
         (s_ciliw_rtlifg, hspf_scratch_storage(332)), (s_ciliw_lsur, hspf_scratch_storage(333)), &
         (s_ciliw_slsur, hspf_scratch_storage(334)), (s_ciliw_petmax, hspf_scratch_storage(335)), &
         (s_ciliw_petmin, hspf_scratch_storage(336)), (s_ciliw_retscm, hspf_scratch_storage(337)), &
         (s_ciliw_nsurm, hspf_scratch_storage(349)), (s_ciliw_smsfg, hspf_scratch_storage(361)), &
         (s_ciliw_fsmsfg, hspf_scratch_storage(362)), (s_ciliw_iwwcnt, hspf_scratch_storage(363)), &
         (s_ciliw_rets, hspf_scratch_storage(364)), (s_ciliw_surs, hspf_scratch_storage(365)), &
         (s_ciliw_iwst2, hspf_scratch_storage(366)), (s_ciliw_iwst3, hspf_scratch_storage(367)), &
         (s_ciliw_retsc, hspf_scratch_storage(372)), (s_ciliw_nsur, hspf_scratch_storage(373)), &
         (s_ciliw_src, hspf_scratch_storage(374)), (s_ciliw_dec, hspf_scratch_storage(375)), &
         (s_ciliw_impsfp, hspf_scratch_storage(376)), (s_ciliw_retsfp, hspf_scratch_storage(377)), &
         (s_ciliw_ssfp, hspf_scratch_storage(378)), (s_ciliw_petafp, hspf_scratch_storage(379)), &
         (s_ciliw_iwcf1, hspf_scratch_storage(380)), (s_ciliw_iwcf2, hspf_scratch_storage(400)), &
         (s_ciliw_reto, hspf_scratch_storage(410)), (s_ciliw_suri, hspf_scratch_storage(411)), &
         (s_ciliw_supyfp, hspf_scratch_storage(412)), (s_ciliw_sofp, hspf_scratch_storage(413)), &
         (s_ciliw_petfp, hspf_scratch_storage(414)), (s_ciliw_ievfp, hspf_scratch_storage(415)), &
         (s_ciliw_surifp, hspf_scratch_storage(416)), (s_ciliw_dumimp, hspf_scratch_storage(417))
   EQUIVALENCE(s_ciliw_asvec, s_ciliw_airtfg), (s_ciliw_unit, s_ciliw_uunits), (s_ciliw_timfg, &
         s_ciliw_hrfg), (s_ciliw_datim, s_ciliw_yr), (s_ciliw_prec, s_ciliw_snif), (s_ciliw_wyield, &
         s_ciliw_sncf1(4, 1)), (s_ciliw_surli, s_ciliw_iwif(1)), (s_ciliw_iwpm1, s_ciliw_csnofg), (&
         s_ciliw_iwpm2, s_ciliw_lsur), (s_ciliw_iwpm3, s_ciliw_petmax), (s_ciliw_iwst1, &
         s_ciliw_rets), (s_ciliw_imps, s_ciliw_iwst3), (s_ciliw_supy, s_ciliw_iwcf1(1, 1)), (&
         s_ciliw_suro, &
         s_ciliw_iwcf1(2, 1)), (s_ciliw_pet, s_ciliw_iwcf1(3, 1)), (s_ciliw_impev, &
         s_ciliw_iwcf1(4, 1)), (s_ciliw_watin, s_ciliw_iwcf2(1, 1)), (s_ciliw_watdif, s_ciliw_iwcf2&
         (2, 1))

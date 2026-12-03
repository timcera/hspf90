   ! CILIG.INC
   INTEGER :: s_cilig_airtfg, s_cilig_snowfg, s_cilig_iwatfg, s_cilig_sldfg, s_cilig_iwgfg, &
         s_cilig_iqalfg, s_cilig_dumz(7), s_cilig_pflag(6), s_cilig_bflag(6), s_cilig_dumy(12), &
         s_cilig_pivl, s_cilig_bivl, s_cilig_pyrend, s_cilig_byrend, s_cilig_imppfg, &
         s_cilig_impbfg, s_cilig_uunits, s_cilig_iunits, s_cilig_ounits, s_cilig_punit(2), &
         s_cilig_bunit(2), s_cilig_messu, s_cilig_msgfl, s_cilig_lsno, s_cilig_lsid(5), &
         s_cilig_dumx(1), s_cilig_nday(12), s_cilig_ndays, s_cilig_dumw(2), s_cilig_hrfg, &
         s_cilig_dayfg, s_cilig_stfg, s_cilig_edayfg, s_cilig_emonfg, s_cilig_epyrfg, &
         s_cilig_ebyrfg, s_cilig_yr, s_cilig_mon, s_cilig_day, s_cilig_hr, s_cilig_min, &
         s_cilig_ivl, s_cilig_ivl1, s_cilig_pivlno, s_cilig_bivlno, s_cilig_nxtmon, &
         s_cilig_spafp, s_cilig_spaknd, s_cilig_spivl, s_cilig_spopno, s_cilig_spout, &
         s_cilig_spnund, s_cilig_dumgen(13), s_cilig_airtfp, s_cilig_wyfp, s_cilig_slifp, &
         s_cilig_csnofg, s_cilig_sofp, s_cilig_slitfp, s_cilig_sldofp, s_cilig_slcofp, &
         s_cilig_wtfvfg, s_cilig_sotfp, s_cilig_sodofp, s_cilig_socdfp, s_cilig_sohtfp, &
         s_cilig_sodomx, s_cilig_socdmx
   REAL :: s_cilig_delt, s_cilig_delt60, s_cilig_airtmp, s_cilig_sncf1(5, 5), s_cilig_iwif(5), &
         s_cilig_iwcf1(4, 5), s_cilig_slitmp, s_cilig_slidox, s_cilig_slico2, s_cilig_elevgc, &
         s_cilig_awtfm(12), s_cilig_bwtfm(12), s_cilig_lifac(2), s_cilig_airtc, s_cilig_sotmp, &
         s_cilig_sodox, s_cilig_soco2, s_cilig_awtf, s_cilig_bwtf, s_cilig_igcf1(3, 5)
   INTEGER :: s_cilig_dum1(29), s_cilig_dum2, s_cilig_dum3(133), s_cilig_dum4(14), s_cilig_dum5(2), &
         s_cilig_dum6, s_cilig_dum7, s_cilig_dum8(51), s_cilig_dum9(13), s_cilig_dum10(49), &
         s_cilig_dumimp(17477)
   INTEGER :: s_cilig_asvec(6), s_cilig_unit(7), s_cilig_timfg(6), s_cilig_datim(5), &
         s_cilig_igst1x(3), s_cilig_igcf1x(3)
   REAL :: s_cilig_wyield, s_cilig_surli, s_cilig_suro, s_cilig_igst1(3), s_cilig_soht, &
         s_cilig_sodoxm, s_cilig_soco2m

   PUBLIC :: &
         s_cilig_airtfg, s_cilig_snowfg, s_cilig_iwatfg, s_cilig_pflag, s_cilig_bflag, s_cilig_uunits, &
         s_cilig_messu, s_cilig_msgfl, s_cilig_lsno, s_cilig_ndays, s_cilig_dayfg, s_cilig_mon, s_cilig_day, &
         s_cilig_ivl1, s_cilig_nxtmon, s_cilig_airtfp, s_cilig_wyfp, s_cilig_slifp, s_cilig_csnofg, s_cilig_sofp, &
         s_cilig_slitfp, s_cilig_sldofp, s_cilig_slcofp, s_cilig_wtfvfg, s_cilig_sotfp, s_cilig_sodofp, &
         s_cilig_socdfp, s_cilig_sohtfp, s_cilig_sodomx, s_cilig_socdmx, s_cilig_airtmp, s_cilig_slitmp, &
         s_cilig_slidox, s_cilig_slico2, s_cilig_elevgc, s_cilig_awtfm, s_cilig_bwtfm, s_cilig_lifac, &
         s_cilig_airtc, s_cilig_sotmp, s_cilig_sodox, s_cilig_soco2, s_cilig_awtf, s_cilig_bwtf, s_cilig_igcf1, &
         s_cilig_datim, s_cilig_wyield, s_cilig_surli, s_cilig_suro, s_cilig_igst1, s_cilig_soht, s_cilig_sodoxm, &
         s_cilig_soco2m

   EQUIVALENCE &
         (s_cilig_airtfg, hspf_scratch_storage(1)), (s_cilig_snowfg, hspf_scratch_storage(2)), &
         (s_cilig_iwatfg, hspf_scratch_storage(3)), (s_cilig_sldfg, hspf_scratch_storage(4)), &
         (s_cilig_iwgfg, hspf_scratch_storage(5)), (s_cilig_iqalfg, hspf_scratch_storage(6)), &
         (s_cilig_dumz, hspf_scratch_storage(7)), (s_cilig_pflag, hspf_scratch_storage(14)), &
         (s_cilig_bflag, hspf_scratch_storage(20)), (s_cilig_dumy, hspf_scratch_storage(26)), &
         (s_cilig_pivl, hspf_scratch_storage(38)), (s_cilig_bivl, hspf_scratch_storage(39)), &
         (s_cilig_pyrend, hspf_scratch_storage(40)), (s_cilig_byrend, hspf_scratch_storage(41)), &
         (s_cilig_imppfg, hspf_scratch_storage(42)), (s_cilig_impbfg, hspf_scratch_storage(43)), &
         (s_cilig_uunits, hspf_scratch_storage(44)), (s_cilig_iunits, hspf_scratch_storage(45)), &
         (s_cilig_ounits, hspf_scratch_storage(46)), (s_cilig_punit, hspf_scratch_storage(47)), &
         (s_cilig_bunit, hspf_scratch_storage(49)), (s_cilig_messu, hspf_scratch_storage(51)), &
         (s_cilig_msgfl, hspf_scratch_storage(52)), (s_cilig_lsno, hspf_scratch_storage(53)), &
         (s_cilig_lsid, hspf_scratch_storage(54)), (s_cilig_delt, hspf_scratch_storage(59)), &
         (s_cilig_delt60, hspf_scratch_storage(60)), (s_cilig_dumx, hspf_scratch_storage(61)), &
         (s_cilig_nday, hspf_scratch_storage(62)), (s_cilig_ndays, hspf_scratch_storage(74)), &
         (s_cilig_dumw, hspf_scratch_storage(75)), (s_cilig_hrfg, hspf_scratch_storage(77)), &
         (s_cilig_dayfg, hspf_scratch_storage(78)), (s_cilig_stfg, hspf_scratch_storage(79)), &
         (s_cilig_edayfg, hspf_scratch_storage(80)), (s_cilig_emonfg, hspf_scratch_storage(81)), &
         (s_cilig_epyrfg, hspf_scratch_storage(82)), (s_cilig_ebyrfg, hspf_scratch_storage(83)), &
         (s_cilig_yr, hspf_scratch_storage(84)), (s_cilig_mon, hspf_scratch_storage(85)), &
         (s_cilig_day, hspf_scratch_storage(86)), (s_cilig_hr, hspf_scratch_storage(87)), &
         (s_cilig_min, hspf_scratch_storage(88)), (s_cilig_ivl, hspf_scratch_storage(89)), &
         (s_cilig_ivl1, hspf_scratch_storage(90)), (s_cilig_pivlno, hspf_scratch_storage(91)), &
         (s_cilig_bivlno, hspf_scratch_storage(92)), (s_cilig_nxtmon, hspf_scratch_storage(93)), &
         (s_cilig_spafp, hspf_scratch_storage(94)), (s_cilig_spaknd, hspf_scratch_storage(95)), &
         (s_cilig_spivl, hspf_scratch_storage(96)), (s_cilig_spopno, hspf_scratch_storage(97)), &
         (s_cilig_spout, hspf_scratch_storage(98)), (s_cilig_spnund, hspf_scratch_storage(99)), &
         (s_cilig_dumgen, hspf_scratch_storage(100)), (s_cilig_dum1, hspf_scratch_storage(113)), &
         (s_cilig_airtmp, hspf_scratch_storage(142)), (s_cilig_dum2, hspf_scratch_storage(143)), &
         (s_cilig_airtfp, hspf_scratch_storage(144)), (s_cilig_dum3, hspf_scratch_storage(145)), &
         (s_cilig_sncf1, hspf_scratch_storage(278)), (s_cilig_dum4, hspf_scratch_storage(303)), &
         (s_cilig_wyfp, hspf_scratch_storage(317)), (s_cilig_dum5, hspf_scratch_storage(318)), &
         (s_cilig_iwif, hspf_scratch_storage(320)), (s_cilig_dum6, hspf_scratch_storage(325)), &
         (s_cilig_slifp, hspf_scratch_storage(326)), (s_cilig_dum7, hspf_scratch_storage(327)), &
         (s_cilig_csnofg, hspf_scratch_storage(328)), (s_cilig_dum8, hspf_scratch_storage(329)), &
         (s_cilig_iwcf1, hspf_scratch_storage(380)), (s_cilig_dum9, hspf_scratch_storage(400)), &
         (s_cilig_sofp, hspf_scratch_storage(413)), (s_cilig_dum10, hspf_scratch_storage(414)), &
         (s_cilig_slitmp, hspf_scratch_storage(463)), (s_cilig_slidox, hspf_scratch_storage(464)), &
         (s_cilig_slico2, hspf_scratch_storage(465)), (s_cilig_slitfp, hspf_scratch_storage(466)), &
         (s_cilig_sldofp, hspf_scratch_storage(467)), (s_cilig_slcofp, hspf_scratch_storage(468)), &
         (s_cilig_wtfvfg, hspf_scratch_storage(469)), (s_cilig_elevgc, hspf_scratch_storage(470)), &
         (s_cilig_awtfm, hspf_scratch_storage(471)), (s_cilig_bwtfm, hspf_scratch_storage(483)), &
         (s_cilig_lifac, hspf_scratch_storage(495)), (s_cilig_airtc, hspf_scratch_storage(497)), &
         (s_cilig_sotmp, hspf_scratch_storage(498)), (s_cilig_sodox, hspf_scratch_storage(499)), &
         (s_cilig_soco2, hspf_scratch_storage(500)), (s_cilig_sotfp, hspf_scratch_storage(501)), &
         (s_cilig_sodofp, hspf_scratch_storage(502)), (s_cilig_socdfp, hspf_scratch_storage(503)), &
         (s_cilig_awtf, hspf_scratch_storage(504)), (s_cilig_bwtf, hspf_scratch_storage(505)), &
         (s_cilig_igcf1, hspf_scratch_storage(506)), (s_cilig_sohtfp, hspf_scratch_storage(521)), &
         (s_cilig_sodomx, hspf_scratch_storage(522)), (s_cilig_socdmx, hspf_scratch_storage(523)), &
         (s_cilig_dumimp, hspf_scratch_storage(524))
   EQUIVALENCE(s_cilig_asvec, s_cilig_airtfg), (s_cilig_unit, s_cilig_uunits), (s_cilig_timfg, &
         s_cilig_hrfg), (s_cilig_datim, s_cilig_yr), (s_cilig_wyield, s_cilig_sncf1(4, 1)), (&
         s_cilig_surli, &
         s_cilig_iwif(1)), (s_cilig_suro, s_cilig_iwcf1(2, 1)), (s_cilig_igst1, &
         s_cilig_sotmp), (s_cilig_igst1x, s_cilig_sotfp), (s_cilig_soht, s_cilig_igcf1(1, 1)), (&
         s_cilig_sodoxm, s_cilig_igcf1(2, 1)), (s_cilig_soco2m, s_cilig_igcf1(3, 1)), (&
         s_cilig_igcf1x, &
         s_cilig_sohtfp)

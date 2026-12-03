   ! CPLTG.INC
   INTEGER :: s_cpltg_plotfl, s_cpltg_npt, s_cpltg_nmn, s_cpltg_lablfg, s_cpltg_pyrend, &
         s_cpltg_ncurv, s_cpltg_typefg, s_cpltg_messu, s_cpltg_msgfl, s_cpltg_pltno, s_cpltg_spafp, &
         s_cpltg_spaknd, s_cpltg_spivl, s_cpltg_spopno, s_cpltg_spout, s_cpltg_spnund, &
         s_cpltg_duma(12), &
         s_cpltg_uunits, s_cpltg_title(10), s_cpltg_ylabl(5), s_cpltg_cuvdat(9, 99), &
         s_cpltg_nday(12), s_cpltg_pivl, s_cpltg_yr, s_cpltg_mon, s_cpltg_day, s_cpltg_hr, &
         s_cpltg_min, s_cpltg_ivl, s_cpltg_ivl1, s_cpltg_ndays, s_cpltg_pivlno, s_cpltg_stfg, &
         s_cpltg_pltflg, s_cpltg_ptfp(20), s_cpltg_mnfp(99), s_cpltg_pivltm, s_cpltg_currec
   REAL :: s_cpltg_ymin, s_cpltg_ymax, s_cpltg_ivlin, s_cpltg_thresh, s_cpltg_delt, &
         s_cpltg_val(99)
   INTEGER :: s_cpltg_dumplt(16816)
   INTEGER :: s_cpltg_asvec(1), s_cpltg_pltinf(7), s_cpltg_code(1), s_cpltg_glabl(15), &
         s_cpltg_datim(5)
   REAL :: s_cpltg_scale(4)

   PUBLIC :: &
         s_cpltg_plotfl, s_cpltg_npt, s_cpltg_nmn, s_cpltg_lablfg, s_cpltg_pyrend, s_cpltg_ncurv, s_cpltg_typefg, &
         s_cpltg_messu, s_cpltg_msgfl, s_cpltg_pltno, s_cpltg_spafp, s_cpltg_spaknd, s_cpltg_spivl, s_cpltg_spopno, &
         s_cpltg_spout, s_cpltg_spnund, s_cpltg_uunits, s_cpltg_title, s_cpltg_ylabl, s_cpltg_cuvdat, s_cpltg_nday, &
         s_cpltg_pivl, s_cpltg_yr, s_cpltg_mon, s_cpltg_ivl, s_cpltg_ivl1, s_cpltg_ndays, s_cpltg_pivlno, &
         s_cpltg_stfg, s_cpltg_pltflg, s_cpltg_ptfp, s_cpltg_mnfp, s_cpltg_pivltm, s_cpltg_currec, s_cpltg_ymin, &
         s_cpltg_ymax, s_cpltg_ivlin, s_cpltg_thresh, s_cpltg_delt, s_cpltg_val, s_cpltg_pltinf, s_cpltg_code, &
         s_cpltg_glabl, s_cpltg_datim, s_cpltg_scale

   EQUIVALENCE &
         (s_cpltg_plotfl, hspf_scratch_storage(1)), (s_cpltg_npt, hspf_scratch_storage(2)), &
         (s_cpltg_nmn, hspf_scratch_storage(3)), (s_cpltg_lablfg, hspf_scratch_storage(4)), &
         (s_cpltg_pyrend, hspf_scratch_storage(5)), (s_cpltg_ncurv, hspf_scratch_storage(6)), &
         (s_cpltg_typefg, hspf_scratch_storage(7)), (s_cpltg_messu, hspf_scratch_storage(8)), &
         (s_cpltg_msgfl, hspf_scratch_storage(9)), (s_cpltg_pltno, hspf_scratch_storage(10)), &
         (s_cpltg_spafp, hspf_scratch_storage(11)), (s_cpltg_spaknd, hspf_scratch_storage(12)), &
         (s_cpltg_spivl, hspf_scratch_storage(13)), (s_cpltg_spopno, hspf_scratch_storage(14)), &
         (s_cpltg_spout, hspf_scratch_storage(15)), (s_cpltg_spnund, hspf_scratch_storage(16)), &
         (s_cpltg_duma, hspf_scratch_storage(17)), (s_cpltg_uunits, hspf_scratch_storage(29)), &
         (s_cpltg_title, hspf_scratch_storage(30)), (s_cpltg_ylabl, hspf_scratch_storage(40)), &
         (s_cpltg_ymin, hspf_scratch_storage(45)), (s_cpltg_ymax, hspf_scratch_storage(46)), &
         (s_cpltg_ivlin, hspf_scratch_storage(47)), (s_cpltg_thresh, hspf_scratch_storage(48)), &
         (s_cpltg_cuvdat, hspf_scratch_storage(49)), (s_cpltg_delt, hspf_scratch_storage(940)), &
         (s_cpltg_nday, hspf_scratch_storage(941)), (s_cpltg_pivl, hspf_scratch_storage(953)), &
         (s_cpltg_val, hspf_scratch_storage(954)), (s_cpltg_yr, hspf_scratch_storage(1053)), &
         (s_cpltg_mon, hspf_scratch_storage(1054)), (s_cpltg_day, hspf_scratch_storage(1055)), &
         (s_cpltg_hr, hspf_scratch_storage(1056)), (s_cpltg_min, hspf_scratch_storage(1057)), &
         (s_cpltg_ivl, hspf_scratch_storage(1058)), (s_cpltg_ivl1, hspf_scratch_storage(1059)), &
         (s_cpltg_ndays, hspf_scratch_storage(1060)), (s_cpltg_pivlno, hspf_scratch_storage(1061)), &
         (s_cpltg_stfg, hspf_scratch_storage(1062)), (s_cpltg_pltflg, hspf_scratch_storage(1063)), &
         (s_cpltg_ptfp, hspf_scratch_storage(1064)), (s_cpltg_mnfp, hspf_scratch_storage(1084)), &
         (s_cpltg_pivltm, hspf_scratch_storage(1183)), (s_cpltg_currec, hspf_scratch_storage(1184))&
         , &
         (s_cpltg_dumplt, hspf_scratch_storage(1185))
   EQUIVALENCE(s_cpltg_asvec, s_cpltg_plotfl), (s_cpltg_pltinf, s_cpltg_plotfl), (s_cpltg_code, &
         s_cpltg_title(1)), (s_cpltg_glabl, s_cpltg_title(1)), (s_cpltg_scale, s_cpltg_ymin), (&
         s_cpltg_datim, &
         s_cpltg_yr)

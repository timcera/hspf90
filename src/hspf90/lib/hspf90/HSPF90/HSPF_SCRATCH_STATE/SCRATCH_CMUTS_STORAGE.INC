   ! CMUTS.INC
   INTEGER :: s_cmuts_mutfl, s_cmuts_npt, s_cmuts_nmn, s_cmuts_nlines, s_cmuts_missfg, &
         s_cmuts_ncurv, s_cmuts_messu, s_cmuts_msgfl, s_cmuts_mutno, s_cmuts_duma(18), &
         s_cmuts_uunits, s_cmuts_pivl, s_cmuts_nday(12), s_cmuts_yr, s_cmuts_mon, s_cmuts_day, &
         s_cmuts_hr, s_cmuts_min, s_cmuts_ivl, s_cmuts_ivl1, s_cmuts_ndays, s_cmuts_pivlno, &
         s_cmuts_stfg, s_cmuts_ptfp(20), s_cmuts_mnfp(20)
   REAL :: s_cmuts_filval, s_cmuts_delt, s_cmuts_val(20)
   INTEGER :: s_cmuts_dummut(17887)
   INTEGER :: s_cmuts_asvec(1), s_cmuts_mutinf(5), s_cmuts_datim(5)

   PUBLIC :: &
         s_cmuts_mutfl, s_cmuts_npt, s_cmuts_nmn, s_cmuts_nlines, s_cmuts_missfg, s_cmuts_ncurv, s_cmuts_messu, &
         s_cmuts_msgfl, s_cmuts_mutno, s_cmuts_uunits, s_cmuts_pivl, s_cmuts_nday, s_cmuts_yr, s_cmuts_mon, &
         s_cmuts_ivl, s_cmuts_ivl1, s_cmuts_ndays, s_cmuts_pivlno, s_cmuts_stfg, s_cmuts_ptfp, s_cmuts_mnfp, &
         s_cmuts_filval, s_cmuts_delt, s_cmuts_val, s_cmuts_mutinf, s_cmuts_datim

   EQUIVALENCE &
         (s_cmuts_mutfl, hspf_scratch_storage(1)), (s_cmuts_npt, hspf_scratch_storage(2)), &
         (s_cmuts_nmn, hspf_scratch_storage(3)), (s_cmuts_nlines, hspf_scratch_storage(4)), &
         (s_cmuts_missfg, hspf_scratch_storage(5)), (s_cmuts_ncurv, hspf_scratch_storage(6)), &
         (s_cmuts_messu, hspf_scratch_storage(7)), (s_cmuts_msgfl, hspf_scratch_storage(8)), &
         (s_cmuts_mutno, hspf_scratch_storage(9)), (s_cmuts_filval, hspf_scratch_storage(10)), &
         (s_cmuts_duma, hspf_scratch_storage(11)), (s_cmuts_uunits, hspf_scratch_storage(29)), &
         (s_cmuts_pivl, hspf_scratch_storage(30)), (s_cmuts_delt, hspf_scratch_storage(31)), &
         (s_cmuts_nday, hspf_scratch_storage(32)), (s_cmuts_yr, hspf_scratch_storage(44)), &
         (s_cmuts_mon, hspf_scratch_storage(45)), (s_cmuts_day, hspf_scratch_storage(46)), &
         (s_cmuts_hr, hspf_scratch_storage(47)), (s_cmuts_min, hspf_scratch_storage(48)), &
         (s_cmuts_ivl, hspf_scratch_storage(49)), (s_cmuts_ivl1, hspf_scratch_storage(50)), &
         (s_cmuts_ndays, hspf_scratch_storage(51)), (s_cmuts_pivlno, hspf_scratch_storage(52)), &
         (s_cmuts_stfg, hspf_scratch_storage(53)), (s_cmuts_val, hspf_scratch_storage(54)), &
         (s_cmuts_ptfp, hspf_scratch_storage(74)), (s_cmuts_mnfp, hspf_scratch_storage(94)), &
         (s_cmuts_dummut, hspf_scratch_storage(114))
   EQUIVALENCE(s_cmuts_asvec, s_cmuts_mutfl), (s_cmuts_mutinf, s_cmuts_mutfl), (s_cmuts_datim, &
         s_cmuts_yr)

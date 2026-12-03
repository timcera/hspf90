   ! CDURA.INC
   INTEGER :: s_cdura_title(10), s_cdura_ndur, s_cdura_nlev, s_cdura_prfg, s_cdura_punit, &
         s_cdura_lcnum, s_cdura_lcout, s_cdura_m, s_cdura_messu, s_cdura_duma(10), s_cdura_uunits, &
         s_cdura_msgfl, s_cdura_pivl, s_cdura_pyrend, s_cdura_durat(10), s_cdura_durano, &
         s_cdura_nday(12), s_cdura_datims(5), s_cdura_datime(5), s_cdura_yr, s_cdura_mon, &
         s_cdura_day, s_cdura_hr, s_cdura_min, s_cdura_sesons(5), s_cdura_sesone(5), s_cdura_ivl, &
         s_cdura_ivl1, s_cdura_ndays, s_cdura_pivlno, s_cdura_sesfg, s_cdura_dsfp, s_cdura_num, &
         s_cdura_laspos, s_cdura_lasneg, s_cdura_curpos, s_cdura_curneg, s_cdura_lgtpos(22), &
         s_cdura_lgtneg(22), s_cdura_lgtnw, s_cdura_lctsct(10, 5), s_cdura_lctsto(5), &
         s_cdura_lctiml(10, 5), s_cdura_lclev(10, 5)
   REAL :: s_cdura_level(22), s_cdura_delt, s_cdura_sum, s_cdura_sumsq, s_cdura_mean, s_cdura_max, &
         s_cdura_minim, s_cdura_frqpos(10, 22), s_cdura_frqneg(10, 22), s_cdura_frqnw(10), &
         s_cdura_spos(10, 22), s_cdura_sneg(10, 22), s_cdura_snw(10), s_cdura_sqpos(10, 22), &
         s_cdura_sqneg(10, 22), s_cdura_sqnw(10), s_cdura_mpos(10, 22), s_cdura_mneg(10, 22), &
         s_cdura_mnw(10), s_cdura_ptpos(10, 22), s_cdura_ptneg(10, 22), s_cdura_ptnw(10), &
         s_cdura_pt1pos(10, 22), s_cdura_pt1neg(10, 22), s_cdura_pt1nw(10), s_cdura_lcconc(10, 5)
   INTEGER :: s_cdura_dumdur(14931)
   INTEGER :: s_cdura_asvec(1), s_cdura_gendat(16), s_cdura_datim(5), s_cdura_season(10), &
         s_cdura_lgtnw1(1)

   PUBLIC :: &
         s_cdura_title, s_cdura_ndur, s_cdura_nlev, s_cdura_prfg, s_cdura_punit, s_cdura_lcnum, s_cdura_lcout, &
         s_cdura_m, s_cdura_messu, s_cdura_uunits, s_cdura_msgfl, s_cdura_pivl, s_cdura_pyrend, s_cdura_durat, &
         s_cdura_durano, s_cdura_nday, s_cdura_datims, s_cdura_datime, s_cdura_sesons, s_cdura_sesone, s_cdura_ivl, &
         s_cdura_ivl1, s_cdura_pivlno, s_cdura_sesfg, s_cdura_dsfp, s_cdura_num, s_cdura_laspos, s_cdura_lasneg, &
         s_cdura_curpos, s_cdura_curneg, s_cdura_lgtpos, s_cdura_lgtneg, s_cdura_lctsct, s_cdura_lctsto, &
         s_cdura_lctiml, s_cdura_lclev, s_cdura_level, s_cdura_delt, s_cdura_sum, s_cdura_sumsq, s_cdura_mean, &
         s_cdura_max, s_cdura_minim, s_cdura_frqpos, s_cdura_frqneg, s_cdura_frqnw, s_cdura_spos, s_cdura_sneg, &
         s_cdura_snw, s_cdura_sqpos, s_cdura_sqneg, s_cdura_sqnw, s_cdura_mpos, s_cdura_mneg, s_cdura_mnw, &
         s_cdura_ptpos, s_cdura_ptneg, s_cdura_ptnw, s_cdura_pt1pos, s_cdura_pt1neg, s_cdura_pt1nw, s_cdura_lcconc, &
         s_cdura_gendat, s_cdura_datim, s_cdura_season, s_cdura_lgtnw1

   EQUIVALENCE &
         (s_cdura_title, hspf_scratch_storage(1)), (s_cdura_ndur, hspf_scratch_storage(11)), &
         (s_cdura_nlev, hspf_scratch_storage(12)), (s_cdura_prfg, hspf_scratch_storage(13)), &
         (s_cdura_punit, hspf_scratch_storage(14)), (s_cdura_lcnum, hspf_scratch_storage(15)), &
         (s_cdura_lcout, hspf_scratch_storage(16)), (s_cdura_m, hspf_scratch_storage(17)), &
         (s_cdura_messu, hspf_scratch_storage(18)), (s_cdura_duma, hspf_scratch_storage(19)), &
         (s_cdura_uunits, hspf_scratch_storage(29)), (s_cdura_msgfl, hspf_scratch_storage(30)), &
         (s_cdura_pivl, hspf_scratch_storage(31)), (s_cdura_pyrend, hspf_scratch_storage(32)), &
         (s_cdura_durat, hspf_scratch_storage(33)), (s_cdura_level, hspf_scratch_storage(43)), &
         (s_cdura_durano, hspf_scratch_storage(65)), (s_cdura_delt, hspf_scratch_storage(66)), &
         (s_cdura_nday, hspf_scratch_storage(67)), (s_cdura_datims, hspf_scratch_storage(79)), &
         (s_cdura_datime, hspf_scratch_storage(84)), (s_cdura_yr, hspf_scratch_storage(89)), &
         (s_cdura_mon, hspf_scratch_storage(90)), (s_cdura_day, hspf_scratch_storage(91)), &
         (s_cdura_hr, hspf_scratch_storage(92)), (s_cdura_min, hspf_scratch_storage(93)), &
         (s_cdura_sesons, hspf_scratch_storage(94)), (s_cdura_sesone, hspf_scratch_storage(99)), &
         (s_cdura_ivl, hspf_scratch_storage(104)), (s_cdura_ivl1, hspf_scratch_storage(105)), &
         (s_cdura_ndays, hspf_scratch_storage(106)), (s_cdura_pivlno, hspf_scratch_storage(107)), &
         (s_cdura_sesfg, hspf_scratch_storage(108)), (s_cdura_dsfp, hspf_scratch_storage(109)), &
         (s_cdura_num, hspf_scratch_storage(110)), (s_cdura_sum, hspf_scratch_storage(111)), &
         (s_cdura_sumsq, hspf_scratch_storage(112)), (s_cdura_mean, hspf_scratch_storage(113)), &
         (s_cdura_max, hspf_scratch_storage(114)), (s_cdura_minim, hspf_scratch_storage(115)), &
         (s_cdura_laspos, hspf_scratch_storage(116)), (s_cdura_lasneg, hspf_scratch_storage(117)), &
         (s_cdura_curpos, hspf_scratch_storage(118)), (s_cdura_curneg, hspf_scratch_storage(119)), &
         (s_cdura_lgtpos, hspf_scratch_storage(120)), (s_cdura_lgtneg, hspf_scratch_storage(142)), &
         (s_cdura_lgtnw, hspf_scratch_storage(164)), (s_cdura_frqpos, hspf_scratch_storage(165)), &
         (s_cdura_frqneg, hspf_scratch_storage(385)), (s_cdura_frqnw, hspf_scratch_storage(605)), &
         (s_cdura_spos, hspf_scratch_storage(615)), (s_cdura_sneg, hspf_scratch_storage(835)), &
         (s_cdura_snw, hspf_scratch_storage(1055)), (s_cdura_sqpos, hspf_scratch_storage(1065)), &
         (s_cdura_sqneg, hspf_scratch_storage(1285)), (s_cdura_sqnw, hspf_scratch_storage(1505)), &
         (s_cdura_mpos, hspf_scratch_storage(1515)), (s_cdura_mneg, hspf_scratch_storage(1735)), &
         (s_cdura_mnw, hspf_scratch_storage(1955)), (s_cdura_ptpos, hspf_scratch_storage(1965)), &
         (s_cdura_ptneg, hspf_scratch_storage(2185)), (s_cdura_ptnw, hspf_scratch_storage(2405)), &
         (s_cdura_pt1pos, hspf_scratch_storage(2415)), (s_cdura_pt1neg, hspf_scratch_storage(2635))&
         , &
         (s_cdura_pt1nw, hspf_scratch_storage(2855)), (s_cdura_lctsct, hspf_scratch_storage(2865)), &
         (s_cdura_lctsto, hspf_scratch_storage(2915)), (s_cdura_lctiml, hspf_scratch_storage(2920))&
         , &
         (s_cdura_lclev, hspf_scratch_storage(2970)), (s_cdura_lcconc, hspf_scratch_storage(3020)), &
         (s_cdura_dumdur, hspf_scratch_storage(3070))
   EQUIVALENCE(s_cdura_asvec, s_cdura_title(1)), (s_cdura_gendat, s_cdura_title(1)), (s_cdura_datim&
         , &
         s_cdura_yr), (s_cdura_season, s_cdura_sesons(1)), (s_cdura_lgtnw1, s_cdura_lgtnw)

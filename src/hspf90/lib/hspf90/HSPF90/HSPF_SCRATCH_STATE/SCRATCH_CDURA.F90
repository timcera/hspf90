MODULE hspf_scratch_cdura
   USE hspf_scratch_state, ONLY: &
         asvec => s_cdura_asvec, &
         curneg => s_cdura_curneg, &
         curpos => s_cdura_curpos, &
         datim => s_cdura_datim, &
         datime => s_cdura_datime, &
         datims => s_cdura_datims, &
         day => s_cdura_day, &
         delt => s_cdura_delt, &
         dsfp => s_cdura_dsfp, &
         duma => s_cdura_duma, &
         dumdur => s_cdura_dumdur, &
         durano => s_cdura_durano, &
         durat => s_cdura_durat, &
         frqneg => s_cdura_frqneg, &
         frqnw => s_cdura_frqnw, &
         frqpos => s_cdura_frqpos, &
         gendat => s_cdura_gendat, &
         hr => s_cdura_hr, &
         ivl => s_cdura_ivl, &
         ivl1 => s_cdura_ivl1, &
         lasneg => s_cdura_lasneg, &
         laspos => s_cdura_laspos, &
         lcconc => s_cdura_lcconc, &
         lclev => s_cdura_lclev, &
         lcnum => s_cdura_lcnum, &
         lcout => s_cdura_lcout, &
         lctiml => s_cdura_lctiml, &
         lctsct => s_cdura_lctsct, &
         lctsto => s_cdura_lctsto, &
         level => s_cdura_level, &
         lgtneg => s_cdura_lgtneg, &
         lgtnw => s_cdura_lgtnw, &
         lgtnw1 => s_cdura_lgtnw1, &
         lgtpos => s_cdura_lgtpos, &
         m => s_cdura_m, &
         max => s_cdura_max, &
         mean => s_cdura_mean, &
         messu => s_cdura_messu, &
         min => s_cdura_min, &
         minim => s_cdura_minim, &
         mneg => s_cdura_mneg, &
         mnw => s_cdura_mnw, &
         mon => s_cdura_mon, &
         mpos => s_cdura_mpos, &
         msgfl => s_cdura_msgfl, &
         nday => s_cdura_nday, &
         ndays => s_cdura_ndays, &
         ndur => s_cdura_ndur, &
         nlev => s_cdura_nlev, &
         num => s_cdura_num, &
         pivl => s_cdura_pivl, &
         pivlno => s_cdura_pivlno, &
         prfg => s_cdura_prfg, &
         pt1neg => s_cdura_pt1neg, &
         pt1nw => s_cdura_pt1nw, &
         pt1pos => s_cdura_pt1pos, &
         ptneg => s_cdura_ptneg, &
         ptnw => s_cdura_ptnw, &
         ptpos => s_cdura_ptpos, &
         punit => s_cdura_punit, &
         pyrend => s_cdura_pyrend, &
         season => s_cdura_season, &
         sesfg => s_cdura_sesfg, &
         sesone => s_cdura_sesone, &
         sesons => s_cdura_sesons, &
         sneg => s_cdura_sneg, &
         snw => s_cdura_snw, &
         spos => s_cdura_spos, &
         sqneg => s_cdura_sqneg, &
         sqnw => s_cdura_sqnw, &
         sqpos => s_cdura_sqpos, &
         sum => s_cdura_sum, &
         sumsq => s_cdura_sumsq, &
         title => s_cdura_title, &
         uunits => s_cdura_uunits, &
         yr => s_cdura_yr, &
         maxosv, &
         mxcat, &
         mxcusr, &
         mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         asvec, curneg, curpos, datim, datime, datims, day, delt, &
         dsfp, duma, dumdur, durano, durat, frqneg, frqnw, frqpos, &
         gendat, hr, ivl, ivl1, lasneg, laspos, lcconc, lclev, &
         lcnum, lcout, lctiml, lctsct, lctsto, level, lgtneg, lgtnw, &
         lgtnw1, lgtpos, m, max, mean, messu, min, minim, &
         mneg, mnw, mon, mpos, msgfl, nday, ndays, ndur, &
         nlev, num, pivl, pivlno, prfg, pt1neg, pt1nw, pt1pos, &
         ptneg, ptnw, ptpos, punit, pyrend, season, sesfg, sesone, &
         sesons, sneg, snw, spos, sqneg, sqnw, sqpos, sum, &
         sumsq, title, uunits, yr, maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_cdura

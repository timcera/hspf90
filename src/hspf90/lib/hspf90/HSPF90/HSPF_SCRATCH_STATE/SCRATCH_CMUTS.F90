MODULE hspf_scratch_cmuts
   USE hspf_scratch_state, ONLY: &
         asvec => s_cmuts_asvec, &
         datim => s_cmuts_datim, &
         day => s_cmuts_day, &
         delt => s_cmuts_delt, &
         duma => s_cmuts_duma, &
         dummut => s_cmuts_dummut, &
         filval => s_cmuts_filval, &
         hr => s_cmuts_hr, &
         ivl => s_cmuts_ivl, &
         ivl1 => s_cmuts_ivl1, &
         messu => s_cmuts_messu, &
         min => s_cmuts_min, &
         missfg => s_cmuts_missfg, &
         mnfp => s_cmuts_mnfp, &
         mon => s_cmuts_mon, &
         msgfl => s_cmuts_msgfl, &
         mutfl => s_cmuts_mutfl, &
         mutinf => s_cmuts_mutinf, &
         mutno => s_cmuts_mutno, &
         ncurv => s_cmuts_ncurv, &
         nday => s_cmuts_nday, &
         ndays => s_cmuts_ndays, &
         nlines => s_cmuts_nlines, &
         nmn => s_cmuts_nmn, &
         npt => s_cmuts_npt, &
         pivl => s_cmuts_pivl, &
         pivlno => s_cmuts_pivlno, &
         ptfp => s_cmuts_ptfp, &
         stfg => s_cmuts_stfg, &
         uunits => s_cmuts_uunits, &
         val => s_cmuts_val, &
         yr => s_cmuts_yr, &
         maxosv, &
         mxcat, &
         mxcusr, &
         mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & asvec, datim, day, delt, duma, dummut, filval, hr, &
         & ivl, ivl1, messu, min, missfg, mnfp, mon, msgfl, &
         & mutfl, mutinf, mutno, ncurv, nday, ndays, nlines, nmn, &
         & npt, pivl, pivlno, ptfp, stfg, uunits, val, yr, &
         & maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_cmuts

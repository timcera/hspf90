MODULE hspf_scratch_cmuts_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CMUTS_STORAGE.INC'
END MODULE hspf_scratch_cmuts_storage

MODULE hspf_scratch_cmuts
   USE hspf_scratch_cmuts_storage, ONLY: &
         datim => s_cmuts_datim, &
         delt => s_cmuts_delt, &
         filval => s_cmuts_filval, &
         ivl => s_cmuts_ivl, &
         ivl1 => s_cmuts_ivl1, &
         messu => s_cmuts_messu, &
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
         yr => s_cmuts_yr
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         datim, delt, filval, ivl, ivl1, messu, missfg, mnfp, mon, msgfl, mutfl, mutinf, mutno, &
         ncurv, nday, ndays, &
         nlines, nmn, npt, pivl, pivlno, ptfp, stfg, uunits, val, yr
END MODULE hspf_scratch_cmuts

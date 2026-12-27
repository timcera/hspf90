MODULE hspf_scratch_cplst_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CPLST_STORAGE.INC'
END MODULE hspf_scratch_cplst_storage

MODULE hspf_scratch_cplst
   USE hspf_scratch_cplst_storage, ONLY: &
         airtc => s_cplst_airtc, &
         airtcs => s_cplst_airtcs, &
         airtcx => s_cplst_airtcx, &
         airtfg => s_cplst_airtfg, &
         airtfp => s_cplst_airtfp, &
         airtmp => s_cplst_airtmp, &
         airts => s_cplst_airts, &
         aslt => s_cplst_aslt, &
         asltm => s_cplst_asltm, &
         bflag => s_cplst_bflag, &
         bslt => s_cplst_bslt, &
         bsltm => s_cplst_bsltm, &
         datim => s_cplst_datim, &
         day => s_cplst_day, &
         dayfg => s_cplst_dayfg, &
         hrfg => s_cplst_hrfg, &
         ivl1 => s_cplst_ivl1, &
         lgtfp => s_cplst_lgtfp, &
         lgtmp => s_cplst_lgtmp, &
         lgtp1 => s_cplst_lgtp1, &
         lgtp1m => s_cplst_lgtp1m, &
         lgtp2 => s_cplst_lgtp2, &
         lgtp2m => s_cplst_lgtp2m, &
         lgtvfg => s_cplst_lgtvfg, &
         lsno => s_cplst_lsno, &
         messu => s_cplst_messu, &
         mon => s_cplst_mon, &
         msgfl => s_cplst_msgfl, &
         ndays => s_cplst_ndays, &
         nxtmon => s_cplst_nxtmon, &
         ptpm1 => s_cplst_ptpm1, &
         ptst1 => s_cplst_ptst1, &
         ptst2 => s_cplst_ptst2, &
         sltfp => s_cplst_sltfp, &
         sltmp => s_cplst_sltmp, &
         sltvfg => s_cplst_sltvfg, &
         stfg => s_cplst_stfg, &
         tsopfg => s_cplst_tsopfg, &
         ultfp => s_cplst_ultfp, &
         ultmp => s_cplst_ultmp, &
         ultp1 => s_cplst_ultp1, &
         ultp1m => s_cplst_ultp1m, &
         ultp2 => s_cplst_ultp2, &
         ultp2m => s_cplst_ultp2m, &
         ultvfg => s_cplst_ultvfg, &
         uunits => s_cplst_uunits
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         airtc, airtcs, airtcx, airtfg, airtfp, airtmp, airts, aslt, asltm, bflag, bslt, bsltm, &
         datim, day, dayfg, &
         hrfg, ivl1, lgtfp, lgtmp, lgtp1, lgtp1m, lgtp2, lgtp2m, lgtvfg, lsno, messu, mon, msgfl, &
         ndays, nxtmon, &
         ptpm1, ptst1, ptst2, sltfp, sltmp, sltvfg, stfg, tsopfg, ultfp, ultmp, ultp1, ultp1m, &
         ultp2, ultp2m, &
         ultvfg, uunits
END MODULE hspf_scratch_cplst

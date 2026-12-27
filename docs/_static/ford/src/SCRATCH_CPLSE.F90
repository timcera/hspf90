MODULE hspf_scratch_cplse_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CPLSE_STORAGE.INC'
END MODULE hspf_scratch_cplse_storage

MODULE hspf_scratch_cplse
   USE hspf_scratch_cplse_storage, ONLY: &
         affix => s_cplse_affix, &
         bflag => s_cplse_bflag, &
         cover => s_cplse_cover, &
         coverm => s_cplse_coverm, &
         covmfp => s_cplse_covmfp, &
         covrfp => s_cplse_covrfp, &
         crvfg => s_cplse_crvfg, &
         csdfp => s_cplse_csdfp, &
         csnofg => s_cplse_csnofg, &
         datim => s_cplse_datim, &
         day => s_cplse_day, &
         dayfg => s_cplse_dayfg, &
         delt => s_cplse_delt, &
         delt60 => s_cplse_delt60, &
         det => s_cplse_det, &
         detfp => s_cplse_detfp, &
         dets => s_cplse_dets, &
         detsfp => s_cplse_detsfp, &
         drydfg => s_cplse_drydfg, &
         ivl1 => s_cplse_ivl1, &
         jger => s_cplse_jger, &
         jrer => s_cplse_jrer, &
         jser => s_cplse_jser, &
         kger => s_cplse_kger, &
         krer => s_cplse_krer, &
         kser => s_cplse_kser, &
         lsno => s_cplse_lsno, &
         messu => s_cplse_messu, &
         mon => s_cplse_mon, &
         msgfl => s_cplse_msgfl, &
         ncanpy => s_cplse_ncanpy, &
         ndays => s_cplse_ndays, &
         nvsi => s_cplse_nvsi, &
         nvsifp => s_cplse_nvsifp, &
         nvsim => s_cplse_nvsim, &
         nxtmon => s_cplse_nxtmon, &
         pflag => s_cplse_pflag, &
         precfp => s_cplse_precfp, &
         pwatfg => s_cplse_pwatfg, &
         rainf => s_cplse_rainf, &
         rnffp => s_cplse_rnffp, &
         scrsd => s_cplse_scrsd, &
         sdcf1 => s_cplse_sdcf1, &
         sdcf3 => s_cplse_sdcf3, &
         sdif => s_cplse_sdif, &
         sdopfg => s_cplse_sdopfg, &
         sedpm1 => s_cplse_sedpm1, &
         slsdfp => s_cplse_slsdfp, &
         slsed => s_cplse_slsed, &
         smpf => s_cplse_smpf, &
         snocfp => s_cplse_snocfp, &
         snocov => s_cplse_snocov, &
         snowfg => s_cplse_snowfg, &
         sofp => s_cplse_sofp, &
         sosdfp => s_cplse_sosdfp, &
         sosed => s_cplse_sosed, &
         ssfp => s_cplse_ssfp, &
         stcap => s_cplse_stcap, &
         stcfp => s_cplse_stcfp, &
         suro => s_cplse_suro, &
         surs => s_cplse_surs, &
         uunits => s_cplse_uunits, &
         vsivfg => s_cplse_vsivfg, &
         wsdfp => s_cplse_wsdfp, &
         wssd => s_cplse_wssd
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         affix, bflag, cover, coverm, covmfp, covrfp, crvfg, csdfp, csnofg, datim, day, dayfg, &
         delt, delt60, det, &
         detfp, dets, detsfp, drydfg, ivl1, jger, jrer, jser, kger, krer, kser, lsno, messu, mon, &
         msgfl, ncanpy, &
         ndays, nvsi, nvsifp, nvsim, nxtmon, pflag, precfp, pwatfg, rainf, rnffp, scrsd, sdcf1, &
         sdcf3, sdif, sdopfg, &
         sedpm1, slsdfp, slsed, smpf, snocfp, snocov, snowfg, sofp, sosdfp, sosed, ssfp, stcap, &
         stcfp, suro, surs, &
         uunits, vsivfg, wsdfp, wssd
END MODULE hspf_scratch_cplse

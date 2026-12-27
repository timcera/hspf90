MODULE hspf_scratch_cilsl_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CILSL_STORAGE.INC'
END MODULE hspf_scratch_cilsl_storage

MODULE hspf_scratch_cilsl
   USE hspf_scratch_cilsl_storage, ONLY: &
         accsdm => s_cilsl_accsdm, &
         accsdp => s_cilsl_accsdp, &
         bflag => s_cilsl_bflag, &
         datim => s_cilsl_datim, &
         day => s_cilsl_day, &
         dayfg => s_cilsl_dayfg, &
         delt60 => s_cilsl_delt60, &
         drydfg => s_cilsl_drydfg, &
         ivl1 => s_cilsl_ivl1, &
         iwatfg => s_cilsl_iwatfg, &
         jeim => s_cilsl_jeim, &
         keim => s_cilsl_keim, &
         lsno => s_cilsl_lsno, &
         messu => s_cilsl_messu, &
         mon => s_cilsl_mon, &
         msgfl => s_cilsl_msgfl, &
         ndays => s_cilsl_ndays, &
         nxtmon => s_cilsl_nxtmon, &
         pflag => s_cilsl_pflag, &
         prec => s_cilsl_prec, &
         precfp => s_cilsl_precfp, &
         remsdm => s_cilsl_remsdm, &
         remsdp => s_cilsl_remsdp, &
         sdcf1 => s_cilsl_sdcf1, &
         sdopfg => s_cilsl_sdopfg, &
         sldif => s_cilsl_sldif, &
         sldpm1 => s_cilsl_sldpm1, &
         slds => s_cilsl_slds, &
         sldsfp => s_cilsl_sldsfp, &
         slsdfp => s_cilsl_slsdfp, &
         slsld => s_cilsl_slsld, &
         sofp => s_cilsl_sofp, &
         sosdfp => s_cilsl_sosdfp, &
         sosld => s_cilsl_sosld, &
         ssfp => s_cilsl_ssfp, &
         suro => s_cilsl_suro, &
         surs => s_cilsl_surs, &
         uunits => s_cilsl_uunits, &
         vasdfg => s_cilsl_vasdfg, &
         vrsdfg => s_cilsl_vrsdfg
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         accsdm, accsdp, bflag, datim, day, dayfg, delt60, drydfg, ivl1, iwatfg, jeim, keim, lsno&
         , messu, mon, &
         msgfl, ndays, nxtmon, pflag, prec, precfp, remsdm, remsdp, sdcf1, sdopfg, sldif, sldpm1, &
         slds, sldsfp, &
         slsdfp, slsld, sofp, sosdfp, sosld, ssfp, suro, surs, uunits, vasdfg, vrsdfg
END MODULE hspf_scratch_cilsl

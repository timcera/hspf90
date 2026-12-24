MODULE hspf_scratch_ciliw_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CILIW_STORAGE.INC'
END MODULE hspf_scratch_ciliw_storage

MODULE hspf_scratch_ciliw
   USE hspf_scratch_ciliw_storage, ONLY: &
         airtfg => s_ciliw_airtfg, &
         airtfp => s_ciliw_airtfp, &
         airtmp => s_ciliw_airtmp, &
         bflag => s_ciliw_bflag, &
         csnofg => s_ciliw_csnofg, &
         datim => s_ciliw_datim, &
         day => s_ciliw_day, &
         dayfg => s_ciliw_dayfg, &
         dec => s_ciliw_dec, &
         delt60 => s_ciliw_delt60, &
         fsmsfg => s_ciliw_fsmsfg, &
         hrfg => s_ciliw_hrfg, &
         ievfp => s_ciliw_ievfp, &
         impev => s_ciliw_impev, &
         imps => s_ciliw_imps, &
         impsfp => s_ciliw_impsfp, &
         ivl1 => s_ciliw_ivl1, &
         iwcf1 => s_ciliw_iwcf1, &
         iwcf2 => s_ciliw_iwcf2, &
         iwif => s_ciliw_iwif, &
         iwpm1 => s_ciliw_iwpm1, &
         iwpm3 => s_ciliw_iwpm3, &
         iwst1 => s_ciliw_iwst1, &
         iwst2 => s_ciliw_iwst2, &
         iwst3 => s_ciliw_iwst3, &
         iwwcnt => s_ciliw_iwwcnt, &
         lsno => s_ciliw_lsno, &
         lsur => s_ciliw_lsur, &
         messu => s_ciliw_messu, &
         mon => s_ciliw_mon, &
         msgfl => s_ciliw_msgfl, &
         ndays => s_ciliw_ndays, &
         nsur => s_ciliw_nsur, &
         nsurm => s_ciliw_nsurm, &
         nxtmon => s_ciliw_nxtmon, &
         pet => s_ciliw_pet, &
         petadj => s_ciliw_iwst2, &
         petafp => s_ciliw_petafp, &
         petfp => s_ciliw_petfp, &
         petifp => s_ciliw_petifp, &
         petinp => s_ciliw_petinp, &
         petmax => s_ciliw_petmax, &
         petmin => s_ciliw_petmin, &
         pflag => s_ciliw_pflag, &
         prec => s_ciliw_prec, &
         precfp => s_ciliw_precfp, &
         rainf => s_ciliw_rainf, &
         reto => s_ciliw_reto, &
         rets => s_ciliw_rets, &
         retsc => s_ciliw_retsc, &
         retscm => s_ciliw_retscm, &
         retsfp => s_ciliw_retsfp, &
         rnffp => s_ciliw_rnffp, &
         rtlifg => s_ciliw_rtlifg, &
         rtopfg => s_ciliw_rtopfg, &
         slifp => s_ciliw_slifp, &
         slsur => s_ciliw_slsur, &
         smsfg => s_ciliw_smsfg, &
         snocfp => s_ciliw_snocfp, &
         snocov => s_ciliw_snocov, &
         snowfg => s_ciliw_snowfg, &
         sofp => s_ciliw_sofp, &
         src => s_ciliw_src, &
         ssfp => s_ciliw_ssfp, &
         supy => s_ciliw_supy, &
         supyfp => s_ciliw_supyfp, &
         suri => s_ciliw_suri, &
         surifp => s_ciliw_surifp, &
         surli => s_ciliw_surli, &
         suro => s_ciliw_suro, &
         surs => s_ciliw_surs, &
         uunits => s_ciliw_uunits, &
         vnnfg => s_ciliw_vnnfg, &
         vrsfg => s_ciliw_vrsfg, &
         watdif => s_ciliw_watdif, &
         watin => s_ciliw_watin, &
         wyfp => s_ciliw_wyfp, &
         wyield => s_ciliw_wyield
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         airtfg, airtfp, airtmp, bflag, csnofg, datim, day, dayfg, dec, delt60, fsmsfg, hrfg, &
         ievfp, impev, imps, &
         impsfp, ivl1, iwcf1, iwcf2, iwif, iwpm1, iwpm3, iwst1, iwst2, iwst3, iwwcnt, lsno, lsur, &
         messu, mon, msgfl, &
         ndays, nsur, nsurm, nxtmon, pet, petadj, petafp, petfp, petifp, petinp, petmax, petmin, &
         pflag, prec, &
         precfp, rainf, reto, rets, retsc, retscm, retsfp, rnffp, rtlifg, rtopfg, slifp, slsur, &
         smsfg, snocfp, &
         snocov, snowfg, sofp, src, ssfp, supy, supyfp, suri, surifp, surli, suro, surs, uunits, &
         vnnfg, vrsfg, &
         watdif, watin, wyfp, wyield
END MODULE hspf_scratch_ciliw

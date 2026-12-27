MODULE hspf_scratch_cilig_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CILIG_STORAGE.INC'
END MODULE hspf_scratch_cilig_storage

MODULE hspf_scratch_cilig
   USE hspf_scratch_cilig_storage, ONLY: &
         airtc => s_cilig_airtc, &
         airtfg => s_cilig_airtfg, &
         airtfp => s_cilig_airtfp, &
         airtmp => s_cilig_airtmp, &
         awtf => s_cilig_awtf, &
         awtfm => s_cilig_awtfm, &
         bflag => s_cilig_bflag, &
         bwtf => s_cilig_bwtf, &
         bwtfm => s_cilig_bwtfm, &
         csnofg => s_cilig_csnofg, &
         datim => s_cilig_datim, &
         day => s_cilig_day, &
         dayfg => s_cilig_dayfg, &
         elevgc => s_cilig_elevgc, &
         igcf1 => s_cilig_igcf1, &
         igst1 => s_cilig_igst1, &
         ivl1 => s_cilig_ivl1, &
         iwatfg => s_cilig_iwatfg, &
         lifac => s_cilig_lifac, &
         lsno => s_cilig_lsno, &
         messu => s_cilig_messu, &
         mon => s_cilig_mon, &
         msgfl => s_cilig_msgfl, &
         ndays => s_cilig_ndays, &
         nxtmon => s_cilig_nxtmon, &
         pflag => s_cilig_pflag, &
         slcofp => s_cilig_slcofp, &
         sldofp => s_cilig_sldofp, &
         slico2 => s_cilig_slico2, &
         slidox => s_cilig_slidox, &
         slifp => s_cilig_slifp, &
         slitfp => s_cilig_slitfp, &
         slitmp => s_cilig_slitmp, &
         snowfg => s_cilig_snowfg, &
         socdfp => s_cilig_socdfp, &
         socdmx => s_cilig_socdmx, &
         soco2 => s_cilig_soco2, &
         soco2m => s_cilig_soco2m, &
         sodofp => s_cilig_sodofp, &
         sodomx => s_cilig_sodomx, &
         sodox => s_cilig_sodox, &
         sodoxm => s_cilig_sodoxm, &
         sofp => s_cilig_sofp, &
         soht => s_cilig_soht, &
         sohtfp => s_cilig_sohtfp, &
         sotfp => s_cilig_sotfp, &
         sotmp => s_cilig_sotmp, &
         surli => s_cilig_surli, &
         suro => s_cilig_suro, &
         uunits => s_cilig_uunits, &
         wtfvfg => s_cilig_wtfvfg, &
         wyfp => s_cilig_wyfp, &
         wyield => s_cilig_wyield
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         airtc, airtfg, airtfp, airtmp, awtf, awtfm, bflag, bwtf, bwtfm, csnofg, datim, day, &
         dayfg, elevgc, igcf1, &
         igst1, ivl1, iwatfg, lifac, lsno, messu, mon, msgfl, ndays, nxtmon, pflag, slcofp, &
         sldofp, slico2, slidox, &
         slifp, slitfp, slitmp, snowfg, socdfp, socdmx, soco2, soco2m, sodofp, sodomx, sodox, &
         sodoxm, sofp, soht, &
         sohtfp, sotfp, sotmp, surli, suro, uunits, wtfvfg, wyfp, wyield
END MODULE hspf_scratch_cilig

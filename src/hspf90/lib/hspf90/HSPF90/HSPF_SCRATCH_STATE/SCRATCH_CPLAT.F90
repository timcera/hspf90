MODULE hspf_scratch_cplat
   USE hspf_scratch_state, ONLY: &
         airtfp => s_cplat_airtfp, &
         airtmp => s_cplat_airtmp, &
         airts => s_cplat_airts, &
         bflag => s_cplat_bflag, &
         datim => s_cplat_datim, &
         delt => s_cplat_delt, &
         eldat => s_cplat_eldat, &
         gatfp => s_cplat_gatfp, &
         gatmp => s_cplat_gatmp, &
         hr => s_cplat_hr, &
         hrfg => s_cplat_hrfg, &
         ivl1 => s_cplat_ivl1, &
         lapse => s_cplat_lapse, &
         lsno => s_cplat_lsno, &
         messu => s_cplat_messu, &
         msgfl => s_cplat_msgfl, &
         pflag => s_cplat_pflag, &
         preca => s_cplat_preca, &
         precfp => s_cplat_precfp, &
         uunits => s_cplat_uunits
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         airtfp, airtmp, airts, bflag, datim, delt, eldat, gatfp, gatmp, hr, hrfg, ivl1, lapse, &
         lsno, messu, msgfl, &
         pflag, preca, precfp, uunits
END MODULE hspf_scratch_cplat

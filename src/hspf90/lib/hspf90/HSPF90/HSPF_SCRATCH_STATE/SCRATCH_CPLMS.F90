MODULE hspf_scratch_cplms_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CPLMS_STORAGE.INC'
END MODULE hspf_scratch_cplms_storage

MODULE hspf_scratch_cplms
   USE hspf_scratch_cplms_storage, ONLY: &
         agwi => s_cplms_agwi, &
         agwo => s_cplms_agwo, &
         agws => s_cplms_agws, &
         agwsfp => s_cplms_agwsfp, &
         aifp => s_cplms_aifp, &
         aofp => s_cplms_aofp, &
         bflag => s_cplms_bflag, &
         cfinma => s_cplms_cfinma, &
         datim => s_cplms_datim, &
         day => s_cplms_day, &
         dayfg => s_cplms_dayfg, &
         frac => s_cplms_frac, &
         fracfp => s_cplms_fracfp, &
         ifwi => s_cplms_ifwi, &
         ifwo => s_cplms_ifwo, &
         ifws => s_cplms_ifws, &
         igifp => s_cplms_igifp, &
         igwi => s_cplms_igwi, &
         iifp => s_cplms_iifp, &
         inffp => s_cplms_inffp, &
         infil => s_cplms_infil, &
         iofp => s_cplms_iofp, &
         isfp => s_cplms_isfp, &
         ivl1 => s_cplms_ivl1, &
         llpf => s_cplms_llpf, &
         lsno => s_cplms_lsno, &
         lzs => s_cplms_lzs, &
         lzsfp => s_cplms_lzsfp, &
         lzsn => s_cplms_lzsn, &
         messu => s_cplms_messu, &
         mon => s_cplms_mon, &
         msgfl => s_cplms_msgfl, &
         mst => s_cplms_mst, &
         mstfp => s_cplms_mstfp, &
         mstpm => s_cplms_mstpm, &
         ndays => s_cplms_ndays, &
         nxtmon => s_cplms_nxtmon, &
         pcfp => s_cplms_pcfp, &
         perc => s_cplms_perc, &
         pflag => s_cplms_pflag, &
         pwatfg => s_cplms_pwatfg, &
         slmpf => s_cplms_slmpf, &
         sofp => s_cplms_sofp, &
         ssfp => s_cplms_ssfp, &
         suri => s_cplms_suri, &
         surifp => s_cplms_surifp, &
         suro => s_cplms_suro, &
         surs => s_cplms_surs, &
         surss => s_cplms_surss, &
         ulpf => s_cplms_ulpf, &
         uunits => s_cplms_uunits, &
         uzi => s_cplms_uzi, &
         uzifp => s_cplms_uzifp, &
         uzs => s_cplms_uzs, &
         uzsfp => s_cplms_uzsfp, &
         uzsn => s_cplms_uzsn, &
         uzsnm => s_cplms_uzsnm, &
         vuzfg => s_cplms_vuzfg
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         agwi, agwo, agws, agwsfp, aifp, aofp, bflag, cfinma, datim, day, dayfg, frac, fracfp, &
         ifwi, ifwo, ifws, &
         igifp, igwi, iifp, inffp, infil, iofp, isfp, ivl1, llpf, lsno, lzs, lzsfp, lzsn, messu, &
         mon, msgfl, mst, &
         mstfp, mstpm, ndays, nxtmon, pcfp, perc, pflag, pwatfg, slmpf, sofp, ssfp, suri, surifp, &
         suro, surs, surss, &
         ulpf, uunits, uzi, uzifp, uzs, uzsfp, uzsn, uzsnm, vuzfg
END MODULE hspf_scratch_cplms

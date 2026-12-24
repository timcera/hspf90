MODULE hspf_scratch_cplpe_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CPLPE_STORAGE.INC'
END MODULE hspf_scratch_cplpe_storage

MODULE hspf_scratch_cplpe
   USE hspf_scratch_cplpe_storage, ONLY: &
         acvfg => s_cplpe_acvfg, adegfp => s_cplpe_adegfp, adopfg => s_cplpe_adopfg, alsm => s_cplpe_alsm, &
         aps => s_cplpe_aps, apsfp => s_cplpe_apsfp, apspm => s_cplpe_apspm, axjct => s_cplpe_axjct, &
         axst => s_cplpe_axst, bflag => s_cplpe_bflag, datim => s_cplpe_datim, day => s_cplpe_day, &
         dayfg => s_cplpe_dayfg, degps => s_cplpe_degps, delt60 => s_cplpe_delt60, frac => s_cplpe_frac, &
         fracfp => s_cplpe_fracfp, gpspm => s_cplpe_gpspm, ips => s_cplpe_ips, ipsfp => s_cplpe_ipsfp, &
         itmxps => s_cplpe_itmxps, ivl1 => s_cplpe_ivl1, lcvfg => s_cplpe_lcvfg, ldegfp => s_cplpe_ldegfp, &
         lgtfp => s_cplpe_lgtfp, lgtmp => s_cplpe_lgtmp, lipss => s_cplpe_lipss, lipssx => s_cplpe_lipssx, &
         lisdps => s_cplpe_lisdps, lisdpx => s_cplpe_lisdpx, llsm => s_cplpe_llsm, lps => s_cplpe_lps, &
         lpsfp => s_cplpe_lpsfp, lpspm => s_cplpe_lpspm, lsno => s_cplpe_lsno, lxjct => s_cplpe_lxjct, &
         lxst => s_cplpe_lxst, messu => s_cplpe_messu, mon => s_cplpe_mon, msgfl => s_cplpe_msgfl, &
         mst => s_cplpe_mst, mstfp => s_cplpe_mstfp, mstlfg => s_cplpe_mstlfg, ndays => s_cplpe_ndays, &
         npst => s_cplpe_npst, nxtmon => s_cplpe_nxtmon, osdpsx => s_cplpe_osdpsx, peacfp => s_cplpe_peacfp, &
         peacnm => s_cplpe_peacnm, peaddr => s_cplpe_peaddr, peaddx => s_cplpe_peaddx, peadep => s_cplpe_peadep, &
         peadfg => s_cplpe_peadfg, peadpx => s_cplpe_peadpx, peadwt => s_cplpe_peadwt, peadwx => s_cplpe_peadwx, &
         peaffp => s_cplpe_peaffp, peafxm => s_cplpe_peafxm, pflag => s_cplpe_pflag, popsfp => s_cplpe_popsfp, &
         popst => s_cplpe_popst, prec => s_cplpe_prec, precfp => s_cplpe_precfp, pscfx1 => s_cplpe_pscfx1, &
         pscfx2 => s_cplpe_pscfx2, pscfx3 => s_cplpe_pscfx3, pscfx4 => s_cplpe_pscfx4, pscfx5 => s_cplpe_pscfx5, &
         pscfx6 => s_cplpe_pscfx6, psecnt => s_cplpe_psecnt, psflag => s_cplpe_psflag, pssif => s_cplpe_pssif, &
         pstfg => s_cplpe_pstfg, pswcnt => s_cplpe_pswcnt, scvfg => s_cplpe_scvfg, sdegfp => s_cplpe_sdegfp, &
         sdps => s_cplpe_sdps, sdpsfp => s_cplpe_sdpsfp, sdpsif => s_cplpe_sdpsif, sedfg => s_cplpe_sedfg, &
         slme => s_cplpe_slme, slsm => s_cplpe_slsm, sltfp => s_cplpe_sltfp, sltmp => s_cplpe_sltmp, &
         soilm => s_cplpe_soilm, sopest => s_cplpe_sopest, sopsfp => s_cplpe_sopsfp, sosdfp => s_cplpe_sosdfp, &
         sosdps => s_cplpe_sosdps, sosed => s_cplpe_sosed, sps => s_cplpe_sps, spsfp => s_cplpe_spsfp, &
         spspm => s_cplpe_spspm, sspss => s_cplpe_sspss, sspssx => s_cplpe_sspssx, sxjct => s_cplpe_sxjct, &
         sxst => s_cplpe_sxst, tdegfp => s_cplpe_tdegfp, topsfp => s_cplpe_topsfp, topst => s_cplpe_topst, &
         totps => s_cplpe_totps, totpst => s_cplpe_totpst, tpesfp => s_cplpe_tpesfp, tps => s_cplpe_tps, &
         tpsfp => s_cplpe_tpsfp, tpst => s_cplpe_tpst, tpstfp => s_cplpe_tpstfp, tspss => s_cplpe_tspss, &
         tspssx => s_cplpe_tspssx, ucvfg => s_cplpe_ucvfg, udegfp => s_cplpe_udegfp, ulsm => s_cplpe_ulsm, &
         ultfp => s_cplpe_ultfp, ultmp => s_cplpe_ultmp, ups => s_cplpe_ups, upsfp => s_cplpe_upsfp, &
         upspm => s_cplpe_upspm, uunits => s_cplpe_uunits, uxjct => s_cplpe_uxjct, uxst => s_cplpe_uxst
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         acvfg, adegfp, adopfg, alsm, aps, apsfp, apspm, axjct, axst, bflag, datim, day, dayfg, &
         degps, delt60, frac, &
         fracfp, gpspm, ips, ipsfp, itmxps, ivl1, lcvfg, ldegfp, lgtfp, lgtmp, lipss, lipssx, &
         lisdps, lisdpx, llsm, &
         lps, lpsfp, lpspm, lsno, lxjct, lxst, messu, mon, msgfl, mst, mstfp, mstlfg, ndays, npst&
         , nxtmon, osdpsx, &
         peacfp, peacnm, peaddr, peaddx, peadep, peadfg, peadpx, peadwt, peadwx, peaffp, peafxm, &
         pflag, popsfp, &
         popst, prec, precfp, pscfx1, pscfx2, pscfx3, pscfx4, pscfx5, pscfx6, psecnt, psflag, &
         pssif, pstfg, pswcnt, &
         scvfg, sdegfp, sdps, sdpsfp, sdpsif, sedfg, slme, slsm, sltfp, sltmp, soilm, sopest, &
         sopsfp, sosdfp, &
         sosdps, sosed, sps, spsfp, spspm, sspss, sspssx, sxjct, sxst, tdegfp, topsfp, topst, &
         totps, totpst, tpesfp, &
         tps, tpsfp, tpst, tpstfp, tspss, tspssx, ucvfg, udegfp, ulsm, ultfp, ultmp, ups, upsfp, &
         upspm, uunits, &
         uxjct, uxst
END MODULE hspf_scratch_cplpe

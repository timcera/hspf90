MODULE hspf_scratch_crhse_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CRHSE_STORAGE.INC'
END MODULE hspf_scratch_crhse_storage

MODULE hspf_scratch_crhse
   USE hspf_scratch_crhse_storage, ONLY: &
         aux3fg => s_crhse_aux3fg, &
         avdep => s_crhse_avdep, &
         avdfp => s_crhse_avdfp, &
         avvel => s_crhse_avvel, &
         avvfp => s_crhse_avvfp, &
         bddpfp => s_crhse_bddpfp, &
         beddep => s_crhse_beddep, &
         bedwid => s_crhse_bedwid, &
         bedwrn => s_crhse_bedwrn, &
         bflag => s_crhse_bflag, &
         datim => s_crhse_datim, &
         db50 => s_crhse_db50, &
         db50e => s_crhse_db50e, &
         db50m => s_crhse_db50m, &
         delt60 => s_crhse_delt60, &
         delth => s_crhse_delth, &
         delts => s_crhse_delts, &
         depscr => s_crhse_depscr, &
         depsfp => s_crhse_depsfp, &
         eovol => s_crhse_eovol, &
         erovol => s_crhse_erovol, &
         hrad => s_crhse_hrad, &
         hradfp => s_crhse_hradfp, &
         htfg => s_crhse_htfg, &
         hydrfg => s_crhse_hydrfg, &
         ised => s_crhse_ised, &
         ivl1 => s_crhse_ivl1, &
         len => s_crhse_len, &
         messu => s_crhse_messu, &
         msgfl => s_crhse_msgfl, &
         nexits => s_crhse_nexits, &
         osed => s_crhse_osed, &
         osedfp => s_crhse_osedfp, &
         pflag => s_crhse_pflag, &
         por => s_crhse_por, &
         rchno => s_crhse_rchno, &
         rcsdfp => s_crhse_rcsdfp, &
         ro => s_crhse_ro, &
         rosdfp => s_crhse_rosdfp, &
         rosed => s_crhse_rosed, &
         rsed => s_crhse_rsed, &
         rsedfp => s_crhse_rsedfp, &
         rssed => s_crhse_rssed, &
         sandfg => s_crhse_sandfg, &
         sdcf1 => s_crhse_sdcf1, &
         sdcf2 => s_crhse_sdcf2, &
         sdcf3 => s_crhse_sdcf3, &
         sdecnt => s_crhse_sdecnt, &
         sdgpm => s_crhse_sdgpm, &
         sdif => s_crhse_sdif, &
         sdiffp => s_crhse_sdiffp, &
         sdpm => s_crhse_sdpm, &
         sdst => s_crhse_sdst, &
         sdwct1 => s_crhse_sdwct1, &
         sdwct2 => s_crhse_sdwct2, &
         sedfg => s_crhse_sedfg, &
         slope => s_crhse_slope, &
         sovol => s_crhse_sovol, &
         srovol => s_crhse_srovol, &
         ssed => s_crhse_ssed, &
         ssedfp => s_crhse_ssedfp, &
         stcor => s_crhse_stcor, &
         tau => s_crhse_tau, &
         taufp => s_crhse_taufp, &
         tsed => s_crhse_tsed, &
         tsedfp => s_crhse_tsedfp, &
         tw => s_crhse_tw, &
         twfp => s_crhse_twfp, &
         twid => s_crhse_twid, &
         twidfp => s_crhse_twidfp, &
         uunits => s_crhse_uunits, &
         vol => s_crhse_vol, &
         vols => s_crhse_vols, &
         wsande => s_crhse_wsande
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         aux3fg, avdep, avdfp, avvel, avvfp, bddpfp, beddep, bedwid, bedwrn, bflag, datim, db50, &
         db50e, db50m, &
         delt60, delth, delts, depscr, depsfp, eovol, erovol, hrad, hradfp, htfg, hydrfg, ised, &
         ivl1, len, messu, &
         msgfl, nexits, osed, osedfp, pflag, por, rchno, rcsdfp, ro, rosdfp, rosed, rsed, rsedfp, &
         rssed, sandfg, &
         sdcf1, sdcf2, sdcf3, sdecnt, sdgpm, sdif, sdiffp, sdpm, sdst, sdwct1, sdwct2, sedfg, &
         slope, sovol, srovol, &
         ssed, ssedfp, stcor, tau, taufp, tsed, tsedfp, tw, twfp, twid, twidfp, uunits, vol, vols&
         , wsande
END MODULE hspf_scratch_crhse

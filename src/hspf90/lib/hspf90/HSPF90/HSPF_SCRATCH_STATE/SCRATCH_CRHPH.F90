MODULE hspf_scratch_crhph_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CRHPH_STORAGE.INC'
END MODULE hspf_scratch_crhph_storage

MODULE hspf_scratch_crhph
   USE hspf_scratch_crhph_storage, ONLY: &
         alkcon => s_crhph_alkcon, &
         anaer => s_crhph_anaer, &
         avdepe => s_crhph_avdepe, &
         baco2 => s_crhph_baco2, &
         balco2 => s_crhph_balco2, &
         benco2 => s_crhph_benco2, &
         benrfg => s_crhph_benrfg, &
         bflag => s_crhph_bflag, &
         bodco2 => s_crhph_bodco2, &
         brco2 => s_crhph_brco2, &
         cfcinv => s_crhph_cfcinv, &
         cfpres => s_crhph_cfpres, &
         cnfp => s_crhph_cnfp, &
         co2 => s_crhph_co2, &
         con => s_crhph_con, &
         consfg => s_crhph_consfg, &
         datim => s_crhph_datim, &
         decco2 => s_crhph_decco2, &
         delt60 => s_crhph_delt60, &
         depcor => s_crhph_depcor, &
         dox => s_crhph_dox, &
         eovol => s_crhph_eovol, &
         erovol => s_crhph_erovol, &
         icdfp => s_crhph_icdfp, &
         ico2 => s_crhph_ico2, &
         iicfp => s_crhph_iicfp, &
         invco2 => s_crhph_invco2, &
         itic => s_crhph_itic, &
         ivl1 => s_crhph_ivl1, &
         korea => s_crhph_korea, &
         messu => s_crhph_messu, &
         msgfl => s_crhph_msgfl, &
         ncons => s_crhph_ncons, &
         nexits => s_crhph_nexits, &
         oco2 => s_crhph_oco2, &
         otic => s_crhph_otic, &
         pflag => s_crhph_pflag, &
         ph => s_crhph_ph, &
         phcf1 => s_crhph_phcf1, &
         phcf1x => s_crhph_phcf1x, &
         phcf2 => s_crhph_phcf2, &
         phcf2x => s_crhph_phcf2x, &
         phcf3 => s_crhph_phcf3, &
         phcf3x => s_crhph_phcf3x, &
         phcnt => s_crhph_phcnt, &
         phecnt => s_crhph_phecnt, &
         phif => s_crhph_phif, &
         phpm1 => s_crhph_phpm1, &
         phpm2 => s_crhph_phpm2, &
         phst => s_crhph_phst, &
         phstx => s_crhph_phstx, &
         phyco2 => s_crhph_phyco2, &
         pyco2 => s_crhph_pyco2, &
         rchno => s_crhph_rchno, &
         rcphfp => s_crhph_rcphfp, &
         roco2 => s_crhph_roco2, &
         rotic => s_crhph_rotic, &
         satcfp => s_crhph_satcfp, &
         satco2 => s_crhph_satco2, &
         scrfac => s_crhph_scrfac, &
         sovol => s_crhph_sovol, &
         srovol => s_crhph_srovol, &
         tic => s_crhph_tic, &
         totco2 => s_crhph_totco2, &
         tw => s_crhph_tw, &
         uunits => s_crhph_uunits, &
         vol => s_crhph_vol, &
         vols => s_crhph_vols, &
         zoco2 => s_crhph_zoco2, &
         zooco2 => s_crhph_zooco2
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         alkcon, anaer, avdepe, baco2, balco2, benco2, benrfg, bflag, bodco2, brco2, cfcinv, &
         cfpres, cnfp, co2, con, &
         consfg, datim, decco2, delt60, depcor, dox, eovol, erovol, icdfp, ico2, iicfp, invco2, &
         itic, ivl1, korea, &
         messu, msgfl, ncons, nexits, oco2, otic, pflag, ph, phcf1, phcf1x, phcf2, phcf2x, phcf3, &
         phcf3x, phcnt, &
         phecnt, phif, phpm1, phpm2, phst, phstx, phyco2, pyco2, rchno, rcphfp, roco2, rotic, &
         satcfp, satco2, &
         scrfac, sovol, srovol, tic, totco2, tw, uunits, vol, vols, zoco2, zooco2
END MODULE hspf_scratch_crhph

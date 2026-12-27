MODULE hspf_scratch_crhox_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CRHOX_STORAGE.INC'
END MODULE hspf_scratch_crhox_storage

MODULE hspf_scratch_crhox
   USE hspf_scratch_crhox_storage, ONLY: &
         avdepe => s_crhox_avdepe, &
         avvele => s_crhox_avvele, &
         bendox => s_crhox_bendox, &
         benod => s_crhox_benod, &
         benrfg => s_crhox_benrfg, &
         bflag => s_crhox_bflag, &
         bnrbod => s_crhox_bnrbod, &
         bod => s_crhox_bod, &
         boddox => s_crhox_boddox, &
         bodox => s_crhox_bodox, &
         brbod => s_crhox_brbod, &
         cforea => s_crhox_cforea, &
         cfpres => s_crhox_cfpres, &
         datim => s_crhox_datim, &
         decbod => s_crhox_decbod, &
         delt60 => s_crhox_delt60, &
         delth => s_crhox_delth, &
         delts => s_crhox_delts, &
         depcor => s_crhox_depcor, &
         dopfg => s_crhox_dopfg, &
         dox => s_crhox_dox, &
         elev => s_crhox_elev, &
         eovol => s_crhox_eovol, &
         erovol => s_crhox_erovol, &
         expod => s_crhox_expod, &
         expred => s_crhox_expred, &
         exprel => s_crhox_exprel, &
         exprev => s_crhox_exprev, &
         gatfp => s_crhox_gatfp, &
         gatmp => s_crhox_gatmp, &
         gqalfg => s_crhox_gqalfg, &
         gqfg => s_crhox_gqfg, &
         htfg => s_crhox_htfg, &
         hydrfg => s_crhox_hydrfg, &
         ibod => s_crhox_ibod, &
         idofp => s_crhox_idofp, &
         idox => s_crhox_idox, &
         iodfp => s_crhox_iodfp, &
         ivl1 => s_crhox_ivl1, &
         kbod20 => s_crhox_kbod20, &
         kodset => s_crhox_kodset, &
         korea => s_crhox_korea, &
         len => s_crhox_len, &
         lkfg => s_crhox_lkfg, &
         messu => s_crhox_messu, &
         msgfl => s_crhox_msgfl, &
         nexits => s_crhox_nexits, &
         obod => s_crhox_obod, &
         odox => s_crhox_odox, &
         oxcf1 => s_crhox_oxcf1, &
         oxcf1x => s_crhox_oxcf1x, &
         oxcf2 => s_crhox_oxcf2, &
         oxcf2x => s_crhox_oxcf2x, &
         oxcf3 => s_crhox_oxcf3, &
         oxcf3x => s_crhox_oxcf3x, &
         oxcf4 => s_crhox_oxcf4, &
         oxcf4x => s_crhox_oxcf4x, &
         oxfg => s_crhox_oxfg, &
         oxif => s_crhox_oxif, &
         oxpm1 => s_crhox_reamfg, &
         oxpm2 => s_crhox_oxpm2, &
         oxpm3 => s_crhox_oxpm3, &
         oxpm4 => s_crhox_oxpm4, &
         oxst => s_crhox_oxst, &
         oxst2 => s_crhox_oxst2, &
         oxstx => s_crhox_oxstx, &
         oxwcnt => s_crhox_oxwcnt, &
         pflag => s_crhox_pflag, &
         prcdox => s_crhox_prcdox, &
         prec => s_crhox_prec, &
         precfp => s_crhox_precfp, &
         rbod => s_crhox_rbod, &
         rchno => s_crhox_rchno, &
         rcoxfp => s_crhox_rcoxfp, &
         rdox => s_crhox_rdox, &
         readox => s_crhox_readox, &
         reak => s_crhox_reak, &
         reakt => s_crhox_reakt, &
         reamfg => s_crhox_reamfg, &
         robod => s_crhox_robod, &
         rodox => s_crhox_rodox, &
         sarea => s_crhox_sarea, &
         satdo => s_crhox_satdo, &
         satfp => s_crhox_satfp, &
         scrfac => s_crhox_scrfac, &
         snkbod => s_crhox_snkbod, &
         sovol => s_crhox_sovol, &
         srovol => s_crhox_srovol, &
         stcor => s_crhox_stcor, &
         tcben => s_crhox_tcben, &
         tcbod => s_crhox_tcbod, &
         tcginv => s_crhox_tcginv, &
         totbod => s_crhox_totbod, &
         totdox => s_crhox_totdox, &
         tw => s_crhox_tw, &
         uunits => s_crhox_uunits, &
         vol => s_crhox_vol, &
         vols => s_crhox_vols, &
         wdfp => s_crhox_wdfp, &
         wind => s_crhox_wind
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         avdepe, avvele, bendox, benod, benrfg, bflag, bnrbod, bod, boddox, bodox, brbod, cforea, &
         cfpres, datim, &
         decbod, delt60, delth, delts, depcor, dopfg, dox, elev, eovol, erovol, expod, expred, &
         exprel, exprev, &
         gatfp, gatmp, gqalfg, gqfg, htfg, hydrfg, ibod, idofp, idox, iodfp, ivl1, kbod20, kodset&
         , korea, len, lkfg, &
         messu, msgfl, nexits, obod, odox, oxcf1, oxcf1x, oxcf2, oxcf2x, oxcf3, oxcf3x, oxcf4, &
         oxcf4x, oxfg, oxif, &
         oxpm1, oxpm2, oxpm3, oxpm4, oxst, oxst2, oxstx, oxwcnt, pflag, prcdox, prec, precfp, &
         rbod, rchno, rcoxfp, &
         rdox, readox, reak, reakt, reamfg, robod, rodox, sarea, satdo, satfp, scrfac, snkbod, &
         sovol, srovol, stcor, &
         tcben, tcbod, tcginv, totbod, totdox, tw, uunits, vol, vols, wdfp, wind
END MODULE hspf_scratch_crhox

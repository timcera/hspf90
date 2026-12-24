MODULE hspf_scratch_cplps_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CPLPS_STORAGE.INC'
END MODULE hspf_scratch_cplps_storage

MODULE hspf_scratch_cplps
   USE hspf_scratch_cplps_storage, ONLY: &
         aco2p => s_cplps_aco2p, aco2pm => s_cplps_aco2pm, adoxp => s_cplps_adoxp, adoxpm => s_cplps_adoxpm, &
         agwli => s_cplps_agwli, agwo => s_cplps_agwo, alcofp => s_cplps_alcofp, aldofp => s_cplps_aldofp, &
         alico2 => s_cplps_alico2, alidox => s_cplps_alidox, alifp => s_cplps_alifp, alitfp => s_cplps_alitfp, &
         alitmp => s_cplps_alitmp, aocdfp => s_cplps_aocdfp, aocdmx => s_cplps_aocdmx, aoco2 => s_cplps_aoco2, &
         aoco2m => s_cplps_aoco2m, aodofp => s_cplps_aodofp, aodomx => s_cplps_aodomx, aodox => s_cplps_aodox, &
         aodoxm => s_cplps_aodoxm, aofp => s_cplps_aofp, aoht => s_cplps_aoht, aohtfp => s_cplps_aohtfp, &
         aotfp => s_cplps_aotfp, aotmp => s_cplps_aotmp, bflag => s_cplps_bflag, csnofg => s_cplps_csnofg, &
         datim => s_cplps_datim, day => s_cplps_day, dayfg => s_cplps_dayfg, elevgc => s_cplps_elevgc, &
         gcvfg => s_cplps_gcvfg, gdvfg => s_cplps_gdvfg, ico2p => s_cplps_ico2p, ico2pm => s_cplps_ico2pm, &
         icvfg => s_cplps_icvfg, idoxp => s_cplps_idoxp, idoxpm => s_cplps_idoxpm, idvfg => s_cplps_idvfg, &
         ifwli => s_cplps_ifwli, ifwo => s_cplps_ifwo, ilcofp => s_cplps_ilcofp, ildofp => s_cplps_ildofp, &
         ilico2 => s_cplps_ilico2, ilidox => s_cplps_ilidox, ilifp => s_cplps_ilifp, ilitfp => s_cplps_ilitfp, &
         ilitmp => s_cplps_ilitmp, iocdfp => s_cplps_iocdfp, iocdmx => s_cplps_iocdmx, ioco2 => s_cplps_ioco2, &
         ioco2m => s_cplps_ioco2m, iodofp => s_cplps_iodofp, iodomx => s_cplps_iodomx, iodox => s_cplps_iodox, &
         iodoxm => s_cplps_iodoxm, iofp => s_cplps_iofp, ioht => s_cplps_ioht, iohtfp => s_cplps_iohtfp, &
         iotfp => s_cplps_iotfp, iotmp => s_cplps_iotmp, ivl1 => s_cplps_ivl1, lgtfp => s_cplps_lgtfp, &
         lgtmp => s_cplps_lgtmp, lifac => s_cplps_lifac, lsno => s_cplps_lsno, messu => s_cplps_messu, &
         mon => s_cplps_mon, msgfl => s_cplps_msgfl, ndays => s_cplps_ndays, nxtmon => s_cplps_nxtmon, &
         pflag => s_cplps_pflag, pgcf1 => s_cplps_pgcf1, pgcf2 => s_cplps_pgcf2, pgpm1 => s_cplps_pgpm1, &
         pgst1 => s_cplps_pgst1, pgst2 => s_cplps_pgst2, pocdmx => s_cplps_pocdmx, poco2m => s_cplps_poco2m, &
         podomx => s_cplps_podomx, podoxm => s_cplps_podoxm, poht => s_cplps_poht, pohtfp => s_cplps_pohtfp, &
         pstfg => s_cplps_pstfg, pwatfg => s_cplps_pwatfg, sedfg => s_cplps_sedfg, slcofp => s_cplps_slcofp, &
         sldofp => s_cplps_sldofp, slico2 => s_cplps_slico2, slidox => s_cplps_slidox, slifp => s_cplps_slifp, &
         slitfp => s_cplps_slitfp, slitmp => s_cplps_slitmp, sltfp => s_cplps_sltfp, sltmp => s_cplps_sltmp, &
         snowfg => s_cplps_snowfg, socdfp => s_cplps_socdfp, socdmx => s_cplps_socdmx, soco2 => s_cplps_soco2, &
         soco2m => s_cplps_soco2m, sodofp => s_cplps_sodofp, sodomx => s_cplps_sodomx, sodox => s_cplps_sodox, &
         sodoxm => s_cplps_sodoxm, sofp => s_cplps_sofp, soht => s_cplps_soht, sohtfp => s_cplps_sohtfp, &
         sotfp => s_cplps_sotfp, sotmp => s_cplps_sotmp, surli => s_cplps_surli, suro => s_cplps_suro, &
         ultfp => s_cplps_ultfp, ultmp => s_cplps_ultmp, uunits => s_cplps_uunits, wyfp => s_cplps_wyfp, &
         wyield => s_cplps_wyield
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         aco2p, aco2pm, adoxp, adoxpm, agwli, agwo, alcofp, aldofp, alico2, alidox, alifp, alitfp&
         , alitmp, aocdfp, &
         aocdmx, aoco2, aoco2m, aodofp, aodomx, aodox, aodoxm, aofp, aoht, aohtfp, aotfp, aotmp, &
         bflag, csnofg, &
         datim, day, dayfg, elevgc, gcvfg, gdvfg, ico2p, ico2pm, icvfg, idoxp, idoxpm, idvfg, &
         ifwli, ifwo, ilcofp, &
         ildofp, ilico2, ilidox, ilifp, ilitfp, ilitmp, iocdfp, iocdmx, ioco2, ioco2m, iodofp, &
         iodomx, iodox, &
         iodoxm, iofp, ioht, iohtfp, iotfp, iotmp, ivl1, lgtfp, lgtmp, lifac, lsno, messu, mon, &
         msgfl, ndays, &
         nxtmon, pflag, pgcf1, pgcf2, pgpm1, pgst1, pgst2, pocdmx, poco2m, podomx, podoxm, poht, &
         pohtfp, pstfg, &
         pwatfg, sedfg, slcofp, sldofp, slico2, slidox, slifp, slitfp, slitmp, sltfp, sltmp, &
         snowfg, socdfp, socdmx, &
         soco2, soco2m, sodofp, sodomx, sodox, sodoxm, sofp, soht, sohtfp, sotfp, sotmp, surli, &
         suro, ultfp, ultmp, &
         uunits, wyfp, wyield
END MODULE hspf_scratch_cplps

MODULE hspf_scratch_cplps
   USE hspf_scratch_state, ONLY: &
         & aco2p => s_cplps_aco2p, aco2pm => s_cplps_aco2pm, adoxp => s_cplps_adoxp, adoxpm => &
         s_cplps_adoxpm, &
         & agfg => s_cplps_agfg, agwli => s_cplps_agwli, agwo => s_cplps_agwo, airtfg => &
         s_cplps_airtfg, &
         & alcofp => s_cplps_alcofp, aldofp => s_cplps_aldofp, alico2 => s_cplps_alico2, alidox => &
         s_cplps_alidox, &
         & alifp => s_cplps_alifp, alitfp => s_cplps_alitfp, alitmp => s_cplps_alitmp, aocdfp => &
         s_cplps_aocdfp, &
         & aocdmx => s_cplps_aocdmx, aoco2 => s_cplps_aoco2, aoco2m => s_cplps_aoco2m, aodofp => &
         s_cplps_aodofp, &
         & aodomx => s_cplps_aodomx, aodox => s_cplps_aodox, aodoxm => s_cplps_aodoxm, aofp => &
         s_cplps_aofp, &
         & aoht => s_cplps_aoht, aohtfp => s_cplps_aohtfp, aotfp => s_cplps_aotfp, aotmp => &
         s_cplps_aotmp, &
         & asvec => s_cplps_asvec, bflag => s_cplps_bflag, bivl => s_cplps_bivl, bivlno => &
         s_cplps_bivlno, &
         & bunit => s_cplps_bunit, byrend => s_cplps_byrend, csnofg => s_cplps_csnofg, datim => &
         s_cplps_datim, &
         & day => s_cplps_day, dayfg => s_cplps_dayfg, delt => s_cplps_delt, delt5 => &
         s_cplps_delt5, &
         & delt60 => s_cplps_delt60, dum1 => s_cplps_dum1, dum10 => s_cplps_dum10, dum11 => &
         s_cplps_dum11, &
         & dum2 => s_cplps_dum2, dum3 => s_cplps_dum3, dum4 => s_cplps_dum4, dum5 => s_cplps_dum5, &
         & dum6 => s_cplps_dum6, dum7 => s_cplps_dum7, dum8 => s_cplps_dum8, dum9 => s_cplps_dum9, &
         & dumgen => s_cplps_dumgen, dumper => s_cplps_dumper, dumw => s_cplps_dumw, ebyrfg => &
         s_cplps_ebyrfg, &
         & edayfg => s_cplps_edayfg, elevgc => s_cplps_elevgc, emonfg => s_cplps_emonfg, epyrfg => &
         s_cplps_epyrfg, &
         & gcvfg => s_cplps_gcvfg, gdvfg => s_cplps_gdvfg, hr => s_cplps_hr, hrfg => s_cplps_hrfg, &
         & ico2p => s_cplps_ico2p, ico2pm => s_cplps_ico2pm, icvfg => s_cplps_icvfg, idoxp => &
         s_cplps_idoxp, &
         & idoxpm => s_cplps_idoxpm, idvfg => s_cplps_idvfg, ifwli => s_cplps_ifwli, ifwo => &
         s_cplps_ifwo, &
         & ilcofp => s_cplps_ilcofp, ildofp => s_cplps_ildofp, ilico2 => s_cplps_ilico2, ilidox => &
         s_cplps_ilidox, &
         & ilifp => s_cplps_ilifp, ilitfp => s_cplps_ilitfp, ilitmp => s_cplps_ilitmp, iocdfp => &
         s_cplps_iocdfp, &
         & iocdmx => s_cplps_iocdmx, ioco2 => s_cplps_ioco2, ioco2m => s_cplps_ioco2m, iodofp => &
         s_cplps_iodofp, &
         & iodomx => s_cplps_iodomx, iodox => s_cplps_iodox, iodoxm => s_cplps_iodoxm, iofp => &
         s_cplps_iofp, &
         & ioht => s_cplps_ioht, iohtfp => s_cplps_iohtfp, iotfp => s_cplps_iotfp, iotmp => &
         s_cplps_iotmp, &
         & iunits => s_cplps_iunits, ivl => s_cplps_ivl, ivl1 => s_cplps_ivl1, lgtfp => &
         s_cplps_lgtfp, &
         & lgtmp => s_cplps_lgtmp, lifac => s_cplps_lifac, lsid => s_cplps_lsid, lsno => &
         s_cplps_lsno, &
         & messu => s_cplps_messu, min => s_cplps_min, mon => s_cplps_mon, msgfl => s_cplps_msgfl, &
         & mstlfg => s_cplps_mstlfg, nday => s_cplps_nday, ndays => s_cplps_ndays, nitrfg => &
         s_cplps_nitrfg, &
         & nxtmon => s_cplps_nxtmon, ounits => s_cplps_ounits, perbfg => s_cplps_perbfg, perpfg => &
         s_cplps_perpfg, &
         & pestfg => s_cplps_pestfg, pflag => s_cplps_pflag, pgcf1 => s_cplps_pgcf1, pgcf1x => &
         s_cplps_pgcf1x, &
         & pgcf2 => s_cplps_pgcf2, pgcf2x => s_cplps_pgcf2x, pgpm1 => s_cplps_pgpm1, pgst1 => &
         s_cplps_pgst1, &
         & pgst1x => s_cplps_pgst1x, pgst2 => s_cplps_pgst2, pgst2x => s_cplps_pgst2x, phosfg => &
         s_cplps_phosfg, &
         & pivl => s_cplps_pivl, pivlno => s_cplps_pivlno, pocdmx => s_cplps_pocdmx, poco2m => &
         s_cplps_poco2m, &
         & podomx => s_cplps_podomx, podoxm => s_cplps_podoxm, poht => s_cplps_poht, pohtfp => &
         s_cplps_pohtfp, &
         & pqalfg => s_cplps_pqalfg, pstfg => s_cplps_pstfg, punit => s_cplps_punit, pwatfg => &
         s_cplps_pwatfg, &
         & pwcf1 => s_cplps_pwcf1, pwgfg => s_cplps_pwgfg, pwif => s_cplps_pwif, pyrend => &
         s_cplps_pyrend, &
         & sedfg => s_cplps_sedfg, slcofp => s_cplps_slcofp, sldofp => s_cplps_sldofp, slico2 => &
         s_cplps_slico2, &
         & slidox => s_cplps_slidox, slifp => s_cplps_slifp, slitfp => s_cplps_slitfp, slitmp => &
         s_cplps_slitmp, &
         & sltfp => s_cplps_sltfp, sltmp => s_cplps_sltmp, sncf1 => s_cplps_sncf1, snowfg => &
         s_cplps_snowfg, &
         & socdfp => s_cplps_socdfp, socdmx => s_cplps_socdmx, soco2 => s_cplps_soco2, soco2m => &
         s_cplps_soco2m, &
         & sodofp => s_cplps_sodofp, sodomx => s_cplps_sodomx, sodox => s_cplps_sodox, sodoxm => &
         s_cplps_sodoxm, &
         & sofp => s_cplps_sofp, soht => s_cplps_soht, sohtfp => s_cplps_sohtfp, sotfp => &
         s_cplps_sotfp, &
         & sotmp => s_cplps_sotmp, spafp => s_cplps_spafp, spaknd => s_cplps_spaknd, spivl => &
         s_cplps_spivl, &
         & spnund => s_cplps_spnund, spopno => s_cplps_spopno, spout => s_cplps_spout, stfg => &
         s_cplps_stfg, &
         & surli => s_cplps_surli, suro => s_cplps_suro, timfg => s_cplps_timfg, tracfg => &
         s_cplps_tracfg, &
         & ultfp => s_cplps_ultfp, ultmp => s_cplps_ultmp, unit => s_cplps_unit, uunits => &
         s_cplps_uunits, &
         & wyfp => s_cplps_wyfp, wyield => s_cplps_wyield, yr => s_cplps_yr, maxosv, &
         & mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & aco2p, aco2pm, adoxp, adoxpm, agfg, agwli, agwo, airtfg, &
         & alcofp, aldofp, alico2, alidox, alifp, alitfp, alitmp, aocdfp, &
         & aocdmx, aoco2, aoco2m, aodofp, aodomx, aodox, aodoxm, aofp, &
         & aoht, aohtfp, aotfp, aotmp, asvec, bflag, bivl, bivlno, &
         & bunit, byrend, csnofg, datim, day, dayfg, delt, delt5, &
         & delt60, dum1, dum10, dum11, dum2, dum3, dum4, dum5, &
         & dum6, dum7, dum8, dum9, dumgen, dumper, dumw, ebyrfg, &
         & edayfg, elevgc, emonfg, epyrfg, gcvfg, gdvfg, hr, hrfg, &
         & ico2p, ico2pm, icvfg, idoxp, idoxpm, idvfg, ifwli, ifwo, &
         & ilcofp, ildofp, ilico2, ilidox, ilifp, ilitfp, ilitmp, iocdfp, &
         & iocdmx, ioco2, ioco2m, iodofp, iodomx, iodox, iodoxm, iofp, &
         & ioht, iohtfp, iotfp, iotmp, iunits, ivl, ivl1, lgtfp, &
         & lgtmp, lifac, lsid, lsno, messu, min, mon, msgfl, &
         & mstlfg, nday, ndays, nitrfg, nxtmon, ounits, perbfg, perpfg, &
         & pestfg, pflag, pgcf1, pgcf1x, pgcf2, pgcf2x, pgpm1, pgst1, &
         & pgst1x, pgst2, pgst2x, phosfg, pivl, pivlno, pocdmx, poco2m, &
         & podomx, podoxm, poht, pohtfp, pqalfg, pstfg, punit, pwatfg, &
         & pwcf1, pwgfg, pwif, pyrend, sedfg, slcofp, sldofp, slico2, &
         & slidox, slifp, slitfp, slitmp, sltfp, sltmp, sncf1, snowfg, &
         & socdfp, socdmx, soco2, soco2m, sodofp, sodomx, sodox, sodoxm, &
         & sofp, soht, sohtfp, sotfp, sotmp, spafp, spaknd, spivl, &
         & spnund, spopno, spout, stfg, surli, suro, timfg, tracfg, &
         & ultfp, ultmp, unit, uunits, wyfp, wyield, yr, maxosv, &
         & mxcat, mxcusr, mxexit
END MODULE hspf_scratch_cplps

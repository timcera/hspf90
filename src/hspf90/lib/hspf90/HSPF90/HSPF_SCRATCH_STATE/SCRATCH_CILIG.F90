MODULE hspf_scratch_cilig
   USE hspf_scratch_state, ONLY: &
         airtc => s_cilig_airtc, &
         airtfg => s_cilig_airtfg, &
         airtfp => s_cilig_airtfp, &
         airtmp => s_cilig_airtmp, &
         asvec => s_cilig_asvec, &
         awtf => s_cilig_awtf, &
         awtfm => s_cilig_awtfm, &
         bflag => s_cilig_bflag, &
         bivl => s_cilig_bivl, &
         bivlno => s_cilig_bivlno, &
         bunit => s_cilig_bunit, &
         bwtf => s_cilig_bwtf, &
         bwtfm => s_cilig_bwtfm, &
         byrend => s_cilig_byrend, &
         csnofg => s_cilig_csnofg, &
         datim => s_cilig_datim, &
         day => s_cilig_day, &
         dayfg => s_cilig_dayfg, &
         delt => s_cilig_delt, &
         delt60 => s_cilig_delt60, &
         dum1 => s_cilig_dum1, &
         dum10 => s_cilig_dum10, &
         dum2 => s_cilig_dum2, &
         dum3 => s_cilig_dum3, &
         dum4 => s_cilig_dum4, &
         dum5 => s_cilig_dum5, &
         dum6 => s_cilig_dum6, &
         dum7 => s_cilig_dum7, &
         dum8 => s_cilig_dum8, &
         dum9 => s_cilig_dum9, &
         dumgen => s_cilig_dumgen, &
         dumimp => s_cilig_dumimp, &
         dumw => s_cilig_dumw, &
         dumx => s_cilig_dumx, &
         dumy => s_cilig_dumy, &
         dumz => s_cilig_dumz, &
         ebyrfg => s_cilig_ebyrfg, &
         edayfg => s_cilig_edayfg, &
         elevgc => s_cilig_elevgc, &
         emonfg => s_cilig_emonfg, &
         epyrfg => s_cilig_epyrfg, &
         hr => s_cilig_hr, &
         hrfg => s_cilig_hrfg, &
         igcf1 => s_cilig_igcf1, &
         igcf1x => s_cilig_igcf1x, &
         igst1 => s_cilig_igst1, &
         igst1x => s_cilig_igst1x, &
         impbfg => s_cilig_impbfg, &
         imppfg => s_cilig_imppfg, &
         iqalfg => s_cilig_iqalfg, &
         iunits => s_cilig_iunits, &
         ivl => s_cilig_ivl, &
         ivl1 => s_cilig_ivl1, &
         iwatfg => s_cilig_iwatfg, &
         iwcf1 => s_cilig_iwcf1, &
         iwgfg => s_cilig_iwgfg, &
         iwif => s_cilig_iwif, &
         lifac => s_cilig_lifac, &
         lsid => s_cilig_lsid, &
         lsno => s_cilig_lsno, &
         messu => s_cilig_messu, &
         min => s_cilig_min, &
         mon => s_cilig_mon, &
         msgfl => s_cilig_msgfl, &
         nday => s_cilig_nday, &
         ndays => s_cilig_ndays, &
         nxtmon => s_cilig_nxtmon, &
         ounits => s_cilig_ounits, &
         pflag => s_cilig_pflag, &
         pivl => s_cilig_pivl, &
         pivlno => s_cilig_pivlno, &
         punit => s_cilig_punit, &
         pyrend => s_cilig_pyrend, &
         slcofp => s_cilig_slcofp, &
         sldfg => s_cilig_sldfg, &
         sldofp => s_cilig_sldofp, &
         slico2 => s_cilig_slico2, &
         slidox => s_cilig_slidox, &
         slifp => s_cilig_slifp, &
         slitfp => s_cilig_slitfp, &
         slitmp => s_cilig_slitmp, &
         sncf1 => s_cilig_sncf1, &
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
         spafp => s_cilig_spafp, &
         spaknd => s_cilig_spaknd, &
         spivl => s_cilig_spivl, &
         spnund => s_cilig_spnund, &
         spopno => s_cilig_spopno, &
         spout => s_cilig_spout, &
         stfg => s_cilig_stfg, &
         surli => s_cilig_surli, &
         suro => s_cilig_suro, &
         timfg => s_cilig_timfg, &
         unit => s_cilig_unit, &
         uunits => s_cilig_uunits, &
         wtfvfg => s_cilig_wtfvfg, &
         wyfp => s_cilig_wyfp, &
         wyield => s_cilig_wyield, &
         yr => s_cilig_yr, &
         maxosv, &
         mxcat, &
         mxcusr, &
         mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: airtc, airtfg, airtfp, airtmp, asvec, awtf, awtfm, bflag, bivl, bivlno, bunit, bwtf, &
         bwtfm, &
         byrend, csnofg, datim, day, dayfg, delt, delt60, dum1, dum10, dum2, dum3, dum4, dum5, dum6&
         , dum7, &
         dum8, dum9, dumgen, dumimp, dumw, dumx, dumy, dumz, ebyrfg, edayfg, elevgc, emonfg, epyrfg&
         , hr, hrfg&
         , igcf1, igcf1x, igst1, igst1x, impbfg, imppfg, iqalfg, iunits, ivl, ivl1, iwatfg, iwcf1, &
         iwgfg, &
         iwif, lifac, lsid, lsno, messu, min, mon, msgfl, nday, ndays, nxtmon, ounits, pflag, pivl, &
         pivlno, &
         punit, pyrend, slcofp, sldfg, sldofp, slico2, slidox, slifp, slitfp, slitmp, sncf1, snowfg&
         , socdfp, &
         socdmx, soco2, soco2m, sodofp, sodomx, sodox, sodoxm, sofp, soht, sohtfp, sotfp, sotmp, &
         spafp, &
         spaknd, spivl, spnund, spopno, spout, stfg, surli, suro, timfg, unit, uunits, wtfvfg, wyfp&
         , wyield, &
         yr, maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_cilig

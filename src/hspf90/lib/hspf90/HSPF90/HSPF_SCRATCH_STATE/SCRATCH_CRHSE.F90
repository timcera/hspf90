MODULE hspf_scratch_crhse
   USE hspf_scratch_state, ONLY: &
         & acidfg => s_crhse_acidfg, adfg => s_crhse_adfg, asvec => s_crhse_asvec, aux3fg => &
         s_crhse_aux3fg, &
         & avdep => s_crhse_avdep, avdfp => s_crhse_avdfp, avvel => s_crhse_avvel, avvfp => &
         s_crhse_avvfp, &
         & bddpfp => s_crhse_bddpfp, beddep => s_crhse_beddep, bedwid => s_crhse_bedwid, bedwrn => &
         s_crhse_bedwrn, &
         & bflag => s_crhse_bflag, bivl => s_crhse_bivl, bivlno => s_crhse_bivlno, bunit => &
         s_crhse_bunit, &
         & byrend => s_crhse_byrend, consfg => s_crhse_consfg, datim => s_crhse_datim, day => &
         s_crhse_day, &
         & dayfg => s_crhse_dayfg, db50 => s_crhse_db50, db50e => s_crhse_db50e, db50m => &
         s_crhse_db50m, &
         & delt => s_crhse_delt, delt60 => s_crhse_delt60, delth => s_crhse_delth, delts => &
         s_crhse_delts, &
         & depscr => s_crhse_depscr, depsfp => s_crhse_depsfp, dum1 => s_crhse_dum1, dum10 => &
         s_crhse_dum10, &
         & dum11 => s_crhse_dum11, dum12 => s_crhse_dum12, dum13 => s_crhse_dum13, dum14 => &
         s_crhse_dum14, &
         & dum15 => s_crhse_dum15, dum2 => s_crhse_dum2, dum3 => s_crhse_dum3, dum4 => &
         s_crhse_dum4, &
         & dum5 => s_crhse_dum5, dum6 => s_crhse_dum6, dum7 => s_crhse_dum7, dum8 => s_crhse_dum8, &
         & dum9 => s_crhse_dum9, dumgen => s_crhse_dumgen, dumrch => s_crhse_dumrch, dumrsd => &
         s_crhse_dumrsd, &
         & dumy => s_crhse_dumy, dumz => s_crhse_dumz, ebyrfg => s_crhse_ebyrfg, edayfg => &
         s_crhse_edayfg, &
         & emonfg => s_crhse_emonfg, eovol => s_crhse_eovol, epyrfg => s_crhse_epyrfg, erovol => &
         s_crhse_erovol, &
         & gqfg => s_crhse_gqfg, hr => s_crhse_hr, hrad => s_crhse_hrad, hradfp => s_crhse_hradfp, &
         & hrfg => s_crhse_hrfg, htfg => s_crhse_htfg, hydrfg => s_crhse_hydrfg, ised => &
         s_crhse_ised, &
         & iunits => s_crhse_iunits, ivl => s_crhse_ivl, ivl1 => s_crhse_ivl1, len => s_crhse_len, &
         & lkfg => s_crhse_lkfg, messu => s_crhse_messu, min => s_crhse_min, mon => s_crhse_mon, &
         & msgfl => s_crhse_msgfl, nday => s_crhse_nday, ndays => s_crhse_ndays, nexits => &
         s_crhse_nexits, &
         & nutfg => s_crhse_nutfg, nxtmon => s_crhse_nxtmon, osed => s_crhse_osed, osedfp => &
         s_crhse_osedfp, &
         & ounits => s_crhse_ounits, oxfg => s_crhse_oxfg, pflag => s_crhse_pflag, phfg => &
         s_crhse_phfg, &
         & pivl => s_crhse_pivl, pivlno => s_crhse_pivlno, plkfg => s_crhse_plkfg, por => &
         s_crhse_por, &
         & punit => s_crhse_punit, pyrend => s_crhse_pyrend, rchbfg => s_crhse_rchbfg, rchid => &
         s_crhse_rchid, &
         & rchno => s_crhse_rchno, rchpfg => s_crhse_rchpfg, rcsdfp => s_crhse_rcsdfp, ro => &
         s_crhse_ro, &
         & rofp => s_crhse_rofp, rosdfp => s_crhse_rosdfp, rosed => s_crhse_rosed, rsed => &
         s_crhse_rsed, &
         & rsedfp => s_crhse_rsedfp, rssed => s_crhse_rssed, sandfg => s_crhse_sandfg, sdcf1 => &
         s_crhse_sdcf1, &
         & sdcf2 => s_crhse_sdcf2, sdcf3 => s_crhse_sdcf3, sdecnt => s_crhse_sdecnt, sdgpm => &
         s_crhse_sdgpm, &
         & sdif => s_crhse_sdif, sdiffp => s_crhse_sdiffp, sdpm => s_crhse_sdpm, sdst => &
         s_crhse_sdst, &
         & sdwct1 => s_crhse_sdwct1, sdwct2 => s_crhse_sdwct2, sedfg => s_crhse_sedfg, slope => &
         s_crhse_slope, &
         & sovol => s_crhse_sovol, spafp => s_crhse_spafp, spaknd => s_crhse_spaknd, spivl => &
         s_crhse_spivl, &
         & spnund => s_crhse_spnund, spopno => s_crhse_spopno, spout => s_crhse_spout, srovol => &
         s_crhse_srovol, &
         & ssed => s_crhse_ssed, ssedfp => s_crhse_ssedfp, stcor => s_crhse_stcor, stfg => &
         s_crhse_stfg, &
         & tau => s_crhse_tau, taufp => s_crhse_taufp, timfg => s_crhse_timfg, tsed => &
         s_crhse_tsed, &
         & tsedfp => s_crhse_tsedfp, tw => s_crhse_tw, twfp => s_crhse_twfp, twid => s_crhse_twid, &
         & twidfp => s_crhse_twidfp, unit => s_crhse_unit, uunits => s_crhse_uunits, vol => &
         s_crhse_vol, &
         & volfp => s_crhse_volfp, vols => s_crhse_vols, wsande => s_crhse_wsande, yr => &
         s_crhse_yr, &
         & maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & acidfg, adfg, asvec, aux3fg, avdep, avdfp, avvel, avvfp, &
         & bddpfp, beddep, bedwid, bedwrn, bflag, bivl, bivlno, bunit, &
         & byrend, consfg, datim, day, dayfg, db50, db50e, db50m, &
         & delt, delt60, delth, delts, depscr, depsfp, dum1, dum10, &
         & dum11, dum12, dum13, dum14, dum15, dum2, dum3, dum4, &
         & dum5, dum6, dum7, dum8, dum9, dumgen, dumrch, dumrsd, &
         & dumy, dumz, ebyrfg, edayfg, emonfg, eovol, epyrfg, erovol, &
         & gqfg, hr, hrad, hradfp, hrfg, htfg, hydrfg, ised, &
         & iunits, ivl, ivl1, len, lkfg, messu, min, mon, &
         & msgfl, nday, ndays, nexits, nutfg, nxtmon, osed, osedfp, &
         & ounits, oxfg, pflag, phfg, pivl, pivlno, plkfg, por, &
         & punit, pyrend, rchbfg, rchid, rchno, rchpfg, rcsdfp, ro, &
         & rofp, rosdfp, rosed, rsed, rsedfp, rssed, sandfg, sdcf1, &
         & sdcf2, sdcf3, sdecnt, sdgpm, sdif, sdiffp, sdpm, sdst, &
         & sdwct1, sdwct2, sedfg, slope, sovol, spafp, spaknd, spivl, &
         & spnund, spopno, spout, srovol, ssed, ssedfp, stcor, stfg, &
         & tau, taufp, timfg, tsed, tsedfp, tw, twfp, twid, &
         & twidfp, unit, uunits, vol, volfp, vols, wsande, yr, &
         & maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_crhse

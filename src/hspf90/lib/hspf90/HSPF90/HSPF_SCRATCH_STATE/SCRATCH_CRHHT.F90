MODULE hspf_scratch_crhht
   USE hspf_scratch_state, ONLY: &
         & acidfg => s_crhht_acidfg, adfg => s_crhht_adfg, airtfp => s_crhht_airtfp, airtmp => &
         s_crhht_airtmp, &
         & asvec => s_crhht_asvec, athtfp => s_crhht_athtfp, avdep => s_crhht_avdep, avdfp => &
         s_crhht_avdfp, &
         & bedflg => s_crhht_bedflg, bflag => s_crhht_bflag, bivl => s_crhht_bivl, bivlno => &
         s_crhht_bivlno, &
         & bunit => s_crhht_bunit, byrend => s_crhht_byrend, ccfp => s_crhht_ccfp, cfpres => &
         s_crhht_cfpres, &
         & cfsaex => s_crhht_cfsaex, cloud => s_crhht_cloud, consfg => s_crhht_consfg, datim => &
         s_crhht_datim, &
         & day => s_crhht_day, dayfg => s_crhht_dayfg, delh => s_crhht_delh, delt => s_crhht_delt, &
         & delt60 => s_crhht_delt60, delts => s_crhht_delts, deltt => s_crhht_deltt, dewfp => &
         s_crhht_dewfp, &
         & dewtmp => s_crhht_dewtmp, dsolar => s_crhht_dsolar, dsolfp => s_crhht_dsolfp, dum1 => &
         s_crhht_dum1, &
         & dum2 => s_crhht_dum2, dum3 => s_crhht_dum3, dum4 => s_crhht_dum4, dum5 => s_crhht_dum5, &
         & dum6 => s_crhht_dum6, dum7 => s_crhht_dum7, dum8 => s_crhht_dum8, dumgen => &
         s_crhht_dumgen, &
         & dumrch => s_crhht_dumrch, dumy => s_crhht_dumy, dumz => s_crhht_dumz, ebyrfg => &
         s_crhht_ebyrfg, &
         & edayfg => s_crhht_edayfg, eldat => s_crhht_eldat, elev => s_crhht_elev, emonfg => &
         s_crhht_emonfg, &
         & eovol => s_crhht_eovol, epyrfg => s_crhht_epyrfg, erovol => s_crhht_erovol, gatfp => &
         s_crhht_gatfp, &
         & gatmp => s_crhht_gatmp, gqfg => s_crhht_gqfg, hr => s_crhht_hr, hrfg => s_crhht_hrfg, &
         & htcf2 => s_crhht_htcf2, htcf3 => s_crhht_htcf3, htcf4 => s_crhht_htcf4, htcf4x => &
         s_crhht_htcf4x, &
         & htexch => s_crhht_htexch, htfg => s_crhht_htfg, htif => s_crhht_htif, htpm => &
         s_crhht_htpm, &
         & htst => s_crhht_htst, htst2 => s_crhht_htst2, htwcnt => s_crhht_htwcnt, hydrfg => &
         s_crhht_hydrfg, &
         & iheat => s_crhht_iheat, ihtfp => s_crhht_ihtfp, iunits => s_crhht_iunits, ivl => &
         s_crhht_ivl, &
         & ivl1 => s_crhht_ivl1, katrad => s_crhht_katrad, kcond => s_crhht_kcond, kevap => &
         s_crhht_kevap, &
         & kgrnd => s_crhht_kgrnd, kmud => s_crhht_kmud, lapse => s_crhht_lapse, lkfg => &
         s_crhht_lkfg, &
         & messu => s_crhht_messu, min => s_crhht_min, mon => s_crhht_mon, msgfl => s_crhht_msgfl, &
         & muddep => s_crhht_muddep, nday => s_crhht_nday, ndays => s_crhht_ndays, nexits => &
         s_crhht_nexits, &
         & nutfg => s_crhht_nutfg, nxtmon => s_crhht_nxtmon, oheat => s_crhht_oheat, ohtfp => &
         s_crhht_ohtfp, &
         & ounits => s_crhht_ounits, oxfg => s_crhht_oxfg, pflag => s_crhht_pflag, phfg => &
         s_crhht_phfg, &
         & pivl => s_crhht_pivl, pivlno => s_crhht_pivlno, plkfg => s_crhht_plkfg, prec => &
         s_crhht_prec, &
         & precfp => s_crhht_precfp, punit => s_crhht_punit, pyrend => s_crhht_pyrend, qbed => &
         s_crhht_qbed, &
         & qcon => s_crhht_qcon, qevap => s_crhht_qevap, qlongw => s_crhht_qlongw, qprec => &
         s_crhht_qprec, &
         & qsolar => s_crhht_qsolar, qtotal => s_crhht_qtotal, rchbfg => s_crhht_rchbfg, rchid => &
         s_crhht_rchid, &
         & rchno => s_crhht_rchno, rchpfg => s_crhht_rchpfg, rchtfp => s_crhht_rchtfp, rheat => &
         s_crhht_rheat, &
         & roheat => s_crhht_roheat, rohtfp => s_crhht_rohtfp, sedfg => s_crhht_sedfg, shadfg => &
         s_crhht_shadfg, &
         & shdfac => s_crhht_shdfac, shdfp => s_crhht_shdfp, solfp => s_crhht_solfp, solrad => &
         s_crhht_solrad, &
         & sovol => s_crhht_sovol, spafp => s_crhht_spafp, spaknd => s_crhht_spaknd, spivl => &
         s_crhht_spivl, &
         & spnund => s_crhht_spnund, spopno => s_crhht_spopno, spout => s_crhht_spout, srovol => &
         s_crhht_srovol, &
         & stfg => s_crhht_stfg, tgflg => s_crhht_tgflg, tgrnd => s_crhht_tgrnd, tgrndm => &
         s_crhht_tgrndm, &
         & tgrndx => s_crhht_tgrndx, timfg => s_crhht_timfg, tmud => s_crhht_tmud, tmuddt => &
         s_crhht_tmuddt, &
         & tstop => s_crhht_tstop, tw => s_crhht_tw, twfp => s_crhht_twfp, unit => s_crhht_unit, &
         & uunits => s_crhht_uunits, vol => s_crhht_vol, volfp => s_crhht_volfp, vols => &
         s_crhht_vols, &
         & wdfp => s_crhht_wdfp, wind => s_crhht_wind, yr => s_crhht_yr, maxosv, &
         & mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & acidfg, adfg, airtfp, airtmp, asvec, athtfp, avdep, avdfp, &
         & bedflg, bflag, bivl, bivlno, bunit, byrend, ccfp, cfpres, &
         & cfsaex, cloud, consfg, datim, day, dayfg, delh, delt, &
         & delt60, delts, deltt, dewfp, dewtmp, dsolar, dsolfp, dum1, &
         & dum2, dum3, dum4, dum5, dum6, dum7, dum8, dumgen, &
         & dumrch, dumy, dumz, ebyrfg, edayfg, eldat, elev, emonfg, &
         & eovol, epyrfg, erovol, gatfp, gatmp, gqfg, hr, hrfg, &
         & htcf2, htcf3, htcf4, htcf4x, htexch, htfg, htif, htpm, &
         & htst, htst2, htwcnt, hydrfg, iheat, ihtfp, iunits, ivl, &
         & ivl1, katrad, kcond, kevap, kgrnd, kmud, lapse, lkfg, &
         & messu, min, mon, msgfl, muddep, nday, ndays, nexits, &
         & nutfg, nxtmon, oheat, ohtfp, ounits, oxfg, pflag, phfg, &
         & pivl, pivlno, plkfg, prec, precfp, punit, pyrend, qbed, &
         & qcon, qevap, qlongw, qprec, qsolar, qtotal, rchbfg, rchid, &
         & rchno, rchpfg, rchtfp, rheat, roheat, rohtfp, sedfg, shadfg, &
         & shdfac, shdfp, solfp, solrad, sovol, spafp, spaknd, spivl, &
         & spnund, spopno, spout, srovol, stfg, tgflg, tgrnd, tgrndm, &
         & tgrndx, timfg, tmud, tmuddt, tstop, tw, twfp, unit, &
         & uunits, vol, volfp, vols, wdfp, wind, yr, maxosv, &
         & mxcat, mxcusr, mxexit
END MODULE hspf_scratch_crhht

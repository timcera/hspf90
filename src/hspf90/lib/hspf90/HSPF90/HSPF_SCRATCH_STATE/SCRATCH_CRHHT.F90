MODULE hspf_scratch_crhht_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CRHHT_STORAGE.INC'
END MODULE hspf_scratch_crhht_storage

MODULE hspf_scratch_crhht
   USE hspf_scratch_crhht_storage, ONLY: &
         adfg => s_crhht_adfg, &
         airtfp => s_crhht_airtfp, &
         airtmp => s_crhht_airtmp, &
         athtfp => s_crhht_athtfp, &
         avdep => s_crhht_avdep, &
         avdfp => s_crhht_avdfp, &
         bedflg => s_crhht_bedflg, &
         bflag => s_crhht_bflag, &
         ccfp => s_crhht_ccfp, &
         cfpres => s_crhht_cfpres, &
         cfsaex => s_crhht_cfsaex, &
         cloud => s_crhht_cloud, &
         datim => s_crhht_datim, &
         day => s_crhht_day, &
         dayfg => s_crhht_dayfg, &
         delh => s_crhht_delh, &
         delt => s_crhht_delt, &
         delt60 => s_crhht_delt60, &
         deltt => s_crhht_deltt, &
         dewfp => s_crhht_dewfp, &
         dewtmp => s_crhht_dewtmp, &
         dsolar => s_crhht_dsolar, &
         dsolfp => s_crhht_dsolfp, &
         eldat => s_crhht_eldat, &
         elev => s_crhht_elev, &
         eovol => s_crhht_eovol, &
         erovol => s_crhht_erovol, &
         gatfp => s_crhht_gatfp, &
         gatmp => s_crhht_gatmp, &
         hr => s_crhht_hr, &
         htcf2 => s_crhht_htcf2, &
         htcf3 => s_crhht_htcf3, &
         htcf4 => s_crhht_htcf4, &
         htcf4x => s_crhht_htcf4x, &
         htexch => s_crhht_htexch, &
         htif => s_crhht_htif, &
         htpm => s_crhht_htpm, &
         htst => s_crhht_htst, &
         htst2 => s_crhht_htst2, &
         htwcnt => s_crhht_htwcnt, &
         hydrfg => s_crhht_hydrfg, &
         iheat => s_crhht_iheat, &
         ihtfp => s_crhht_ihtfp, &
         iunits => s_crhht_iunits, &
         ivl1 => s_crhht_ivl1, &
         katrad => s_crhht_katrad, &
         kcond => s_crhht_kcond, &
         kevap => s_crhht_kevap, &
         kgrnd => s_crhht_kgrnd, &
         kmud => s_crhht_kmud, &
         lapse => s_crhht_lapse, &
         messu => s_crhht_messu, &
         mon => s_crhht_mon, &
         msgfl => s_crhht_msgfl, &
         muddep => s_crhht_muddep, &
         ndays => s_crhht_ndays, &
         nexits => s_crhht_nexits, &
         nxtmon => s_crhht_nxtmon, &
         oheat => s_crhht_oheat, &
         ohtfp => s_crhht_ohtfp, &
         pflag => s_crhht_pflag, &
         prec => s_crhht_prec, &
         precfp => s_crhht_precfp, &
         qbed => s_crhht_qbed, &
         qcon => s_crhht_qcon, &
         qevap => s_crhht_qevap, &
         qlongw => s_crhht_qlongw, &
         qprec => s_crhht_qprec, &
         qsolar => s_crhht_qsolar, &
         qtotal => s_crhht_qtotal, &
         rchno => s_crhht_rchno, &
         rchtfp => s_crhht_rchtfp, &
         rheat => s_crhht_rheat, &
         roheat => s_crhht_roheat, &
         rohtfp => s_crhht_rohtfp, &
         shadfg => s_crhht_shadfg, &
         shdfac => s_crhht_shdfac, &
         shdfp => s_crhht_shdfp, &
         solfp => s_crhht_solfp, &
         solrad => s_crhht_solrad, &
         sovol => s_crhht_sovol, &
         srovol => s_crhht_srovol, &
         tgflg => s_crhht_tgflg, &
         tgrnd => s_crhht_tgrnd, &
         tgrndm => s_crhht_tgrndm, &
         tgrndx => s_crhht_tgrndx, &
         tmud => s_crhht_tmud, &
         tmuddt => s_crhht_tmuddt, &
         tstop => s_crhht_tstop, &
         tw => s_crhht_tw, &
         twfp => s_crhht_twfp, &
         uunits => s_crhht_uunits, &
         vol => s_crhht_vol, &
         vols => s_crhht_vols, &
         wdfp => s_crhht_wdfp, &
         wind => s_crhht_wind
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         adfg, airtfp, airtmp, athtfp, avdep, avdfp, bedflg, bflag, ccfp, cfpres, cfsaex, cloud, &
         datim, day, dayfg, &
         delh, delt, delt60, deltt, dewfp, dewtmp, dsolar, dsolfp, eldat, elev, eovol, erovol, &
         gatfp, gatmp, hr, &
         htcf2, htcf3, htcf4, htcf4x, htexch, htif, htpm, htst, htst2, htwcnt, hydrfg, iheat, &
         ihtfp, iunits, ivl1, &
         katrad, kcond, kevap, kgrnd, kmud, lapse, messu, mon, msgfl, muddep, ndays, nexits, &
         nxtmon, oheat, ohtfp, &
         pflag, prec, precfp, qbed, qcon, qevap, qlongw, qprec, qsolar, qtotal, rchno, rchtfp, &
         rheat, roheat, &
         rohtfp, shadfg, shdfac, shdfp, solfp, solrad, sovol, srovol, tgflg, tgrnd, tgrndm, &
         tgrndx, tmud, tmuddt, &
         tstop, tw, twfp, uunits, vol, vols, wdfp, wind
END MODULE hspf_scratch_crhht

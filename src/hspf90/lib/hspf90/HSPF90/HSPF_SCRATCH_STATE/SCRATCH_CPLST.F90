MODULE hspf_scratch_cplst
   USE hspf_scratch_state, ONLY: &
         agfg => s_cplst_agfg, &
         airtc => s_cplst_airtc, &
         airtcs => s_cplst_airtcs, &
         airtcx => s_cplst_airtcx, &
         airtfg => s_cplst_airtfg, &
         airtfp => s_cplst_airtfp, &
         airtmp => s_cplst_airtmp, &
         airts => s_cplst_airts, &
         aslt => s_cplst_aslt, &
         asltm => s_cplst_asltm, &
         asvec => s_cplst_asvec, &
         bflag => s_cplst_bflag, &
         bivl => s_cplst_bivl, &
         bivlno => s_cplst_bivlno, &
         bslt => s_cplst_bslt, &
         bsltm => s_cplst_bsltm, &
         bunit => s_cplst_bunit, &
         byrend => s_cplst_byrend, &
         datim => s_cplst_datim, &
         day => s_cplst_day, &
         dayfg => s_cplst_dayfg, &
         delt => s_cplst_delt, &
         delt5 => s_cplst_delt5, &
         delt60 => s_cplst_delt60, &
         dum1 => s_cplst_dum1, &
         dum2 => s_cplst_dum2, &
         dumgen => s_cplst_dumgen, &
         dumper => s_cplst_dumper, &
         dumw => s_cplst_dumw, &
         ebyrfg => s_cplst_ebyrfg, &
         edayfg => s_cplst_edayfg, &
         emonfg => s_cplst_emonfg, &
         epyrfg => s_cplst_epyrfg, &
         hr => s_cplst_hr, &
         hrfg => s_cplst_hrfg, &
         iunits => s_cplst_iunits, &
         ivl => s_cplst_ivl, &
         ivl1 => s_cplst_ivl1, &
         lgtfp => s_cplst_lgtfp, &
         lgtmp => s_cplst_lgtmp, &
         lgtp1 => s_cplst_lgtp1, &
         lgtp1m => s_cplst_lgtp1m, &
         lgtp2 => s_cplst_lgtp2, &
         lgtp2m => s_cplst_lgtp2m, &
         lgtvfg => s_cplst_lgtvfg, &
         lsid => s_cplst_lsid, &
         lsno => s_cplst_lsno, &
         messu => s_cplst_messu, &
         min => s_cplst_min, &
         mon => s_cplst_mon, &
         msgfl => s_cplst_msgfl, &
         mstlfg => s_cplst_mstlfg, &
         nday => s_cplst_nday, &
         ndays => s_cplst_ndays, &
         nitrfg => s_cplst_nitrfg, &
         nxtmon => s_cplst_nxtmon, &
         ounits => s_cplst_ounits, &
         perbfg => s_cplst_perbfg, &
         perpfg => s_cplst_perpfg, &
         pestfg => s_cplst_pestfg, &
         pflag => s_cplst_pflag, &
         phosfg => s_cplst_phosfg, &
         pivl => s_cplst_pivl, &
         pivlno => s_cplst_pivlno, &
         pqalfg => s_cplst_pqalfg, &
         pstfg => s_cplst_pstfg, &
         ptpm1 => s_cplst_ptpm1, &
         ptst1 => s_cplst_ptst1, &
         ptst2 => s_cplst_ptst2, &
         ptstfp => s_cplst_ptstfp, &
         punit => s_cplst_punit, &
         pwatfg => s_cplst_pwatfg, &
         pwgfg => s_cplst_pwgfg, &
         pyrend => s_cplst_pyrend, &
         sedfg => s_cplst_sedfg, &
         sltfp => s_cplst_sltfp, &
         sltmp => s_cplst_sltmp, &
         sltvfg => s_cplst_sltvfg, &
         snowfg => s_cplst_snowfg, &
         spafp => s_cplst_spafp, &
         spaknd => s_cplst_spaknd, &
         spivl => s_cplst_spivl, &
         spnund => s_cplst_spnund, &
         spopno => s_cplst_spopno, &
         spout => s_cplst_spout, &
         stfg => s_cplst_stfg, &
         timfg => s_cplst_timfg, &
         tracfg => s_cplst_tracfg, &
         tsopfg => s_cplst_tsopfg, &
         ultfp => s_cplst_ultfp, &
         ultmp => s_cplst_ultmp, &
         ultp1 => s_cplst_ultp1, &
         ultp1m => s_cplst_ultp1m, &
         ultp2 => s_cplst_ultp2, &
         ultp2m => s_cplst_ultp2m, &
         ultvfg => s_cplst_ultvfg, &
         unit => s_cplst_unit, &
         uunits => s_cplst_uunits, &
         yr => s_cplst_yr, &
         maxosv, &
         mxcat, &
         mxcusr, &
         mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & agfg, airtc, airtcs, airtcx, airtfg, airtfp, airtmp, airts, &
         & aslt, asltm, asvec, bflag, bivl, bivlno, bslt, bsltm, &
         & bunit, byrend, datim, day, dayfg, delt, delt5, delt60, &
         & dum1, dum2, dumgen, dumper, dumw, ebyrfg, edayfg, emonfg, &
         & epyrfg, hr, hrfg, iunits, ivl, ivl1, lgtfp, lgtmp, &
         & lgtp1, lgtp1m, lgtp2, lgtp2m, lgtvfg, lsid, lsno, messu, &
         & min, mon, msgfl, mstlfg, nday, ndays, nitrfg, nxtmon, &
         & ounits, perbfg, perpfg, pestfg, pflag, phosfg, pivl, pivlno, &
         & pqalfg, pstfg, ptpm1, ptst1, ptst2, ptstfp, punit, pwatfg, &
         & pwgfg, pyrend, sedfg, sltfp, sltmp, sltvfg, snowfg, spafp, &
         & spaknd, spivl, spnund, spopno, spout, stfg, timfg, tracfg, &
         & tsopfg, ultfp, ultmp, ultp1, ultp1m, ultp2, ultp2m, ultvfg, &
         & unit, uunits, yr, maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_cplst

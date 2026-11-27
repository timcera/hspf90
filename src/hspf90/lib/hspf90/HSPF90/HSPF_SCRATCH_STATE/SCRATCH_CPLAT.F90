MODULE hspf_scratch_cplat
   USE hspf_scratch_state, ONLY: &
         agfg => s_cplat_agfg, &
         airtfg => s_cplat_airtfg, &
         airtfp => s_cplat_airtfp, &
         airtmp => s_cplat_airtmp, &
         airts => s_cplat_airts, &
         asvec => s_cplat_asvec, &
         bflag => s_cplat_bflag, &
         bivl => s_cplat_bivl, &
         bivlno => s_cplat_bivlno, &
         bunit => s_cplat_bunit, &
         byrend => s_cplat_byrend, &
         datim => s_cplat_datim, &
         day => s_cplat_day, &
         dayfg => s_cplat_dayfg, &
         delt => s_cplat_delt, &
         delt5 => s_cplat_delt5, &
         delt60 => s_cplat_delt60, &
         dumgen => s_cplat_dumgen, &
         dumper => s_cplat_dumper, &
         dumw => s_cplat_dumw, &
         ebyrfg => s_cplat_ebyrfg, &
         edayfg => s_cplat_edayfg, &
         eldat => s_cplat_eldat, &
         emonfg => s_cplat_emonfg, &
         epyrfg => s_cplat_epyrfg, &
         gatfp => s_cplat_gatfp, &
         gatmp => s_cplat_gatmp, &
         hr => s_cplat_hr, &
         hrfg => s_cplat_hrfg, &
         iunits => s_cplat_iunits, &
         ivl => s_cplat_ivl, &
         ivl1 => s_cplat_ivl1, &
         lapse => s_cplat_lapse, &
         lsid => s_cplat_lsid, &
         lsno => s_cplat_lsno, &
         messu => s_cplat_messu, &
         min => s_cplat_min, &
         mon => s_cplat_mon, &
         msgfl => s_cplat_msgfl, &
         mstlfg => s_cplat_mstlfg, &
         nday => s_cplat_nday, &
         ndays => s_cplat_ndays, &
         nitrfg => s_cplat_nitrfg, &
         nxtmon => s_cplat_nxtmon, &
         ounits => s_cplat_ounits, &
         perbfg => s_cplat_perbfg, &
         perpfg => s_cplat_perpfg, &
         pestfg => s_cplat_pestfg, &
         pflag => s_cplat_pflag, &
         phosfg => s_cplat_phosfg, &
         pivl => s_cplat_pivl, &
         pivlno => s_cplat_pivlno, &
         pqalfg => s_cplat_pqalfg, &
         preca => s_cplat_preca, &
         precfp => s_cplat_precfp, &
         pstfg => s_cplat_pstfg, &
         punit => s_cplat_punit, &
         pwatfg => s_cplat_pwatfg, &
         pwgfg => s_cplat_pwgfg, &
         pyrend => s_cplat_pyrend, &
         sedfg => s_cplat_sedfg, &
         snowfg => s_cplat_snowfg, &
         spafp => s_cplat_spafp, &
         spaknd => s_cplat_spaknd, &
         spivl => s_cplat_spivl, &
         spnund => s_cplat_spnund, &
         spopno => s_cplat_spopno, &
         spout => s_cplat_spout, &
         stfg => s_cplat_stfg, &
         timfg => s_cplat_timfg, &
         tracfg => s_cplat_tracfg, &
         unit => s_cplat_unit, &
         uunits => s_cplat_uunits, &
         yr => s_cplat_yr, &
         maxosv, &
         mxcat, &
         mxcusr, &
         mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & agfg, airtfg, airtfp, airtmp, airts, asvec, bflag, bivl, &
         & bivlno, bunit, byrend, datim, day, dayfg, delt, delt5, &
         & delt60, dumgen, dumper, dumw, ebyrfg, edayfg, eldat, emonfg, &
         & epyrfg, gatfp, gatmp, hr, hrfg, iunits, ivl, ivl1, &
         & lapse, lsid, lsno, messu, min, mon, msgfl, mstlfg, &
         & nday, ndays, nitrfg, nxtmon, ounits, perbfg, perpfg, pestfg, &
         & pflag, phosfg, pivl, pivlno, pqalfg, preca, precfp, pstfg, &
         & punit, pwatfg, pwgfg, pyrend, sedfg, snowfg, spafp, spaknd, &
         & spivl, spnund, spopno, spout, stfg, timfg, tracfg, unit, &
         & uunits, yr, maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_cplat

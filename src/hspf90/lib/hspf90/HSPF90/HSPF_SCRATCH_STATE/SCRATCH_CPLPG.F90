MODULE hspf_scratch_cplpg
   USE hspf_scratch_state, ONLY: &
         agfg => s_cplpg_agfg, &
         airtfg => s_cplpg_airtfg, &
         asvec => s_cplpg_asvec, &
         bflag => s_cplpg_bflag, &
         bivl => s_cplpg_bivl, &
         bivlno => s_cplpg_bivlno, &
         bunit => s_cplpg_bunit, &
         byrend => s_cplpg_byrend, &
         datim => s_cplpg_datim, &
         day => s_cplpg_day, &
         dayfg => s_cplpg_dayfg, &
         delt => s_cplpg_delt, &
         delt5 => s_cplpg_delt5, &
         delt60 => s_cplpg_delt60, &
         dumgen => s_cplpg_dumgen, &
         dumper => s_cplpg_dumper, &
         dumw => s_cplpg_dumw, &
         ebyrfg => s_cplpg_ebyrfg, &
         edayfg => s_cplpg_edayfg, &
         emonfg => s_cplpg_emonfg, &
         epyrfg => s_cplpg_epyrfg, &
         hr => s_cplpg_hr, &
         hrfg => s_cplpg_hrfg, &
         iunits => s_cplpg_iunits, &
         ivl => s_cplpg_ivl, &
         ivl1 => s_cplpg_ivl1, &
         lsid => s_cplpg_lsid, &
         lsno => s_cplpg_lsno, &
         messu => s_cplpg_messu, &
         min => s_cplpg_min, &
         mon => s_cplpg_mon, &
         msgfl => s_cplpg_msgfl, &
         mstlfg => s_cplpg_mstlfg, &
         nday => s_cplpg_nday, &
         ndays => s_cplpg_ndays, &
         nitrfg => s_cplpg_nitrfg, &
         nxtmon => s_cplpg_nxtmon, &
         ounits => s_cplpg_ounits, &
         perbfg => s_cplpg_perbfg, &
         perpfg => s_cplpg_perpfg, &
         pestfg => s_cplpg_pestfg, &
         pflag => s_cplpg_pflag, &
         phosfg => s_cplpg_phosfg, &
         pivl => s_cplpg_pivl, &
         pivlno => s_cplpg_pivlno, &
         pqalfg => s_cplpg_pqalfg, &
         pstfg => s_cplpg_pstfg, &
         punit => s_cplpg_punit, &
         pwatfg => s_cplpg_pwatfg, &
         pwgfg => s_cplpg_pwgfg, &
         pyrend => s_cplpg_pyrend, &
         sedfg => s_cplpg_sedfg, &
         snowfg => s_cplpg_snowfg, &
         spafp => s_cplpg_spafp, &
         spaknd => s_cplpg_spaknd, &
         spivl => s_cplpg_spivl, &
         spnund => s_cplpg_spnund, &
         spopno => s_cplpg_spopno, &
         spout => s_cplpg_spout, &
         stfg => s_cplpg_stfg, &
         timfg => s_cplpg_timfg, &
         tracfg => s_cplpg_tracfg, &
         unit => s_cplpg_unit, &
         uunits => s_cplpg_uunits, &
         yr => s_cplpg_yr, &
         maxosv, &
         mxcat, &
         mxcusr, &
         mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & agfg, airtfg, asvec, bflag, bivl, bivlno, bunit, byrend, &
         & datim, day, dayfg, delt, delt5, delt60, dumgen, dumper, &
         & dumw, ebyrfg, edayfg, emonfg, epyrfg, hr, hrfg, iunits, &
         & ivl, ivl1, lsid, lsno, messu, min, mon, msgfl, &
         & mstlfg, nday, ndays, nitrfg, nxtmon, ounits, perbfg, perpfg, &
         & pestfg, pflag, phosfg, pivl, pivlno, pqalfg, pstfg, punit, &
         & pwatfg, pwgfg, pyrend, sedfg, snowfg, spafp, spaknd, spivl, &
         & spnund, spopno, spout, stfg, timfg, tracfg, unit, uunits, &
         & yr, maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_cplpg

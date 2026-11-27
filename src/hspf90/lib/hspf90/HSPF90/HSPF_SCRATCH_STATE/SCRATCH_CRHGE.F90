MODULE hspf_scratch_crhge
   USE hspf_scratch_state, ONLY: &
         acidfg => s_crhge_acidfg, &
         adfg => s_crhge_adfg, &
         asvec => s_crhge_asvec, &
         bflag => s_crhge_bflag, &
         bivl => s_crhge_bivl, &
         bivlno => s_crhge_bivlno, &
         bunit => s_crhge_bunit, &
         byrend => s_crhge_byrend, &
         consfg => s_crhge_consfg, &
         datim => s_crhge_datim, &
         day => s_crhge_day, &
         dayfg => s_crhge_dayfg, &
         delt => s_crhge_delt, &
         delt60 => s_crhge_delt60, &
         delts => s_crhge_delts, &
         dumgen => s_crhge_dumgen, &
         dumrch => s_crhge_dumrch, &
         dumy => s_crhge_dumy, &
         dumz => s_crhge_dumz, &
         ebyrfg => s_crhge_ebyrfg, &
         edayfg => s_crhge_edayfg, &
         emonfg => s_crhge_emonfg, &
         epyrfg => s_crhge_epyrfg, &
         gqfg => s_crhge_gqfg, &
         hr => s_crhge_hr, &
         hrfg => s_crhge_hrfg, &
         htfg => s_crhge_htfg, &
         hydrfg => s_crhge_hydrfg, &
         iunits => s_crhge_iunits, &
         ivl => s_crhge_ivl, &
         ivl1 => s_crhge_ivl1, &
         lkfg => s_crhge_lkfg, &
         messu => s_crhge_messu, &
         min => s_crhge_min, &
         mon => s_crhge_mon, &
         msgfl => s_crhge_msgfl, &
         nday => s_crhge_nday, &
         ndays => s_crhge_ndays, &
         nexits => s_crhge_nexits, &
         nutfg => s_crhge_nutfg, &
         nxtmon => s_crhge_nxtmon, &
         ounits => s_crhge_ounits, &
         oxfg => s_crhge_oxfg, &
         pflag => s_crhge_pflag, &
         phfg => s_crhge_phfg, &
         pivl => s_crhge_pivl, &
         pivlno => s_crhge_pivlno, &
         plkfg => s_crhge_plkfg, &
         punit => s_crhge_punit, &
         pyrend => s_crhge_pyrend, &
         rchbfg => s_crhge_rchbfg, &
         rchid => s_crhge_rchid, &
         rchno => s_crhge_rchno, &
         rchpfg => s_crhge_rchpfg, &
         sedfg => s_crhge_sedfg, &
         spafp => s_crhge_spafp, &
         spaknd => s_crhge_spaknd, &
         spivl => s_crhge_spivl, &
         spnund => s_crhge_spnund, &
         spopno => s_crhge_spopno, &
         spout => s_crhge_spout, &
         stfg => s_crhge_stfg, &
         timfg => s_crhge_timfg, &
         unit => s_crhge_unit, &
         uunits => s_crhge_uunits, &
         yr => s_crhge_yr, &
         maxosv, &
         mxcat, &
         mxcusr, &
         mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & acidfg, adfg, asvec, bflag, bivl, bivlno, bunit, byrend, &
         & consfg, datim, day, dayfg, delt, delt60, delts, dumgen, &
         & dumrch, dumy, dumz, ebyrfg, edayfg, emonfg, epyrfg, gqfg, &
         & hr, hrfg, htfg, hydrfg, iunits, ivl, ivl1, lkfg, &
         & messu, min, mon, msgfl, nday, ndays, nexits, nutfg, &
         & nxtmon, ounits, oxfg, pflag, phfg, pivl, pivlno, plkfg, &
         & punit, pyrend, rchbfg, rchid, rchno, rchpfg, sedfg, spafp, &
         & spaknd, spivl, spnund, spopno, spout, stfg, timfg, unit, &
         & uunits, yr, maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_crhge

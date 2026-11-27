MODULE hspf_scratch_crhad
   USE hspf_scratch_state, ONLY: &
         acidfg => s_crhad_acidfg, &
         adfg => s_crhad_adfg, &
         aovol => s_crhad_aovol, &
         arovol => s_crhad_arovol, &
         asvec => s_crhad_asvec, &
         bflag => s_crhad_bflag, &
         bivl => s_crhad_bivl, &
         bivlno => s_crhad_bivlno, &
         bunit => s_crhad_bunit, &
         byrend => s_crhad_byrend, &
         consfg => s_crhad_consfg, &
         crrat => s_crhad_crrat, &
         datim => s_crhad_datim, &
         day => s_crhad_day, &
         dayfg => s_crhad_dayfg, &
         delt => s_crhad_delt, &
         delt60 => s_crhad_delt60, &
         delts => s_crhad_delts, &
         dum1 => s_crhad_dum1, &
         dum2 => s_crhad_dum2, &
         dum3 => s_crhad_dum3, &
         dum4 => s_crhad_dum4, &
         dum5 => s_crhad_dum5, &
         dum6 => s_crhad_dum6, &
         dum7 => s_crhad_dum7, &
         dum8 => s_crhad_dum8, &
         dum9 => s_crhad_dum9, &
         dumgen => s_crhad_dumgen, &
         dumrch => s_crhad_dumrch, &
         dumy => s_crhad_dumy, &
         dumz => s_crhad_dumz, &
         ebyrfg => s_crhad_ebyrfg, &
         edayfg => s_crhad_edayfg, &
         emonfg => s_crhad_emonfg, &
         eovol => s_crhad_eovol, &
         epyrfg => s_crhad_epyrfg, &
         erovol => s_crhad_erovol, &
         gqfg => s_crhad_gqfg, &
         hr => s_crhad_hr, &
         hrfg => s_crhad_hrfg, &
         htfg => s_crhad_htfg, &
         hydrfg => s_crhad_hydrfg, &
         iunits => s_crhad_iunits, &
         ivl => s_crhad_ivl, &
         ivl1 => s_crhad_ivl1, &
         ks => s_crhad_ks, &
         lkfg => s_crhad_lkfg, &
         messu => s_crhad_messu, &
         min => s_crhad_min, &
         mon => s_crhad_mon, &
         msgfl => s_crhad_msgfl, &
         nday => s_crhad_nday, &
         ndays => s_crhad_ndays, &
         nexits => s_crhad_nexits, &
         nutfg => s_crhad_nutfg, &
         nxtmon => s_crhad_nxtmon, &
         o => s_crhad_o, &
         ofp => s_crhad_ofp, &
         os => s_crhad_os, &
         ounits => s_crhad_ounits, &
         oxfg => s_crhad_oxfg, &
         pflag => s_crhad_pflag, &
         phfg => s_crhad_phfg, &
         pivl => s_crhad_pivl, &
         pivlno => s_crhad_pivlno, &
         plkfg => s_crhad_plkfg, &
         prec => s_crhad_prec, &
         precfp => s_crhad_precfp, &
         punit => s_crhad_punit, &
         pyrend => s_crhad_pyrend, &
         rchbfg => s_crhad_rchbfg, &
         rchid => s_crhad_rchid, &
         rchno => s_crhad_rchno, &
         rchpfg => s_crhad_rchpfg, &
         ro => s_crhad_ro, &
         ros => s_crhad_ros, &
         sedfg => s_crhad_sedfg, &
         sovol => s_crhad_sovol, &
         spafp => s_crhad_spafp, &
         spaknd => s_crhad_spaknd, &
         spivl => s_crhad_spivl, &
         spnund => s_crhad_spnund, &
         spopno => s_crhad_spopno, &
         spout => s_crhad_spout, &
         srovol => s_crhad_srovol, &
         stfg => s_crhad_stfg, &
         timfg => s_crhad_timfg, &
         unit => s_crhad_unit, &
         uunits => s_crhad_uunits, &
         vol => s_crhad_vol, &
         volfp => s_crhad_volfp, &
         vols => s_crhad_vols, &
         yr => s_crhad_yr, &
         maxosv, &
         mxcat, &
         mxcusr, &
         mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & acidfg, adfg, aovol, arovol, asvec, bflag, bivl, bivlno, &
         & bunit, byrend, consfg, crrat, datim, day, dayfg, delt, &
         & delt60, delts, dum1, dum2, dum3, dum4, dum5, dum6, &
         & dum7, dum8, dum9, dumgen, dumrch, dumy, dumz, ebyrfg, &
         & edayfg, emonfg, eovol, epyrfg, erovol, gqfg, hr, hrfg, &
         & htfg, hydrfg, iunits, ivl, ivl1, ks, lkfg, messu, &
         & min, mon, msgfl, nday, ndays, nexits, nutfg, nxtmon, &
         & o, ofp, os, ounits, oxfg, pflag, phfg, pivl, &
         & pivlno, plkfg, prec, precfp, punit, pyrend, rchbfg, rchid, &
         & rchno, rchpfg, ro, ros, sedfg, sovol, spafp, spaknd, &
         & spivl, spnund, spopno, spout, srovol, stfg, timfg, unit, &
         & uunits, vol, volfp, vols, yr, maxosv, mxcat, mxcusr, &
         & mxexit
END MODULE hspf_scratch_crhad

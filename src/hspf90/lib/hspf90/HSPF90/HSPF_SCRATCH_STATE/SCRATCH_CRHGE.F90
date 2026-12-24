MODULE hspf_scratch_crhge_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CRHGE_STORAGE.INC'
END MODULE hspf_scratch_crhge_storage

MODULE hspf_scratch_crhge
   USE hspf_scratch_crhge_storage, ONLY: &
         acidfg => s_crhge_acidfg, &
         adfg => s_crhge_adfg, &
         asvec => s_crhge_asvec, &
         bflag => s_crhge_bflag, &
         bivl => s_crhge_bivl, &
         bunit => s_crhge_bunit, &
         byrend => s_crhge_byrend, &
         consfg => s_crhge_consfg, &
         datim => s_crhge_datim, &
         dayfg => s_crhge_dayfg, &
         delt => s_crhge_delt, &
         delt60 => s_crhge_delt60, &
         delts => s_crhge_delts, &
         edayfg => s_crhge_edayfg, &
         emonfg => s_crhge_emonfg, &
         epyrfg => s_crhge_epyrfg, &
         gqfg => s_crhge_gqfg, &
         hrfg => s_crhge_hrfg, &
         htfg => s_crhge_htfg, &
         hydrfg => s_crhge_hydrfg, &
         ivl => s_crhge_ivl, &
         ivl1 => s_crhge_ivl1, &
         lkfg => s_crhge_lkfg, &
         messu => s_crhge_messu, &
         mon => s_crhge_mon, &
         msgfl => s_crhge_msgfl, &
         nday => s_crhge_nday, &
         ndays => s_crhge_ndays, &
         nexits => s_crhge_nexits, &
         nutfg => s_crhge_nutfg, &
         nxtmon => s_crhge_nxtmon, &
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
         unit => s_crhge_unit, &
         uunits => s_crhge_uunits, &
         yr => s_crhge_yr
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         acidfg, adfg, asvec, bflag, bivl, bunit, byrend, consfg, datim, dayfg, delt, delt60, &
         delts, edayfg, emonfg, &
         epyrfg, gqfg, hrfg, htfg, hydrfg, ivl, ivl1, lkfg, messu, mon, msgfl, nday, ndays, &
         nexits, nutfg, nxtmon, &
         oxfg, pflag, phfg, pivl, pivlno, plkfg, punit, pyrend, rchbfg, rchid, rchno, rchpfg, &
         sedfg, spafp, spaknd, &
         spivl, spnund, spopno, spout, stfg, unit, uunits, yr
END MODULE hspf_scratch_crhge

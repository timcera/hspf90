MODULE hspf_scratch_cplpg_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CPLPG_STORAGE.INC'
END MODULE hspf_scratch_cplpg_storage

MODULE hspf_scratch_cplpg
   USE hspf_scratch_cplpg_storage, ONLY: &
         agfg => s_cplpg_agfg, &
         airtfg => s_cplpg_airtfg, &
         asvec => s_cplpg_asvec, &
         bflag => s_cplpg_bflag, &
         bivl => s_cplpg_bivl, &
         bunit => s_cplpg_bunit, &
         byrend => s_cplpg_byrend, &
         datim => s_cplpg_datim, &
         dayfg => s_cplpg_dayfg, &
         delt => s_cplpg_delt, &
         delt5 => s_cplpg_delt5, &
         delt60 => s_cplpg_delt60, &
         edayfg => s_cplpg_edayfg, &
         emonfg => s_cplpg_emonfg, &
         epyrfg => s_cplpg_epyrfg, &
         hrfg => s_cplpg_hrfg, &
         ivl => s_cplpg_ivl, &
         ivl1 => s_cplpg_ivl1, &
         lsid => s_cplpg_lsid, &
         lsno => s_cplpg_lsno, &
         messu => s_cplpg_messu, &
         mon => s_cplpg_mon, &
         msgfl => s_cplpg_msgfl, &
         mstlfg => s_cplpg_mstlfg, &
         nday => s_cplpg_nday, &
         ndays => s_cplpg_ndays, &
         nitrfg => s_cplpg_nitrfg, &
         nxtmon => s_cplpg_nxtmon, &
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
         tracfg => s_cplpg_tracfg, &
         unit => s_cplpg_unit, &
         uunits => s_cplpg_uunits, &
         yr => s_cplpg_yr
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         agfg, airtfg, asvec, bflag, bivl, bunit, byrend, datim, dayfg, delt, delt5, delt60, &
         edayfg, emonfg, epyrfg, &
         hrfg, ivl, ivl1, lsid, lsno, messu, mon, msgfl, mstlfg, nday, ndays, nitrfg, nxtmon, &
         perbfg, perpfg, &
         pestfg, pflag, phosfg, pivl, pivlno, pqalfg, pstfg, punit, pwatfg, pwgfg, pyrend, sedfg, &
         snowfg, spafp, &
         spaknd, spivl, spnund, spopno, spout, stfg, tracfg, unit, uunits, yr
END MODULE hspf_scratch_cplpg

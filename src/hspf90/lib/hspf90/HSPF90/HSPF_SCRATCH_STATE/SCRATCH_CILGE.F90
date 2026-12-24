MODULE hspf_scratch_cilge_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CILGE_STORAGE.INC'
END MODULE hspf_scratch_cilge_storage

MODULE hspf_scratch_cilge
   USE hspf_scratch_cilge_storage, ONLY: &
         airtfg => s_cilge_airtfg, &
         asvec => s_cilge_asvec, &
         bflag => s_cilge_bflag, &
         bivl => s_cilge_bivl, &
         bunit => s_cilge_bunit, &
         byrend => s_cilge_byrend, &
         datim => s_cilge_datim, &
         dayfg => s_cilge_dayfg, &
         delt => s_cilge_delt, &
         delt60 => s_cilge_delt60, &
         edayfg => s_cilge_edayfg, &
         emonfg => s_cilge_emonfg, &
         epyrfg => s_cilge_epyrfg, &
         hrfg => s_cilge_hrfg, &
         impbfg => s_cilge_impbfg, &
         imppfg => s_cilge_imppfg, &
         iqalfg => s_cilge_iqalfg, &
         ivl => s_cilge_ivl, &
         ivl1 => s_cilge_ivl1, &
         iwatfg => s_cilge_iwatfg, &
         iwgfg => s_cilge_iwgfg, &
         lsid => s_cilge_lsid, &
         lsno => s_cilge_lsno, &
         messu => s_cilge_messu, &
         mon => s_cilge_mon, &
         msgfl => s_cilge_msgfl, &
         nday => s_cilge_nday, &
         ndays => s_cilge_ndays, &
         nxtmon => s_cilge_nxtmon, &
         pflag => s_cilge_pflag, &
         pivl => s_cilge_pivl, &
         pivlno => s_cilge_pivlno, &
         punit => s_cilge_punit, &
         pyrend => s_cilge_pyrend, &
         sldfg => s_cilge_sldfg, &
         snowfg => s_cilge_snowfg, &
         spafp => s_cilge_spafp, &
         spaknd => s_cilge_spaknd, &
         spivl => s_cilge_spivl, &
         spnund => s_cilge_spnund, &
         spopno => s_cilge_spopno, &
         spout => s_cilge_spout, &
         stfg => s_cilge_stfg, &
         unit => s_cilge_unit, &
         uunits => s_cilge_uunits, &
         yr => s_cilge_yr
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         airtfg, asvec, bflag, bivl, bunit, byrend, datim, dayfg, delt, delt60, edayfg, emonfg, &
         epyrfg, hrfg, &
         impbfg, imppfg, iqalfg, ivl, ivl1, iwatfg, iwgfg, lsid, lsno, messu, mon, msgfl, nday, &
         ndays, nxtmon, &
         pflag, pivl, pivlno, punit, pyrend, sldfg, snowfg, spafp, spaknd, spivl, spnund, spopno, &
         spout, stfg, unit, &
         uunits, yr
END MODULE hspf_scratch_cilge

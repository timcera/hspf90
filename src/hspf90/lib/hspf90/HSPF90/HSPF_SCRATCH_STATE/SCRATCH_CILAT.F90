MODULE hspf_scratch_cilat_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CILAT_STORAGE.INC'
END MODULE hspf_scratch_cilat_storage

MODULE hspf_scratch_cilat

   USE hspf_scratch_cilat_storage, ONLY: &
         airtfg => s_cilat_airtfg, &
         airtfp => s_cilat_airtfp, &
         airtmp => s_cilat_airtmp, &
         airts => s_cilat_airts, &
         asvec => s_cilat_asvec, &
         bflag => s_cilat_bflag, &
         bivl => s_cilat_bivl, &
         bivlno => s_cilat_bivlno, &
         bunit => s_cilat_bunit, &
         byrend => s_cilat_byrend, &
         datim => s_cilat_datim, &
         day => s_cilat_day, &
         dayfg => s_cilat_dayfg, &
         delt => s_cilat_delt, &
         delt60 => s_cilat_delt60, &
         dumgen => s_cilat_dumgen, &
         dumimp => s_cilat_dumimp, &
         dumw => s_cilat_dumw, &
         dumx => s_cilat_dumx, &
         dumy => s_cilat_dumy, &
         dumz => s_cilat_dumz, &
         ebyrfg => s_cilat_ebyrfg, &
         edayfg => s_cilat_edayfg, &
         eldat => s_cilat_eldat, &
         emonfg => s_cilat_emonfg, &
         epyrfg => s_cilat_epyrfg, &
         gatfp => s_cilat_gatfp, &
         gatmp => s_cilat_gatmp, &
         hr => s_cilat_hr, &
         hrfg => s_cilat_hrfg, &
         impbfg => s_cilat_impbfg, &
         imppfg => s_cilat_imppfg, &
         iqalfg => s_cilat_iqalfg, &
         iunits => s_cilat_iunits, &
         ivl => s_cilat_ivl, &
         ivl1 => s_cilat_ivl1, &
         iwatfg => s_cilat_iwatfg, &
         iwgfg => s_cilat_iwgfg, &
         lapse => s_cilat_lapse, &
         lsid => s_cilat_lsid, &
         lsno => s_cilat_lsno, &
         messu => s_cilat_messu, &
         min => s_cilat_min, &
         mon => s_cilat_mon, &
         msgfl => s_cilat_msgfl, &
         nday => s_cilat_nday, &
         ndays => s_cilat_ndays, &
         nxtmon => s_cilat_nxtmon, &
         ounits => s_cilat_ounits, &
         pflag => s_cilat_pflag, &
         pivl => s_cilat_pivl, &
         pivlno => s_cilat_pivlno, &
         preca => s_cilat_preca, &
         precfp => s_cilat_precfp, &
         punit => s_cilat_punit, &
         pyrend => s_cilat_pyrend, &
         sldfg => s_cilat_sldfg, &
         snowfg => s_cilat_snowfg, &
         spafp => s_cilat_spafp, &
         spaknd => s_cilat_spaknd, &
         spivl => s_cilat_spivl, &
         spnund => s_cilat_spnund, &
         spopno => s_cilat_spopno, &
         spout => s_cilat_spout, &
         stfg => s_cilat_stfg, &
         timfg => s_cilat_timfg, &
         unit => s_cilat_unit, &
         uunits => s_cilat_uunits, &
         yr => s_cilat_yr

   IMPLICIT NONE(TYPE, EXTERNAL)

   PRIVATE

   PUBLIC :: airtfg, airtfp, airtmp, airts, asvec, bflag, bivl, bivlno, bunit, byrend, datim, day, &
         dayfg, delt, &
         delt60, dumgen, dumimp, dumw, dumx, dumy, dumz, ebyrfg, edayfg, eldat, emonfg, epyrfg, &
         gatfp, gatmp, hr, &
         hrfg, impbfg, imppfg, iqalfg, iunits, ivl, ivl1, iwatfg, iwgfg, lapse, lsid, lsno, messu&
         , min, mon, msgfl, &
         nday, ndays, nxtmon, ounits, pflag, pivl, pivlno, preca, precfp, punit, pyrend, sldfg, &
         snowfg, spafp, &
         spaknd, spivl, spnund, spopno, spout, stfg, timfg, unit, uunits, yr

END MODULE hspf_scratch_cilat

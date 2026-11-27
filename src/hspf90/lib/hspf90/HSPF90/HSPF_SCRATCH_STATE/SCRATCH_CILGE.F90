MODULE hspf_scratch_cilge
   USE hspf_scratch_state, ONLY: &
         airtfg => s_cilge_airtfg, &
         asvec => s_cilge_asvec, &
         bflag => s_cilge_bflag, &
         bivl => s_cilge_bivl, &
         bivlno => s_cilge_bivlno, &
         bunit => s_cilge_bunit, &
         byrend => s_cilge_byrend, &
         datim => s_cilge_datim, &
         day => s_cilge_day, &
         dayfg => s_cilge_dayfg, &
         delt => s_cilge_delt, &
         delt60 => s_cilge_delt60, &
         dumgen => s_cilge_dumgen, &
         dumimp => s_cilge_dumimp, &
         dumw => s_cilge_dumw, &
         dumx => s_cilge_dumx, &
         dumy => s_cilge_dumy, &
         dumz => s_cilge_dumz, &
         ebyrfg => s_cilge_ebyrfg, &
         edayfg => s_cilge_edayfg, &
         emonfg => s_cilge_emonfg, &
         epyrfg => s_cilge_epyrfg, &
         hr => s_cilge_hr, &
         hrfg => s_cilge_hrfg, &
         impbfg => s_cilge_impbfg, &
         imppfg => s_cilge_imppfg, &
         iqalfg => s_cilge_iqalfg, &
         iunits => s_cilge_iunits, &
         ivl => s_cilge_ivl, &
         ivl1 => s_cilge_ivl1, &
         iwatfg => s_cilge_iwatfg, &
         iwgfg => s_cilge_iwgfg, &
         lsid => s_cilge_lsid, &
         lsno => s_cilge_lsno, &
         messu => s_cilge_messu, &
         min => s_cilge_min, &
         mon => s_cilge_mon, &
         msgfl => s_cilge_msgfl, &
         nday => s_cilge_nday, &
         ndays => s_cilge_ndays, &
         nxtmon => s_cilge_nxtmon, &
         ounits => s_cilge_ounits, &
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
         timfg => s_cilge_timfg, &
         unit => s_cilge_unit, &
         uunits => s_cilge_uunits, &
         yr => s_cilge_yr, &
         maxosv, &
         mxcat, &
         mxcusr, &
         mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         airtfg, asvec, bflag, bivl, bivlno, bunit, byrend, datim, &
         day, dayfg, delt, delt60, dumgen, dumimp, dumw, dumx, &
         dumy, dumz, ebyrfg, edayfg, emonfg, epyrfg, hr, hrfg, &
         impbfg, imppfg, iqalfg, iunits, ivl, ivl1, iwatfg, iwgfg, &
         lsid, lsno, messu, min, mon, msgfl, nday, ndays, &
         nxtmon, ounits, pflag, pivl, pivlno, punit, pyrend, sldfg, &
         snowfg, spafp, spaknd, spivl, spnund, spopno, spout, stfg, &
         timfg, unit, uunits, yr, maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_cilge

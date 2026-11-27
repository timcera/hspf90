MODULE hspf_scratch_crhsh
   USE hspf_scratch_state, ONLY: &
         acidfg => s_crhsh_acidfg, &
         adfg => s_crhsh_adfg, &
         asvec => s_crhsh_asvec, &
         bflag => s_crhsh_bflag, &
         bivl => s_crhsh_bivl, &
         bivlno => s_crhsh_bivlno, &
         bunit => s_crhsh_bunit, &
         byrend => s_crhsh_byrend, &
         consfg => s_crhsh_consfg, &
         datim => s_crhsh_datim, &
         day => s_crhsh_day, &
         dayfg => s_crhsh_dayfg, &
         dec => s_crhsh_dec, &
         delt => s_crhsh_delt, &
         delt60 => s_crhsh_delt60, &
         delts => s_crhsh_delts, &
         denl => s_crhsh_denl, &
         denr => s_crhsh_denr, &
         df => s_crhsh_df, &
         disl => s_crhsh_disl, &
         disr => s_crhsh_disr, &
         dlt1 => s_crhsh_dlt1, &
         dsolar => s_crhsh_dsolar, &
         dum1 => s_crhsh_dum1, &
         dum2 => s_crhsh_dum2, &
         dum3 => s_crhsh_dum3, &
         dum4 => s_crhsh_dum4, &
         dum5 => s_crhsh_dum5, &
         dumgen => s_crhsh_dumgen, &
         dumrch => s_crhsh_dumrch, &
         dumy => s_crhsh_dumy, &
         dumz => s_crhsh_dumz, &
         ebyrfg => s_crhsh_ebyrfg, &
         edayfg => s_crhsh_edayfg, &
         emonfg => s_crhsh_emonfg, &
         epyrfg => s_crhsh_epyrfg, &
         gqfg => s_crhsh_gqfg, &
         habsl => s_crhsh_habsl, &
         habsr => s_crhsh_habsr, &
         hdeml => s_crhsh_hdeml, &
         hdemr => s_crhsh_hdemr, &
         hfdlt => s_crhsh_hfdlt, &
         hr => s_crhsh_hr, &
         hrfg => s_crhsh_hrfg, &
         htfg => s_crhsh_htfg, &
         hydrfg => s_crhsh_hydrfg, &
         iunits => s_crhsh_iunits, &
         ivl => s_crhsh_ivl, &
         ivl1 => s_crhsh_ivl1, &
         jday => s_crhsh_jday, &
         latdeg => s_crhsh_latdeg, &
         latrad => s_crhsh_latrad, &
         lkfg => s_crhsh_lkfg, &
         londeg => s_crhsh_londeg, &
         lonstd => s_crhsh_lonstd, &
         messu => s_crhsh_messu, &
         min => s_crhsh_min, &
         mon => s_crhsh_mon, &
         msgfl => s_crhsh_msgfl, &
         mxpl => s_crhsh_mxpl, &
         mxsp => s_crhsh_mxsp, &
         nday => s_crhsh_nday, &
         ndays => s_crhsh_ndays, &
         nexits => s_crhsh_nexits, &
         nssp => s_crhsh_nssp, &
         nutfg => s_crhsh_nutfg, &
         nvpl => s_crhsh_nvpl, &
         nvpr => s_crhsh_nvpr, &
         nxtmon => s_crhsh_nxtmon, &
         ounits => s_crhsh_ounits, &
         oxfg => s_crhsh_oxfg, &
         pflag => s_crhsh_pflag, &
         phfg => s_crhsh_phfg, &
         pivl => s_crhsh_pivl, &
         pivlno => s_crhsh_pivlno, &
         plkfg => s_crhsh_plkfg, &
         punit => s_crhsh_punit, &
         pyrend => s_crhsh_pyrend, &
         rchbfg => s_crhsh_rchbfg, &
         rchid => s_crhsh_rchid, &
         rchno => s_crhsh_rchno, &
         rchpfg => s_crhsh_rchpfg, &
         sedfg => s_crhsh_sedfg, &
         shdfac => s_crhsh_shdfac, &
         skop => s_crhsh_skop, &
         so => s_crhsh_so, &
         solrad => s_crhsh_solrad, &
         spafp => s_crhsh_spafp, &
         spaknd => s_crhsh_spaknd, &
         spivl => s_crhsh_spivl, &
         spnund => s_crhsh_spnund, &
         spopno => s_crhsh_spopno, &
         spout => s_crhsh_spout, &
         stfg => s_crhsh_stfg, &
         timfg => s_crhsh_timfg, &
         topfl => s_crhsh_topfl, &
         tsa => s_crhsh_tsa, &
         tsal => s_crhsh_tsal, &
         tsar => s_crhsh_tsar, &
         twid => s_crhsh_twid, &
         unit => s_crhsh_unit, &
         uunits => s_crhsh_uunits, &
         vegfl => s_crhsh_vegfl, &
         vsal => s_crhsh_vsal, &
         vsar => s_crhsh_vsar, &
         widl => s_crhsh_widl, &
         widr => s_crhsh_widr, &
         yr => s_crhsh_yr, &
         maxosv, &
         mxcat, &
         mxcusr, &
         mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & acidfg, adfg, asvec, bflag, bivl, bivlno, bunit, byrend, &
         & consfg, datim, day, dayfg, dec, delt, delt60, delts, &
         & denl, denr, df, disl, disr, dlt1, dsolar, dum1, &
         & dum2, dum3, dum4, dum5, dumgen, dumrch, dumy, dumz, &
         & ebyrfg, edayfg, emonfg, epyrfg, gqfg, habsl, habsr, hdeml, &
         & hdemr, hfdlt, hr, hrfg, htfg, hydrfg, iunits, ivl, &
         & ivl1, jday, latdeg, latrad, lkfg, londeg, lonstd, messu, &
         & min, mon, msgfl, mxpl, mxsp, nday, ndays, nexits, &
         & nssp, nutfg, nvpl, nvpr, nxtmon, ounits, oxfg, pflag, &
         & phfg, pivl, pivlno, plkfg, punit, pyrend, rchbfg, rchid, &
         & rchno, rchpfg, sedfg, shdfac, skop, so, solrad, spafp, &
         & spaknd, spivl, spnund, spopno, spout, stfg, timfg, topfl, &
         & tsa, tsal, tsar, twid, unit, uunits, vegfl, vsal, &
         & vsar, widl, widr, yr, maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_crhsh

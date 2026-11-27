MODULE hspf_scratch_cilsl
   USE hspf_scratch_state, ONLY: &
         accsdm => s_cilsl_accsdm, &
         accsdp => s_cilsl_accsdp, &
         airtfg => s_cilsl_airtfg, &
         asvec => s_cilsl_asvec, &
         bflag => s_cilsl_bflag, &
         bivl => s_cilsl_bivl, &
         bivlno => s_cilsl_bivlno, &
         bunit => s_cilsl_bunit, &
         byrend => s_cilsl_byrend, &
         datim => s_cilsl_datim, &
         day => s_cilsl_day, &
         dayfg => s_cilsl_dayfg, &
         delt => s_cilsl_delt, &
         delt60 => s_cilsl_delt60, &
         drydfg => s_cilsl_drydfg, &
         dum1 => s_cilsl_dum1, &
         dum10 => s_cilsl_dum10, &
         dum11 => s_cilsl_dum11, &
         dum2 => s_cilsl_dum2, &
         dum3 => s_cilsl_dum3, &
         dum4 => s_cilsl_dum4, &
         dum5 => s_cilsl_dum5, &
         dum6 => s_cilsl_dum6, &
         dum7 => s_cilsl_dum7, &
         dum8 => s_cilsl_dum8, &
         dum9 => s_cilsl_dum9, &
         dumgen => s_cilsl_dumgen, &
         dumimp => s_cilsl_dumimp, &
         dumw => s_cilsl_dumw, &
         dumx => s_cilsl_dumx, &
         dumy => s_cilsl_dumy, &
         dumz => s_cilsl_dumz, &
         ebyrfg => s_cilsl_ebyrfg, &
         edayfg => s_cilsl_edayfg, &
         emonfg => s_cilsl_emonfg, &
         epyrfg => s_cilsl_epyrfg, &
         hr => s_cilsl_hr, &
         hrfg => s_cilsl_hrfg, &
         impbfg => s_cilsl_impbfg, &
         imppfg => s_cilsl_imppfg, &
         iqalfg => s_cilsl_iqalfg, &
         iunits => s_cilsl_iunits, &
         ivl => s_cilsl_ivl, &
         ivl1 => s_cilsl_ivl1, &
         iwatfg => s_cilsl_iwatfg, &
         iwcf1 => s_cilsl_iwcf1, &
         iwgfg => s_cilsl_iwgfg, &
         jeim => s_cilsl_jeim, &
         keim => s_cilsl_keim, &
         lsid => s_cilsl_lsid, &
         lsno => s_cilsl_lsno, &
         messu => s_cilsl_messu, &
         min => s_cilsl_min, &
         mon => s_cilsl_mon, &
         msgfl => s_cilsl_msgfl, &
         nday => s_cilsl_nday, &
         ndays => s_cilsl_ndays, &
         nxtmon => s_cilsl_nxtmon, &
         ounits => s_cilsl_ounits, &
         pflag => s_cilsl_pflag, &
         pivl => s_cilsl_pivl, &
         pivlno => s_cilsl_pivlno, &
         prec => s_cilsl_prec, &
         precfp => s_cilsl_precfp, &
         punit => s_cilsl_punit, &
         pyrend => s_cilsl_pyrend, &
         rainf => s_cilsl_rainf, &
         remsdm => s_cilsl_remsdm, &
         remsdp => s_cilsl_remsdp, &
         rnffp => s_cilsl_rnffp, &
         sdcf1 => s_cilsl_sdcf1, &
         sdopfg => s_cilsl_sdopfg, &
         sldfg => s_cilsl_sldfg, &
         sldif => s_cilsl_sldif, &
         sldpm1 => s_cilsl_sldpm1, &
         slds => s_cilsl_slds, &
         sldsfp => s_cilsl_sldsfp, &
         slsdfp => s_cilsl_slsdfp, &
         slsld => s_cilsl_slsld, &
         snif => s_cilsl_snif, &
         snocfp => s_cilsl_snocfp, &
         snocov => s_cilsl_snocov, &
         snowfg => s_cilsl_snowfg, &
         sofp => s_cilsl_sofp, &
         sosdfp => s_cilsl_sosdfp, &
         sosld => s_cilsl_sosld, &
         spafp => s_cilsl_spafp, &
         spaknd => s_cilsl_spaknd, &
         spivl => s_cilsl_spivl, &
         spnund => s_cilsl_spnund, &
         spopno => s_cilsl_spopno, &
         spout => s_cilsl_spout, &
         ssfp => s_cilsl_ssfp, &
         stfg => s_cilsl_stfg, &
         suro => s_cilsl_suro, &
         surs => s_cilsl_surs, &
         timfg => s_cilsl_timfg, &
         unit => s_cilsl_unit, &
         uunits => s_cilsl_uunits, &
         vasdfg => s_cilsl_vasdfg, &
         vrsdfg => s_cilsl_vrsdfg, &
         yr => s_cilsl_yr, &
         maxosv, &
         mxcat, &
         mxcusr, &
         mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         accsdm, accsdp, airtfg, asvec, bflag, bivl, bivlno, bunit, &
         byrend, datim, day, dayfg, delt, delt60, drydfg, dum1, &
         dum10, dum11, dum2, dum3, dum4, dum5, dum6, dum7, &
         dum8, dum9, dumgen, dumimp, dumw, dumx, dumy, dumz, &
         ebyrfg, edayfg, emonfg, epyrfg, hr, hrfg, impbfg, imppfg, &
         iqalfg, iunits, ivl, ivl1, iwatfg, iwcf1, iwgfg, jeim, &
         keim, lsid, lsno, messu, min, mon, msgfl, nday, &
         ndays, nxtmon, ounits, pflag, pivl, pivlno, prec, precfp, &
         punit, pyrend, rainf, remsdm, remsdp, rnffp, sdcf1, sdopfg, &
         sldfg, sldif, sldpm1, slds, sldsfp, slsdfp, slsld, snif, &
         snocfp, snocov, snowfg, sofp, sosdfp, sosld, spafp, spaknd, &
         spivl, spnund, spopno, spout, ssfp, stfg, suro, surs, &
         timfg, unit, uunits, vasdfg, vrsdfg, yr, maxosv, mxcat, &
         mxcusr, mxexit
END MODULE hspf_scratch_cilsl

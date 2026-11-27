MODULE hspf_scratch_ciliq
   USE hspf_scratch_state, ONLY: &
         acqop => s_ciliq_acqop, &
         acqopm => s_ciliq_acqopm, &
         airtfg => s_ciliq_airtfg, &
         asvec => s_ciliq_asvec, &
         bflag => s_ciliq_bflag, &
         bivl => s_ciliq_bivl, &
         bivlno => s_ciliq_bivlno, &
         bunit => s_ciliq_bunit, &
         byrend => s_ciliq_byrend, &
         datim => s_ciliq_datim, &
         day => s_ciliq_day, &
         dayfg &
         => s_ciliq_dayfg, &
         delt => s_ciliq_delt, &
         delt60 => s_ciliq_delt60, &
         dum1 => s_ciliq_dum1, &
         dum10 => &
         s_ciliq_dum10, &
         dum2 => s_ciliq_dum2, &
         dum3 => s_ciliq_dum3, &
         dum4 => s_ciliq_dum4, &
         dum5 => &
         s_ciliq_dum5, &
         dum6 => s_ciliq_dum6, &
         dum7 => s_ciliq_dum7, &
         dum8 => s_ciliq_dum8, &
         dum9 => &
         s_ciliq_dum9, &
         dumgen => s_ciliq_dumgen, &
         dumimp => s_ciliq_dumimp, &
         dumw => s_ciliq_dumw, &
         dumx => &
         s_ciliq_dumx, &
         dumy => s_ciliq_dumy, &
         dumz => s_ciliq_dumz, &
         ebyrfg => s_ciliq_ebyrfg, &
         edayfg => &
         s_ciliq_edayfg, &
         emonfg => s_ciliq_emonfg, &
         epyrfg => s_ciliq_epyrfg, &
         hr => s_ciliq_hr, &
         hrfg => &
         s_ciliq_hrfg, &
         impbfg => s_ciliq_impbfg, &
         imppfg => s_ciliq_imppfg, &
         iqacfp => s_ciliq_iqacfp, &
         iqacnm => s_ciliq_iqacnm, &
         iqaddr => s_ciliq_iqaddr, &
         iqaddx => s_ciliq_iqaddx, &
         iqadep => &
         s_ciliq_iqadep, &
         iqadfg => s_ciliq_iqadfg, &
         iqadpx => s_ciliq_iqadpx, &
         iqadwt => s_ciliq_iqadwt, &
         iqadwx => s_ciliq_iqadwx, &
         iqaffp => s_ciliq_iqaffp, &
         iqafxm => s_ciliq_iqafxm, &
         iqalfg => &
         s_ciliq_iqalfg, &
         iqcf1 => s_ciliq_iqcf1, &
         iqcf2 => s_ciliq_iqcf2, &
         iqcf3 => s_ciliq_iqcf3, &
         iqcf4 => &
         s_ciliq_iqcf4, &
         iqif => s_ciliq_iqif, &
         iunits => s_ciliq_iunits, &
         ivl => s_ciliq_ivl, &
         ivl1 => &
         s_ciliq_ivl1, &
         iwatfg => s_ciliq_iwatfg, &
         iwcf1 => s_ciliq_iwcf1, &
         iwgfg => s_ciliq_iwgfg, &
         iwif => &
         s_ciliq_iwif, &
         lifac => s_ciliq_lifac, &
         lsid => s_ciliq_lsid, &
         lsno => s_ciliq_lsno, &
         messu => &
         s_ciliq_messu, &
         min => s_ciliq_min, &
         mon => s_ciliq_mon, &
         msgfl => s_ciliq_msgfl, &
         mxqal2 => &
         s_ciliq_mxqal2, &
         mxqual => s_ciliq_mxqual, &
         nday => s_ciliq_nday, &
         ndays => s_ciliq_ndays, &
         nqof => &
         s_ciliq_nqof, &
         nqsd => s_ciliq_nqsd, &
         nqual => s_ciliq_nqual, &
         nxtmon => s_ciliq_nxtmon, &
         ounits => &
         s_ciliq_ounits, &
         pflag => s_ciliq_pflag, &
         pivl => s_ciliq_pivl, &
         pivlno => s_ciliq_pivlno, &
         potfw => &
         s_ciliq_potfw, &
         potfwm => s_ciliq_potfwm, &
         prec => s_ciliq_prec, &
         precfp => s_ciliq_precfp, &
         punit => &
         s_ciliq_punit, &
         pyrend => s_ciliq_pyrend, &
         qsdfg => s_ciliq_qsdfg, &
         qsdfp => s_ciliq_qsdfp, &
         qsofg => &
         s_ciliq_qsofg, &
         qsofp => s_ciliq_qsofp, &
         qtyid => s_ciliq_qtyid, &
         qualid => s_ciliq_qualid, &
         remqom => &
         s_ciliq_remqom, &
         remqop => s_ciliq_remqop, &
         sdcf1 => s_ciliq_sdcf1, &
         sldfg => s_ciliq_sldfg, &
         sldif => &
         s_ciliq_sldif, &
         slifp => s_ciliq_slifp, &
         sliqo => s_ciliq_sliqo, &
         sliqox => s_ciliq_sliqox, &
         sliqsp => &
         s_ciliq_sliqsp, &
         sliqsx => s_ciliq_sliqsx, &
         slsdfp => s_ciliq_slsdfp, &
         slsld => s_ciliq_slsld, &
         snif => &
         s_ciliq_snif, &
         snowfg => s_ciliq_snowfg, &
         sofp => s_ciliq_sofp, &
         soqc => s_ciliq_soqc, &
         soqcfp => &
         s_ciliq_soqcfp, &
         soqfp => s_ciliq_soqfp, &
         soqo => s_ciliq_soqo, &
         soqoc => s_ciliq_soqoc, &
         soqocx => &
         s_ciliq_soqocx, &
         soqofp => s_ciliq_soqofp, &
         soqs => s_ciliq_soqs, &
         soqsfp => s_ciliq_soqsfp, &
         soqsp => &
         s_ciliq_soqsp, &
         soqspx => s_ciliq_soqspx, &
         soqual => s_ciliq_soqual, &
         sosdfp => s_ciliq_sosdfp, &
         sosld &
         => s_ciliq_sosld, &
         spafp => s_ciliq_spafp, &
         spaknd => s_ciliq_spaknd, &
         spivl => s_ciliq_spivl, &
         spnund &
         => s_ciliq_spnund, &
         spopno => s_ciliq_spopno, &
         spout => s_ciliq_spout, &
         sqo => s_ciliq_sqo, &
         sqofp => &
         s_ciliq_sqofp, &
         stfg => s_ciliq_stfg, &
         surli => s_ciliq_surli, &
         suro => s_ciliq_suro, &
         timfg => &
         s_ciliq_timfg, &
         unit => s_ciliq_unit, &
         uunits => s_ciliq_uunits, &
         vpfwfg => s_ciliq_vpfwfg, &
         vqofg => &
         s_ciliq_vqofg, &
         wsfac => s_ciliq_wsfac, &
         yr => s_ciliq_yr, &
         maxosv, &
         mxcat, &
         mxcusr, &
         mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         acqop, acqopm, airtfg, asvec, bflag, bivl, bivlno, bunit, &
         byrend, datim, day, dayfg, delt, delt60, dum1, dum10, &
         dum2, dum3, dum4, dum5, dum6, dum7, dum8, dum9, &
         dumgen, dumimp, dumw, dumx, dumy, dumz, ebyrfg, edayfg, &
         emonfg, epyrfg, hr, hrfg, impbfg, imppfg, iqacfp, iqacnm, &
         iqaddr, iqaddx, iqadep, iqadfg, iqadpx, iqadwt, iqadwx, iqaffp, &
         iqafxm, iqalfg, iqcf1, iqcf2, iqcf3, iqcf4, iqif, iunits, &
         ivl, ivl1, iwatfg, iwcf1, iwgfg, iwif, lifac, lsid, &
         lsno, messu, min, mon, msgfl, mxqal2, mxqual, nday, &
         ndays, nqof, nqsd, nqual, nxtmon, ounits, pflag, pivl, &
         pivlno, potfw, potfwm, prec, precfp, punit, pyrend, qsdfg, &
         qsdfp, qsofg, qsofp, qtyid, qualid, remqom, remqop, sdcf1, &
         sldfg, sldif, slifp, sliqo, sliqox, sliqsp, sliqsx, slsdfp, &
         slsld, snif, snowfg, sofp, soqc, soqcfp, soqfp, soqo, &
         soqoc, soqocx, soqofp, soqs, soqsfp, soqsp, soqspx, soqual, &
         sosdfp, sosld, spafp, spaknd, spivl, spnund, spopno, spout, &
         sqo, sqofp, stfg, surli, suro, timfg, unit, uunits, &
         vpfwfg, vqofg, wsfac, yr, maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_ciliq

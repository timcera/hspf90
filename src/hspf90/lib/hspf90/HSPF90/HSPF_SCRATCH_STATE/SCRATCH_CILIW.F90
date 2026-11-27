MODULE hspf_scratch_ciliw
   USE hspf_scratch_state, ONLY: &
         airtfg => s_ciliw_airtfg, &
         airtfp => s_ciliw_airtfp, &
         airtmp => &
         s_ciliw_airtmp, &
         asvec => s_ciliw_asvec, &
         bflag => s_ciliw_bflag, &
         bivl => s_ciliw_bivl, &
         bivlno => &
         s_ciliw_bivlno, &
         bunit => s_ciliw_bunit, &
         byrend => s_ciliw_byrend, &
         csnofg => s_ciliw_csnofg, &
         datim &
         => s_ciliw_datim, &
         day => s_ciliw_day, &
         dayfg => s_ciliw_dayfg, &
         dec => s_ciliw_dec, &
         delt => &
         s_ciliw_delt, &
         delt60 => s_ciliw_delt60, &
         dum1 => s_ciliw_dum1, &
         dum10 => s_ciliw_dum10, &
         dum11 => &
         s_ciliw_dum11, &
         dum12 => s_ciliw_dum12, &
         dum2 => s_ciliw_dum2, &
         dum3 => s_ciliw_dum3, &
         dum4 => &
         s_ciliw_dum4, &
         dum5 => s_ciliw_dum5, &
         dum6 => s_ciliw_dum6, &
         dum7 => s_ciliw_dum7, &
         dum8 => &
         s_ciliw_dum8, &
         dum9 => s_ciliw_dum9, &
         dumgen => s_ciliw_dumgen, &
         dumimp => s_ciliw_dumimp, &
         dumw => &
         s_ciliw_dumw, &
         dumx => s_ciliw_dumx, &
         dumy => s_ciliw_dumy, &
         dumz => s_ciliw_dumz, &
         ebyrfg => &
         s_ciliw_ebyrfg, &
         edayfg => s_ciliw_edayfg, &
         emonfg => s_ciliw_emonfg, &
         epyrfg => s_ciliw_epyrfg, &
         fsmsfg => s_ciliw_fsmsfg, &
         hr => s_ciliw_hr, &
         hrfg => s_ciliw_hrfg, &
         icefg => s_ciliw_icefg, &
         ievfp => &
         s_ciliw_ievfp, &
         impbfg => s_ciliw_impbfg, &
         impev => s_ciliw_impev, &
         imppfg => s_ciliw_imppfg, &
         imps => &
         s_ciliw_imps, &
         impsfp => s_ciliw_impsfp, &
         iqalfg => s_ciliw_iqalfg, &
         iunits => s_ciliw_iunits, &
         ivl => &
         s_ciliw_ivl, &
         ivl1 => s_ciliw_ivl1, &
         iwatfg => s_ciliw_iwatfg, &
         iwcf1 => s_ciliw_iwcf1, &
         iwcf2 => &
         s_ciliw_iwcf2, &
         iwgfg => s_ciliw_iwgfg, &
         iwif => s_ciliw_iwif, &
         iwpm1 => s_ciliw_iwpm1, &
         iwpm2 => &
         s_ciliw_iwpm2, &
         iwpm3 => s_ciliw_iwpm3, &
         iwst1 => s_ciliw_iwst1, &
         iwst2 => s_ciliw_iwst2, &
         iwst3 => &
         s_ciliw_iwst3, &
         iwwcnt => s_ciliw_iwwcnt, &
         lsid => s_ciliw_lsid, &
         lsno => s_ciliw_lsno, &
         lsur => &
         s_ciliw_lsur, &
         messu => s_ciliw_messu, &
         min => s_ciliw_min, &
         mon => s_ciliw_mon, &
         msgfl => &
         s_ciliw_msgfl, &
         nday => s_ciliw_nday, &
         ndays => s_ciliw_ndays, &
         nsur => s_ciliw_nsur, &
         nsurm => &
         s_ciliw_nsurm, &
         nxtmon => s_ciliw_nxtmon, &
         ounits => s_ciliw_ounits, &
         packi => s_ciliw_packi, &
         pet => &
         s_ciliw_pet, &
         petadj => s_ciliw_iwst2, &
         petafp => s_ciliw_petafp, &
         petfp => s_ciliw_petfp, &
         petifp => &
         s_ciliw_petifp, &
         petinp => s_ciliw_petinp, &
         petmax => s_ciliw_petmax, &
         petmin => s_ciliw_petmin, &
         pflag &
         => s_ciliw_pflag, &
         pifp => s_ciliw_pifp, &
         pivl => s_ciliw_pivl, &
         pivlno => s_ciliw_pivlno, &
         prec => &
         s_ciliw_prec, &
         precfp => s_ciliw_precfp, &
         punit => s_ciliw_punit, &
         pyrend => s_ciliw_pyrend, &
         rainf => &
         s_ciliw_rainf, &
         reto => s_ciliw_reto, &
         rets => s_ciliw_rets, &
         retsc => s_ciliw_retsc, &
         retscm => &
         s_ciliw_retscm, &
         retsfp => s_ciliw_retsfp, &
         rnffp => s_ciliw_rnffp, &
         rtlifg => s_ciliw_rtlifg, &
         rtopfg &
         => s_ciliw_rtopfg, &
         sldfg => s_ciliw_sldfg, &
         slifp => s_ciliw_slifp, &
         slsur => s_ciliw_slsur, &
         smsfg => &
         s_ciliw_smsfg, &
         sncf1 => s_ciliw_sncf1, &
         snif => s_ciliw_snif, &
         snocfp => s_ciliw_snocfp, &
         snocov => &
         s_ciliw_snocov, &
         snowfg => s_ciliw_snowfg, &
         sofp => s_ciliw_sofp, &
         spafp => s_ciliw_spafp, &
         spaknd => &
         s_ciliw_spaknd, &
         spivl => s_ciliw_spivl, &
         spnund => s_ciliw_spnund, &
         spopno => s_ciliw_spopno, &
         spout &
         => s_ciliw_spout, &
         src => s_ciliw_src, &
         ssfp => s_ciliw_ssfp, &
         stfg => s_ciliw_stfg, &
         supy => &
         s_ciliw_supy, &
         supyfp => s_ciliw_supyfp, &
         suri => s_ciliw_suri, &
         surifp => s_ciliw_surifp, &
         surli => &
         s_ciliw_surli, &
         suro => s_ciliw_suro, &
         surs => s_ciliw_surs, &
         timfg => s_ciliw_timfg, &
         unit => &
         s_ciliw_unit, &
         uunits => s_ciliw_uunits, &
         vnnfg => s_ciliw_vnnfg, &
         vrsfg => s_ciliw_vrsfg, &
         watdif => &
         s_ciliw_watdif, &
         watin => s_ciliw_watin, &
         wyfp => s_ciliw_wyfp, &
         wyield => s_ciliw_wyield, &
         yr => &
         s_ciliw_yr, &
         maxosv, &
         mxcat, &
         mxcusr, &
         mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         airtfg, airtfp, airtmp, asvec, bflag, bivl, bivlno, bunit, &
         byrend, csnofg, datim, day, dayfg, dec, delt, delt60, &
         dum1, dum10, dum11, dum12, dum2, dum3, dum4, dum5, &
         dum6, dum7, dum8, dum9, dumgen, dumimp, dumw, dumx, &
         dumy, dumz, ebyrfg, edayfg, emonfg, epyrfg, fsmsfg, hr, &
         hrfg, icefg, ievfp, impbfg, impev, imppfg, imps, impsfp, &
         iqalfg, iunits, ivl, ivl1, iwatfg, iwcf1, iwcf2, iwgfg, &
         iwif, iwpm1, iwpm2, iwpm3, iwst1, iwst2, iwst3, iwwcnt, &
         lsid, lsno, lsur, messu, min, mon, msgfl, nday, &
         ndays, nsur, nsurm, nxtmon, ounits, packi, pet, petadj, &
         petafp, petfp, petifp, petinp, petmax, petmin, pflag, pifp, &
         pivl, pivlno, prec, precfp, punit, pyrend, rainf, reto, &
         rets, retsc, retscm, retsfp, rnffp, rtlifg, rtopfg, sldfg, &
         slifp, slsur, smsfg, sncf1, snif, snocfp, snocov, snowfg, &
         sofp, spafp, spaknd, spivl, spnund, spopno, spout, src, &
         ssfp, stfg, supy, supyfp, suri, surifp, surli, suro, &
         surs, timfg, unit, uunits, vnnfg, vrsfg, watdif, watin, &
         wyfp, wyield, yr, maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_ciliw

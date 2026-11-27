MODULE hspf_scratch_cplpq
   USE hspf_scratch_state, ONLY: &
         & acqop => s_cplpq_acqop, acqopm => s_cplpq_acqopm, agfg => s_cplpq_agfg, agwli => &
         s_cplpq_agwli, &
         & agwo => s_cplpq_agwo, airtfg => s_cplpq_airtfg, alifp => s_cplpq_alifp, aliqc => &
         s_cplpq_aliqc, &
         & aliqcx => s_cplpq_aliqcx, aofp => s_cplpq_aofp, aoqc => s_cplpq_aoqc, aoqce => &
         s_cplpq_aoqce, &
         & aoqcfp => s_cplpq_aoqcfp, aoqcm => s_cplpq_aoqcm, aoqfp => s_cplpq_aoqfp, aoqual => &
         s_cplpq_aoqual, &
         & asvec => s_cplpq_asvec, bflag => s_cplpq_bflag, bivl => s_cplpq_bivl, bivlno => &
         s_cplpq_bivlno, &
         & bunit => s_cplpq_bunit, byrend => s_cplpq_byrend, csdfp => s_cplpq_csdfp, datim => &
         s_cplpq_datim, &
         & day => s_cplpq_day, dayfg => s_cplpq_dayfg, delt => s_cplpq_delt, delt5 => &
         s_cplpq_delt5, &
         & delt60 => s_cplpq_delt60, dum1 => s_cplpq_dum1, dum10 => s_cplpq_dum10, dum11 => &
         s_cplpq_dum11, &
         & dum12 => s_cplpq_dum12, dum13 => s_cplpq_dum13, dum2 => s_cplpq_dum2, dum3 => &
         s_cplpq_dum3, &
         & dum4 => s_cplpq_dum4, dum5 => s_cplpq_dum5, dum6 => s_cplpq_dum6, dum7 => s_cplpq_dum7, &
         & dum8 => s_cplpq_dum8, dum9 => s_cplpq_dum9, dumgen => s_cplpq_dumgen, dumper => &
         s_cplpq_dumper, &
         & dumw => s_cplpq_dumw, ebyrfg => s_cplpq_ebyrfg, edayfg => s_cplpq_edayfg, emonfg => &
         s_cplpq_emonfg, &
         & epyrfg => s_cplpq_epyrfg, hr => s_cplpq_hr, hrfg => s_cplpq_hrfg, ifwli => &
         s_cplpq_ifwli, &
         & ifwo => s_cplpq_ifwo, ilifp => s_cplpq_ilifp, iliqc => s_cplpq_iliqc, iliqcx => &
         s_cplpq_iliqcx, &
         & iofp => s_cplpq_iofp, ioqc => s_cplpq_ioqc, ioqce => s_cplpq_ioqce, ioqcfp => &
         s_cplpq_ioqcfp, &
         & ioqcm => s_cplpq_ioqcm, ioqfp => s_cplpq_ioqfp, ioqual => s_cplpq_ioqual, isqo => &
         s_cplpq_isqo, &
         & isqofp => s_cplpq_isqofp, iunits => s_cplpq_iunits, ivl => s_cplpq_ivl, ivl1 => &
         s_cplpq_ivl1, &
         & lifac => s_cplpq_lifac, lsid => s_cplpq_lsid, lsno => s_cplpq_lsno, messu => &
         s_cplpq_messu, &
         & min => s_cplpq_min, mon => s_cplpq_mon, msgfl => s_cplpq_msgfl, mstlfg => &
         s_cplpq_mstlfg, &
         & mxqal2 => s_cplpq_mxqal2, mxqual => s_cplpq_mxqual, nday => s_cplpq_nday, ndays => &
         s_cplpq_ndays, &
         & nitrfg => s_cplpq_nitrfg, nqgw => s_cplpq_nqgw, nqif => s_cplpq_nqif, nqof => &
         s_cplpq_nqof, &
         & nqsd => s_cplpq_nqsd, nqual => s_cplpq_nqual, nxtmon => s_cplpq_nxtmon, ounits => &
         s_cplpq_ounits, &
         & perbfg => s_cplpq_perbfg, pero => s_cplpq_pero, perpfg => s_cplpq_perpfg, pestfg => &
         s_cplpq_pestfg, &
         & pflag => s_cplpq_pflag, phosfg => s_cplpq_phosfg, pivl => s_cplpq_pivl, pivlno => &
         s_cplpq_pivlno, &
         & pofp => s_cplpq_pofp, poqc => s_cplpq_poqc, poqcfp => s_cplpq_poqcfp, poqfp => &
         s_cplpq_poqfp, &
         & poqual => s_cplpq_poqual, potfs => s_cplpq_potfs, potfsm => s_cplpq_potfsm, potfw => &
         s_cplpq_potfw, &
         & potfwm => s_cplpq_potfwm, pqacfp => s_cplpq_pqacfp, pqacnm => s_cplpq_pqacnm, pqaddr => &
         s_cplpq_pqaddr, &
         & pqaddx => s_cplpq_pqaddx, pqadep => s_cplpq_pqadep, pqadfg => s_cplpq_pqadfg, pqadpx => &
         s_cplpq_pqadpx, &
         & pqadwt => s_cplpq_pqadwt, pqadwx => s_cplpq_pqadwx, pqaffp => s_cplpq_pqaffp, pqafxm => &
         s_cplpq_pqafxm, &
         & pqalfg => s_cplpq_pqalfg, pqcf1 => s_cplpq_pqcf1, pqcf2 => s_cplpq_pqcf2, pqcf3 => &
         s_cplpq_pqcf3, &
         & pqcf4 => s_cplpq_pqcf4, pqcf5 => s_cplpq_pqcf5, pqcf6 => s_cplpq_pqcf6, pqcf7 => &
         s_cplpq_pqcf7, &
         & pqif => s_cplpq_pqif, prec => s_cplpq_prec, precfp => s_cplpq_precfp, pstfg => &
         s_cplpq_pstfg, &
         & punit => s_cplpq_punit, pwatfg => s_cplpq_pwatfg, pwcf1 => s_cplpq_pwcf1, pwgfg => &
         s_cplpq_pwgfg, &
         & pwif => s_cplpq_pwif, pyrend => s_cplpq_pyrend, qagwfg => s_cplpq_qagwfg, qagwfp => &
         s_cplpq_qagwfp, &
         & qifwfg => s_cplpq_qifwfg, qifwfp => s_cplpq_qifwfp, qsdfg => s_cplpq_qsdfg, qsdfp => &
         s_cplpq_qsdfp, &
         & qsofg => s_cplpq_qsofg, qsofp => s_cplpq_qsofp, qtyid => s_cplpq_qtyid, qualid => &
         s_cplpq_qualid, &
         & remqom => s_cplpq_remqom, remqop => s_cplpq_remqop, scqsfp => s_cplpq_scqsfp, scrqs => &
         s_cplpq_scrqs, &
         & scrsd => s_cplpq_scrsd, sdcf1 => s_cplpq_sdcf1, sdif => s_cplpq_sdif, sedfg => &
         s_cplpq_sedfg, &
         & slifp => s_cplpq_slifp, sliqo => s_cplpq_sliqo, sliqox => s_cplpq_sliqox, sliqsp => &
         s_cplpq_sliqsp, &
         & sliqsx => s_cplpq_sliqsx, slsdfp => s_cplpq_slsdfp, slsed => s_cplpq_slsed, snif => &
         s_cplpq_snif, &
         & snowfg => s_cplpq_snowfg, sofp => s_cplpq_sofp, soqc => s_cplpq_soqc, soqcfp => &
         s_cplpq_soqcfp, &
         & soqfp => s_cplpq_soqfp, soqo => s_cplpq_soqo, soqoc => s_cplpq_soqoc, soqocx => &
         s_cplpq_soqocx, &
         & soqofp => s_cplpq_soqofp, soqs => s_cplpq_soqs, soqsfp => s_cplpq_soqsfp, soqsp => &
         s_cplpq_soqsp, &
         & soqspx => s_cplpq_soqspx, soqual => s_cplpq_soqual, spafp => s_cplpq_spafp, spaknd => &
         s_cplpq_spaknd, &
         & spivl => s_cplpq_spivl, spnund => s_cplpq_spnund, spopno => s_cplpq_spopno, spout => &
         s_cplpq_spout, &
         & sqo => s_cplpq_sqo, sqofp => s_cplpq_sqofp, stfg => s_cplpq_stfg, surli => &
         s_cplpq_surli, &
         & suro => s_cplpq_suro, timfg => s_cplpq_timfg, tracfg => s_cplpq_tracfg, unit => &
         s_cplpq_unit, &
         & uunits => s_cplpq_uunits, vaqcfg => s_cplpq_vaqcfg, viqcfg => s_cplpq_viqcfg, vpfsfg => &
         s_cplpq_vpfsfg, &
         & vpfwfg => s_cplpq_vpfwfg, vqofg => s_cplpq_vqofg, washqs => s_cplpq_washqs, wsdfp => &
         s_cplpq_wsdfp, &
         & wsfac => s_cplpq_wsfac, wsqsfp => s_cplpq_wsqsfp, wssd => s_cplpq_wssd, yr => &
         s_cplpq_yr, &
         & maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & acqop, acqopm, agfg, agwli, agwo, airtfg, alifp, aliqc, &
         & aliqcx, aofp, aoqc, aoqce, aoqcfp, aoqcm, aoqfp, aoqual, &
         & asvec, bflag, bivl, bivlno, bunit, byrend, csdfp, datim, &
         & day, dayfg, delt, delt5, delt60, dum1, dum10, dum11, &
         & dum12, dum13, dum2, dum3, dum4, dum5, dum6, dum7, &
         & dum8, dum9, dumgen, dumper, dumw, ebyrfg, edayfg, emonfg, &
         & epyrfg, hr, hrfg, ifwli, ifwo, ilifp, iliqc, iliqcx, &
         & iofp, ioqc, ioqce, ioqcfp, ioqcm, ioqfp, ioqual, isqo, &
         & isqofp, iunits, ivl, ivl1, lifac, lsid, lsno, messu, &
         & min, mon, msgfl, mstlfg, mxqal2, mxqual, nday, ndays, &
         & nitrfg, nqgw, nqif, nqof, nqsd, nqual, nxtmon, ounits, &
         & perbfg, pero, perpfg, pestfg, pflag, phosfg, pivl, pivlno, &
         & pofp, poqc, poqcfp, poqfp, poqual, potfs, potfsm, potfw, &
         & potfwm, pqacfp, pqacnm, pqaddr, pqaddx, pqadep, pqadfg, pqadpx, &
         & pqadwt, pqadwx, pqaffp, pqafxm, pqalfg, pqcf1, pqcf2, pqcf3, &
         & pqcf4, pqcf5, pqcf6, pqcf7, pqif, prec, precfp, pstfg, &
         & punit, pwatfg, pwcf1, pwgfg, pwif, pyrend, qagwfg, qagwfp, &
         & qifwfg, qifwfp, qsdfg, qsdfp, qsofg, qsofp, qtyid, qualid, &
         & remqom, remqop, scqsfp, scrqs, scrsd, sdcf1, sdif, sedfg, &
         & slifp, sliqo, sliqox, sliqsp, sliqsx, slsdfp, slsed, snif, &
         & snowfg, sofp, soqc, soqcfp, soqfp, soqo, soqoc, soqocx, &
         & soqofp, soqs, soqsfp, soqsp, soqspx, soqual, spafp, spaknd, &
         & spivl, spnund, spopno, spout, sqo, sqofp, stfg, surli, &
         & suro, timfg, tracfg, unit, uunits, vaqcfg, viqcfg, vpfsfg, &
         & vpfwfg, vqofg, washqs, wsdfp, wsfac, wsqsfp, wssd, yr, &
         & maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_cplpq

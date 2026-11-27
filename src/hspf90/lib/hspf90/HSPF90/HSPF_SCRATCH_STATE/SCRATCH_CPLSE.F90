MODULE hspf_scratch_cplse
   USE hspf_scratch_state, ONLY: &
         & affix => s_cplse_affix, agfg => s_cplse_agfg, airtfg => s_cplse_airtfg, asvec => &
         s_cplse_asvec, &
         & bflag => s_cplse_bflag, bivl => s_cplse_bivl, bivlno => s_cplse_bivlno, bunit => &
         s_cplse_bunit, &
         & byrend => s_cplse_byrend, cover => s_cplse_cover, coverm => s_cplse_coverm, covmfp => &
         s_cplse_covmfp, &
         & covrfp => s_cplse_covrfp, crvfg => s_cplse_crvfg, csdfp => s_cplse_csdfp, csnofg => &
         s_cplse_csnofg, &
         & datim => s_cplse_datim, day => s_cplse_day, dayfg => s_cplse_dayfg, delt => &
         s_cplse_delt, &
         & delt5 => s_cplse_delt5, delt60 => s_cplse_delt60, det => s_cplse_det, detfp => &
         s_cplse_detfp, &
         & dets => s_cplse_dets, detsfp => s_cplse_detsfp, drydfg => s_cplse_drydfg, dum1 => &
         s_cplse_dum1, &
         & dum10 => s_cplse_dum10, dum11 => s_cplse_dum11, dum12 => s_cplse_dum12, dum13 => &
         s_cplse_dum13, &
         & dum2 => s_cplse_dum2, dum3 => s_cplse_dum3, dum4 => s_cplse_dum4, dum5 => s_cplse_dum5, &
         & dum6 => s_cplse_dum6, dum7 => s_cplse_dum7, dum8 => s_cplse_dum8, dum9 => s_cplse_dum9, &
         & dumgen => s_cplse_dumgen, dumper => s_cplse_dumper, dumw => s_cplse_dumw, ebyrfg => &
         s_cplse_ebyrfg, &
         & edayfg => s_cplse_edayfg, emonfg => s_cplse_emonfg, epyrfg => s_cplse_epyrfg, hr => &
         s_cplse_hr, &
         & hrfg => s_cplse_hrfg, iunits => s_cplse_iunits, ivl => s_cplse_ivl, ivl1 => &
         s_cplse_ivl1, &
         & jger => s_cplse_jger, jrer => s_cplse_jrer, jser => s_cplse_jser, kger => s_cplse_kger, &
         & krer => s_cplse_krer, kser => s_cplse_kser, lsid => s_cplse_lsid, lsno => s_cplse_lsno, &
         & messu => s_cplse_messu, min => s_cplse_min, mon => s_cplse_mon, msgfl => s_cplse_msgfl, &
         & mstlfg => s_cplse_mstlfg, ncanpy => s_cplse_ncanpy, nday => s_cplse_nday, ndays => &
         s_cplse_ndays, &
         & nitrfg => s_cplse_nitrfg, nvsi => s_cplse_nvsi, nvsifp => s_cplse_nvsifp, nvsim => &
         s_cplse_nvsim, &
         & nxtmon => s_cplse_nxtmon, ounits => s_cplse_ounits, perbfg => s_cplse_perbfg, perpfg => &
         s_cplse_perpfg, &
         & pestfg => s_cplse_pestfg, pflag => s_cplse_pflag, phosfg => s_cplse_phosfg, pivl => &
         s_cplse_pivl, &
         & pivlno => s_cplse_pivlno, pqalfg => s_cplse_pqalfg, preca => s_cplse_preca, precfp => &
         s_cplse_precfp, &
         & pstfg => s_cplse_pstfg, punit => s_cplse_punit, pwatfg => s_cplse_pwatfg, pwcf1 => &
         s_cplse_pwcf1, &
         & pwgfg => s_cplse_pwgfg, pyrend => s_cplse_pyrend, rainf => s_cplse_rainf, rnffp => &
         s_cplse_rnffp, &
         & scrsd => s_cplse_scrsd, sdcf1 => s_cplse_sdcf1, sdcf3 => s_cplse_sdcf3, sdif => &
         s_cplse_sdif, &
         & sdopfg => s_cplse_sdopfg, sedfg => s_cplse_sedfg, sedpm1 => s_cplse_sedpm1, slsdfp => &
         s_cplse_slsdfp, &
         & slsed => s_cplse_slsed, smpf => s_cplse_smpf, snocfp => s_cplse_snocfp, snocov => &
         s_cplse_snocov, &
         & snowfg => s_cplse_snowfg, sofp => s_cplse_sofp, sosdfp => s_cplse_sosdfp, sosed => &
         s_cplse_sosed, &
         & spafp => s_cplse_spafp, spaknd => s_cplse_spaknd, spivl => s_cplse_spivl, spnund => &
         s_cplse_spnund, &
         & spopno => s_cplse_spopno, spout => s_cplse_spout, ssfp => s_cplse_ssfp, stcap => &
         s_cplse_stcap, &
         & stcfp => s_cplse_stcfp, stfg => s_cplse_stfg, suro => s_cplse_suro, surs => &
         s_cplse_surs, &
         & timfg => s_cplse_timfg, tracfg => s_cplse_tracfg, unit => s_cplse_unit, uunits => &
         s_cplse_uunits, &
         & vsivfg => s_cplse_vsivfg, wsdfp => s_cplse_wsdfp, wssd => s_cplse_wssd, yr => &
         s_cplse_yr, &
         & maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & affix, agfg, airtfg, asvec, bflag, bivl, bivlno, bunit, &
         & byrend, cover, coverm, covmfp, covrfp, crvfg, csdfp, csnofg, &
         & datim, day, dayfg, delt, delt5, delt60, det, detfp, &
         & dets, detsfp, drydfg, dum1, dum10, dum11, dum12, dum13, &
         & dum2, dum3, dum4, dum5, dum6, dum7, dum8, dum9, &
         & dumgen, dumper, dumw, ebyrfg, edayfg, emonfg, epyrfg, hr, &
         & hrfg, iunits, ivl, ivl1, jger, jrer, jser, kger, &
         & krer, kser, lsid, lsno, messu, min, mon, msgfl, &
         & mstlfg, ncanpy, nday, ndays, nitrfg, nvsi, nvsifp, nvsim, &
         & nxtmon, ounits, perbfg, perpfg, pestfg, pflag, phosfg, pivl, &
         & pivlno, pqalfg, preca, precfp, pstfg, punit, pwatfg, pwcf1, &
         & pwgfg, pyrend, rainf, rnffp, scrsd, sdcf1, sdcf3, sdif, &
         & sdopfg, sedfg, sedpm1, slsdfp, slsed, smpf, snocfp, snocov, &
         & snowfg, sofp, sosdfp, sosed, spafp, spaknd, spivl, spnund, &
         & spopno, spout, ssfp, stcap, stcfp, stfg, suro, surs, &
         & timfg, tracfg, unit, uunits, vsivfg, wsdfp, wssd, yr, &
         & maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_cplse

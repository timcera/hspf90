MODULE hspf_scratch_cplms
   USE hspf_scratch_state, ONLY: &
         & agfg => s_cplms_agfg, agwi => s_cplms_agwi, agwo => s_cplms_agwo, agws => s_cplms_agws, &
         & agwsfp => s_cplms_agwsfp, aifp => s_cplms_aifp, airtfg => s_cplms_airtfg, aofp => &
         s_cplms_aofp, &
         & asvec => s_cplms_asvec, bflag => s_cplms_bflag, bivl => s_cplms_bivl, bivlno => &
         s_cplms_bivlno, &
         & bunit => s_cplms_bunit, byrend => s_cplms_byrend, cfinma => s_cplms_cfinma, datim => &
         s_cplms_datim, &
         & day => s_cplms_day, dayfg => s_cplms_dayfg, delt => s_cplms_delt, delt5 => &
         s_cplms_delt5, &
         & delt60 => s_cplms_delt60, dum1 => s_cplms_dum1, dum10 => s_cplms_dum10, dum11 => &
         s_cplms_dum11, &
         & dum12 => s_cplms_dum12, dum13 => s_cplms_dum13, dum14 => s_cplms_dum14, dum15 => &
         s_cplms_dum15, &
         & dum2 => s_cplms_dum2, dum3 => s_cplms_dum3, dum4 => s_cplms_dum4, dum5 => s_cplms_dum5, &
         & dum6 => s_cplms_dum6, dum7 => s_cplms_dum7, dum8 => s_cplms_dum8, dum9 => s_cplms_dum9, &
         & dumgen => s_cplms_dumgen, dumper => s_cplms_dumper, dumw => s_cplms_dumw, ebyrfg => &
         s_cplms_ebyrfg, &
         & edayfg => s_cplms_edayfg, emonfg => s_cplms_emonfg, epyrfg => s_cplms_epyrfg, frac => &
         s_cplms_frac, &
         & fracfp => s_cplms_fracfp, hr => s_cplms_hr, hrfg => s_cplms_hrfg, ifwi => s_cplms_ifwi, &
         & ifwo => s_cplms_ifwo, ifws => s_cplms_ifws, igifp => s_cplms_igifp, igwi => &
         s_cplms_igwi, &
         & iifp => s_cplms_iifp, inffp => s_cplms_inffp, infil => s_cplms_infil, iofp => &
         s_cplms_iofp, &
         & irdmfp => s_cplms_irdmfp, isfp => s_cplms_isfp, iunits => s_cplms_iunits, ivl => &
         s_cplms_ivl, &
         & ivl1 => s_cplms_ivl1, llpf => s_cplms_llpf, lsid => s_cplms_lsid, lsno => s_cplms_lsno, &
         & lzs => s_cplms_lzs, lzsfp => s_cplms_lzsfp, lzsn => s_cplms_lzsn, messu => &
         s_cplms_messu, &
         & min => s_cplms_min, mon => s_cplms_mon, msgfl => s_cplms_msgfl, mst => s_cplms_mst, &
         & mstfp => s_cplms_mstfp, mstlfg => s_cplms_mstlfg, mstpm => s_cplms_mstpm, nday => &
         s_cplms_nday, &
         & ndays => s_cplms_ndays, nitrfg => s_cplms_nitrfg, nxtmon => s_cplms_nxtmon, ounits => &
         s_cplms_ounits, &
         & pcfp => s_cplms_pcfp, perbfg => s_cplms_perbfg, perc => s_cplms_perc, perpfg => &
         s_cplms_perpfg, &
         & pestfg => s_cplms_pestfg, pflag => s_cplms_pflag, phosfg => s_cplms_phosfg, pivl => &
         s_cplms_pivl, &
         & pivlno => s_cplms_pivlno, pqalfg => s_cplms_pqalfg, pstfg => s_cplms_pstfg, punit => &
         s_cplms_punit, &
         & pwatfg => s_cplms_pwatfg, pwcf1 => s_cplms_pwcf1, pwcf5 => s_cplms_pwcf5, pwgfg => &
         s_cplms_pwgfg, &
         & pyrend => s_cplms_pyrend, sedfg => s_cplms_sedfg, slmpf => s_cplms_slmpf, snowfg => &
         s_cplms_snowfg, &
         & sofp => s_cplms_sofp, spafp => s_cplms_spafp, spaknd => s_cplms_spaknd, spivl => &
         s_cplms_spivl, &
         & spnund => s_cplms_spnund, spopno => s_cplms_spopno, spout => s_cplms_spout, ssfp => &
         s_cplms_ssfp, &
         & stfg => s_cplms_stfg, suri => s_cplms_suri, surifp => s_cplms_surifp, suro => &
         s_cplms_suro, &
         & surs => s_cplms_surs, surss => s_cplms_surss, timfg => s_cplms_timfg, tracfg => &
         s_cplms_tracfg, &
         & ulpf => s_cplms_ulpf, unit => s_cplms_unit, uunits => s_cplms_uunits, uzi => &
         s_cplms_uzi, &
         & uzifp => s_cplms_uzifp, uzs => s_cplms_uzs, uzsfp => s_cplms_uzsfp, uzsn => &
         s_cplms_uzsn, &
         & uzsnm => s_cplms_uzsnm, vuzfg => s_cplms_vuzfg, yr => s_cplms_yr, maxosv, &
         & mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & agfg, agwi, agwo, agws, agwsfp, aifp, airtfg, aofp, &
         & asvec, bflag, bivl, bivlno, bunit, byrend, cfinma, datim, &
         & day, dayfg, delt, delt5, delt60, dum1, dum10, dum11, &
         & dum12, dum13, dum14, dum15, dum2, dum3, dum4, dum5, &
         & dum6, dum7, dum8, dum9, dumgen, dumper, dumw, ebyrfg, &
         & edayfg, emonfg, epyrfg, frac, fracfp, hr, hrfg, ifwi, &
         & ifwo, ifws, igifp, igwi, iifp, inffp, infil, iofp, &
         & irdmfp, isfp, iunits, ivl, ivl1, llpf, lsid, lsno, &
         & lzs, lzsfp, lzsn, messu, min, mon, msgfl, mst, &
         & mstfp, mstlfg, mstpm, nday, ndays, nitrfg, nxtmon, ounits, &
         & pcfp, perbfg, perc, perpfg, pestfg, pflag, phosfg, pivl, &
         & pivlno, pqalfg, pstfg, punit, pwatfg, pwcf1, pwcf5, pwgfg, &
         & pyrend, sedfg, slmpf, snowfg, sofp, spafp, spaknd, spivl, &
         & spnund, spopno, spout, ssfp, stfg, suri, surifp, suro, &
         & surs, surss, timfg, tracfg, ulpf, unit, uunits, uzi, &
         & uzifp, uzs, uzsfp, uzsn, uzsnm, vuzfg, yr, maxosv, &
         & mxcat, mxcusr, mxexit
END MODULE hspf_scratch_cplms

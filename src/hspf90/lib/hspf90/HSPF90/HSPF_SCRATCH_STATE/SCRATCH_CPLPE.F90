MODULE hspf_scratch_cplpe
   USE hspf_scratch_state, ONLY: &
         & acvfg => s_cplpe_acvfg, adegfp => s_cplpe_adegfp, adopfg => s_cplpe_adopfg, agfg => &
         s_cplpe_agfg, &
         & aggtfg => s_cplpe_aggtfg, airtfg => s_cplpe_airtfg, alsm => s_cplpe_alsm, aps => &
         s_cplpe_aps, &
         & apsfp => s_cplpe_apsfp, apspm => s_cplpe_apspm, asvec => s_cplpe_asvec, axjct => &
         s_cplpe_axjct, &
         & axst => s_cplpe_axst, bflag => s_cplpe_bflag, bivl => s_cplpe_bivl, bivlno => &
         s_cplpe_bivlno, &
         & bunit => s_cplpe_bunit, byrend => s_cplpe_byrend, datim => s_cplpe_datim, day => &
         s_cplpe_day, &
         & dayfg => s_cplpe_dayfg, degps => s_cplpe_degps, delt => s_cplpe_delt, delt5 => &
         s_cplpe_delt5, &
         & delt60 => s_cplpe_delt60, dum1 => s_cplpe_dum1, dum2 => s_cplpe_dum2, dum3 => &
         s_cplpe_dum3, &
         & dum4 => s_cplpe_dum4, dum5 => s_cplpe_dum5, dum6 => s_cplpe_dum6, dum7 => s_cplpe_dum7, &
         & dum8 => s_cplpe_dum8, dumgen => s_cplpe_dumgen, dumper => s_cplpe_dumper, dumw => &
         s_cplpe_dumw, &
         & ebyrfg => s_cplpe_ebyrfg, edayfg => s_cplpe_edayfg, emonfg => s_cplpe_emonfg, epyrfg => &
         s_cplpe_epyrfg, &
         & frac => s_cplpe_frac, fracfp => s_cplpe_fracfp, gpspm => s_cplpe_gpspm, hr => &
         s_cplpe_hr, &
         & hrfg => s_cplpe_hrfg, ips => s_cplpe_ips, ipsfp => s_cplpe_ipsfp, itmxps => &
         s_cplpe_itmxps, &
         & iunits => s_cplpe_iunits, ivl => s_cplpe_ivl, ivl1 => s_cplpe_ivl1, lcvfg => &
         s_cplpe_lcvfg, &
         & ldegfp => s_cplpe_ldegfp, lgtfp => s_cplpe_lgtfp, lgtmp => s_cplpe_lgtmp, lipss => &
         s_cplpe_lipss, &
         & lipssx => s_cplpe_lipssx, lisdps => s_cplpe_lisdps, lisdpx => s_cplpe_lisdpx, llsm => &
         s_cplpe_llsm, &
         & lps => s_cplpe_lps, lpsfp => s_cplpe_lpsfp, lpspm => s_cplpe_lpspm, lsid => &
         s_cplpe_lsid, &
         & lsno => s_cplpe_lsno, lxjct => s_cplpe_lxjct, lxst => s_cplpe_lxst, messu => &
         s_cplpe_messu, &
         & min => s_cplpe_min, mon => s_cplpe_mon, msgfl => s_cplpe_msgfl, mst => s_cplpe_mst, &
         & mstfp => s_cplpe_mstfp, mstlfg => s_cplpe_mstlfg, nday => s_cplpe_nday, ndays => &
         s_cplpe_ndays, &
         & nitrfg => s_cplpe_nitrfg, npst => s_cplpe_npst, nxtmon => s_cplpe_nxtmon, osdpsx => &
         s_cplpe_osdpsx, &
         & ounits => s_cplpe_ounits, peacfp => s_cplpe_peacfp, peacnm => s_cplpe_peacnm, peaddr => &
         s_cplpe_peaddr, &
         & peaddx => s_cplpe_peaddx, peadep => s_cplpe_peadep, peadfg => s_cplpe_peadfg, peadpx => &
         s_cplpe_peadpx, &
         & peadwt => s_cplpe_peadwt, peadwx => s_cplpe_peadwx, peaffp => s_cplpe_peaffp, peafxm => &
         s_cplpe_peafxm, &
         & perbfg => s_cplpe_perbfg, perpfg => s_cplpe_perpfg, pestfg => s_cplpe_pestfg, pflag => &
         s_cplpe_pflag, &
         & phosfg => s_cplpe_phosfg, pivl => s_cplpe_pivl, pivlno => s_cplpe_pivlno, popsfp => &
         s_cplpe_popsfp, &
         & popst => s_cplpe_popst, pqalfg => s_cplpe_pqalfg, prec => s_cplpe_prec, precfp => &
         s_cplpe_precfp, &
         & pscfx1 => s_cplpe_pscfx1, pscfx2 => s_cplpe_pscfx2, pscfx3 => s_cplpe_pscfx3, pscfx4 => &
         s_cplpe_pscfx4, &
         & pscfx5 => s_cplpe_pscfx5, pscfx6 => s_cplpe_pscfx6, psecnt => s_cplpe_psecnt, psflag => &
         s_cplpe_psflag, &
         & pssif => s_cplpe_pssif, pstfg => s_cplpe_pstfg, pswcnt => s_cplpe_pswcnt, punit => &
         s_cplpe_punit, &
         & pwatfg => s_cplpe_pwatfg, pwgfg => s_cplpe_pwgfg, pyrend => s_cplpe_pyrend, scvfg => &
         s_cplpe_scvfg, &
         & sdegfp => s_cplpe_sdegfp, sdps => s_cplpe_sdps, sdpsfp => s_cplpe_sdpsfp, sdpsif => &
         s_cplpe_sdpsif, &
         & sedfg => s_cplpe_sedfg, slme => s_cplpe_slme, slsm => s_cplpe_slsm, sltfp => &
         s_cplpe_sltfp, &
         & sltmp => s_cplpe_sltmp, snif => s_cplpe_snif, snowfg => s_cplpe_snowfg, soild => &
         s_cplpe_soild, &
         & soilm => s_cplpe_soilm, sopest => s_cplpe_sopest, sopsfp => s_cplpe_sopsfp, sosdfp => &
         s_cplpe_sosdfp, &
         & sosdps => s_cplpe_sosdps, sosed => s_cplpe_sosed, spafp => s_cplpe_spafp, spaknd => &
         s_cplpe_spaknd, &
         & spivl => s_cplpe_spivl, spnund => s_cplpe_spnund, spopno => s_cplpe_spopno, spout => &
         s_cplpe_spout, &
         & sps => s_cplpe_sps, spsfp => s_cplpe_spsfp, spspm => s_cplpe_spspm, sspss => &
         s_cplpe_sspss, &
         & sspssx => s_cplpe_sspssx, stfg => s_cplpe_stfg, sxjct => s_cplpe_sxjct, sxst => &
         s_cplpe_sxst, &
         & tdegfp => s_cplpe_tdegfp, timfg => s_cplpe_timfg, topsfp => s_cplpe_topsfp, topst => &
         s_cplpe_topst, &
         & totps => s_cplpe_totps, totpst => s_cplpe_totpst, tpesfp => s_cplpe_tpesfp, tps => &
         s_cplpe_tps, &
         & tpsfp => s_cplpe_tpsfp, tpst => s_cplpe_tpst, tpstfp => s_cplpe_tpstfp, tracfg => &
         s_cplpe_tracfg, &
         & tspss => s_cplpe_tspss, tspssx => s_cplpe_tspssx, ucvfg => s_cplpe_ucvfg, udegfp => &
         s_cplpe_udegfp, &
         & ulsm => s_cplpe_ulsm, ultfp => s_cplpe_ultfp, ultmp => s_cplpe_ultmp, unit => &
         s_cplpe_unit, &
         & ups => s_cplpe_ups, upsfp => s_cplpe_upsfp, upspm => s_cplpe_upspm, uunits => &
         s_cplpe_uunits, &
         & uxjct => s_cplpe_uxjct, uxst => s_cplpe_uxst, yr => s_cplpe_yr, maxosv, &
         & mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & acvfg, adegfp, adopfg, agfg, aggtfg, airtfg, alsm, aps, &
         & apsfp, apspm, asvec, axjct, axst, bflag, bivl, bivlno, &
         & bunit, byrend, datim, day, dayfg, degps, delt, delt5, &
         & delt60, dum1, dum2, dum3, dum4, dum5, dum6, dum7, &
         & dum8, dumgen, dumper, dumw, ebyrfg, edayfg, emonfg, epyrfg, &
         & frac, fracfp, gpspm, hr, hrfg, ips, ipsfp, itmxps, &
         & iunits, ivl, ivl1, lcvfg, ldegfp, lgtfp, lgtmp, lipss, &
         & lipssx, lisdps, lisdpx, llsm, lps, lpsfp, lpspm, lsid, &
         & lsno, lxjct, lxst, messu, min, mon, msgfl, mst, &
         & mstfp, mstlfg, nday, ndays, nitrfg, npst, nxtmon, osdpsx, &
         & ounits, peacfp, peacnm, peaddr, peaddx, peadep, peadfg, peadpx, &
         & peadwt, peadwx, peaffp, peafxm, perbfg, perpfg, pestfg, pflag, &
         & phosfg, pivl, pivlno, popsfp, popst, pqalfg, prec, precfp, &
         & pscfx1, pscfx2, pscfx3, pscfx4, pscfx5, pscfx6, psecnt, psflag, &
         & pssif, pstfg, pswcnt, punit, pwatfg, pwgfg, pyrend, scvfg, &
         & sdegfp, sdps, sdpsfp, sdpsif, sedfg, slme, slsm, sltfp, &
         & sltmp, snif, snowfg, soild, soilm, sopest, sopsfp, sosdfp, &
         & sosdps, sosed, spafp, spaknd, spivl, spnund, spopno, spout, &
         & sps, spsfp, spspm, sspss, sspssx, stfg, sxjct, sxst, &
         & tdegfp, timfg, topsfp, topst, totps, totpst, tpesfp, tps, &
         & tpsfp, tpst, tpstfp, tracfg, tspss, tspssx, ucvfg, udegfp, &
         & ulsm, ultfp, ultmp, unit, ups, upsfp, upspm, uunits, &
         & uxjct, uxst, yr, maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_cplpe

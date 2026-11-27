MODULE hspf_scratch_cplph
   USE hspf_scratch_state, ONLY: &
         & agfg => s_cplph_agfg, aggtfg => s_cplph_aggtfg, agws => s_cplph_agws, airtfg => &
         s_cplph_airtfg, &
         & akplp => s_cplph_akplp, akplpm => s_cplph_akplpm, alsm => s_cplph_alsm, ap => &
         s_cplph_ap, &
         & apdfc => s_cplph_apdfc, apfp => s_cplph_apfp, appm => s_cplph_appm, apputg => &
         s_cplph_apputg, &
         & aprxf => s_cplph_aprxf, apuptg => s_cplph_apuptg, apuptm => s_cplph_apuptm, asvec => &
         s_cplph_asvec, &
         & bflag => s_cplph_bflag, bivl => s_cplph_bivl, bivlno => s_cplph_bivlno, bivlp => &
         s_cplph_bivlp, &
         & bnump => s_cplph_bnump, bunit => s_cplph_bunit, byrend => s_cplph_byrend, civlp => &
         s_cplph_civlp, &
         & cnump => s_cplph_cnump, crpdat => s_cplph_crpdat, crpday => s_cplph_crpday, crpfrc => &
         s_cplph_crpfrc, &
         & datim => s_cplph_datim, day => s_cplph_day, dayfg => s_cplph_dayfg, delt => &
         s_cplph_delt, &
         & delt5 => s_cplph_delt5, delt60 => s_cplph_delt60, dum1 => s_cplph_dum1, dum10 => &
         s_cplph_dum10, &
         & dum11 => s_cplph_dum11, dum12 => s_cplph_dum12, dum13 => s_cplph_dum13, dum14 => &
         s_cplph_dum14, &
         & dum15 => s_cplph_dum15, dum2 => s_cplph_dum2, dum3 => s_cplph_dum3, dum4 => &
         s_cplph_dum4, &
         & dum5 => s_cplph_dum5, dum6 => s_cplph_dum6, dum7 => s_cplph_dum7, dum8 => s_cplph_dum8, &
         & dum9 => s_cplph_dum9, dumgen => s_cplph_dumgen, dumper => s_cplph_dumper, dumw => &
         s_cplph_dumw, &
         & ebyrfg => s_cplph_ebyrfg, edayfg => s_cplph_edayfg, emonfg => s_cplph_emonfg, epyrfg => &
         s_cplph_epyrfg, &
         & forpfg => s_cplph_forpfg, frac => s_cplph_frac, fracfp => s_cplph_fracfp, gppm => &
         s_cplph_gppm, &
         & hr => s_cplph_hr, hrfg => s_cplph_hrfg, ip => s_cplph_ip, ipfp => s_cplph_ipfp, &
         & itmaxp => s_cplph_itmaxp, iunits => s_cplph_iunits, ivl => s_cplph_ivl, ivl1 => &
         s_cplph_ivl1, &
         & kplp => s_cplph_kplp, lgtfp => s_cplph_lgtfp, lgtmp => s_cplph_lgtmp, lip4s => &
         s_cplph_lip4s, &
         & lip4sx => s_cplph_lip4sx, lisdpx => s_cplph_lisdpx, lisedp => s_cplph_lisedp, lkplp => &
         s_cplph_lkplp, &
         & lkplpm => s_cplph_lkplpm, llsm => s_cplph_llsm, lp => s_cplph_lp, lpdfc => &
         s_cplph_lpdfc, &
         & lpfp => s_cplph_lpfp, lppm => s_cplph_lppm, lpputg => s_cplph_lpputg, lprxf => &
         s_cplph_lprxf, &
         & lpuptg => s_cplph_lpuptg, lpuptm => s_cplph_lpuptm, lsid => s_cplph_lsid, lsno => &
         s_cplph_lsno, &
         & lzs => s_cplph_lzs, messu => s_cplph_messu, min => s_cplph_min, mon => s_cplph_mon, &
         & msgfl => s_cplph_msgfl, mst => s_cplph_mst, mstfp => s_cplph_mstfp, mstlfg => &
         s_cplph_mstlfg, &
         & ncrp => s_cplph_ncrp, nday => s_cplph_nday, ndays => s_cplph_ndays, nitrfg => &
         s_cplph_nitrfg, &
         & nuptfg => s_cplph_nuptfg, nxtmon => s_cplph_nxtmon, orpmn => s_cplph_orpmn, orpmnx => &
         s_cplph_orpmnx, &
         & osdpfp => s_cplph_osdpfp, ounits => s_cplph_ounits, p4imb => s_cplph_p4imb, p4imbx => &
         s_cplph_p4imbx, &
         & pcfx1 => s_cplph_pcfx1, pcfx2 => s_cplph_pcfx2, pcfx3 => s_cplph_pcfx3, pcfx4 => &
         s_cplph_pcfx4, &
         & pcfx5 => s_cplph_pcfx5, pcfx6 => s_cplph_pcfx6, pcfx7 => s_cplph_pcfx7, pdfct => &
         s_cplph_pdfct, &
         & pdfctx => s_cplph_pdfctx, pecnt => s_cplph_pecnt, perbfg => s_cplph_perbfg, perpfg => &
         s_cplph_perpfg, &
         & pestfg => s_cplph_pestfg, pflag => s_cplph_pflag, phacfp => s_cplph_phacfp, phacnm => &
         s_cplph_phacnm, &
         & phaddr => s_cplph_phaddr, phaddx => s_cplph_phaddx, phadep => s_cplph_phadep, phadfg => &
         s_cplph_phadfg, &
         & phadpx => s_cplph_phadpx, phadwt => s_cplph_phadwt, phadwx => s_cplph_phadwx, phaffp => &
         s_cplph_phaffp, &
         & phafxm => s_cplph_phafxm, phofg => s_cplph_phofg, phoif => s_cplph_phoif, phoifx => &
         s_cplph_phoifx, &
         & pholif => s_cplph_pholif, phosfg => s_cplph_phosfg, pivl => s_cplph_pivl, pivlno => &
         s_cplph_pivlno, &
         & pmxrat => s_cplph_pmxrat, popfp => s_cplph_popfp, pophos => s_cplph_pophos, pqalfg => &
         s_cplph_pqalfg, &
         & prec => s_cplph_prec, precfp => s_cplph_precfp, psdif => s_cplph_psdif, pstfg => &
         s_cplph_pstfg, &
         & pswcnt => s_cplph_pswcnt, punit => s_cplph_punit, puptfg => s_cplph_puptfg, puptfm => &
         s_cplph_puptfm, &
         & puptg => s_cplph_puptg, puptgt => s_cplph_puptgt, puptgx => s_cplph_puptgx, pwatfg => &
         s_cplph_pwatfg, &
         & pwcnt => s_cplph_pwcnt, pwgfg => s_cplph_pwgfg, pyldpm => s_cplph_pyldpm, pyrend => &
         s_cplph_pyrend, &
         & sdpfp => s_cplph_sdpfp, sedfg => s_cplph_sedfg, sedp => s_cplph_sedp, skplp => &
         s_cplph_skplp, &
         & skplpm => s_cplph_skplpm, slme => s_cplph_slme, slsm => s_cplph_slsm, sltfp => &
         s_cplph_sltfp, &
         & sltmp => s_cplph_sltmp, snif => s_cplph_snif, snowfg => s_cplph_snowfg, soild => &
         s_cplph_soild, &
         & soilm => s_cplph_soilm, sosdfp => s_cplph_sosdfp, sosed => s_cplph_sosed, sosedp => &
         s_cplph_sosedp, &
         & sp => s_cplph_sp, spafp => s_cplph_spafp, spaknd => s_cplph_spaknd, spdfc => &
         s_cplph_spdfc, &
         & spfp => s_cplph_spfp, spivl => s_cplph_spivl, spnund => s_cplph_spnund, spopno => &
         s_cplph_spopno, &
         & spout => s_cplph_spout, sppm => s_cplph_sppm, spputg => s_cplph_spputg, sprxf => &
         s_cplph_sprxf, &
         & spuptg => s_cplph_spuptg, spuptm => s_cplph_spuptm, ssp4s => s_cplph_ssp4s, ssp4sx => &
         s_cplph_ssp4sx, &
         & stfg => s_cplph_stfg, surs => s_cplph_surs, timfg => s_cplph_timfg, totp => &
         s_cplph_totp, &
         & totpho => s_cplph_totpho, tp => s_cplph_tp, tpdfc => s_cplph_tpdfc, tpfp => &
         s_cplph_tpfp, &
         & tphfp => s_cplph_tphfp, tpho => s_cplph_tpho, tphofp => s_cplph_tphofp, tracfg => &
         s_cplph_tracfg, &
         & tsp4s => s_cplph_tsp4s, tsp4sx => s_cplph_tsp4sx, ukplp => s_cplph_ukplp, ukplpm => &
         s_cplph_ukplpm, &
         & ulsm => s_cplph_ulsm, ultfp => s_cplph_ultfp, ultmp => s_cplph_ultmp, unit => &
         s_cplph_unit, &
         & up => s_cplph_up, updfc => s_cplph_updfc, upfp => s_cplph_upfp, uppm => s_cplph_uppm, &
         & upputg => s_cplph_upputg, uprxf => s_cplph_uprxf, upuptg => s_cplph_upuptg, upuptm => &
         s_cplph_upuptm, &
         & uunits => s_cplph_uunits, uzs => s_cplph_uzs, vputfg => s_cplph_vputfg, wiltpt => &
         s_cplph_wiltpt, &
         & yr => s_cplph_yr, maxosv, mxcat, mxcusr, &
         & mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & agfg, aggtfg, agws, airtfg, akplp, akplpm, alsm, ap, &
         & apdfc, apfp, appm, apputg, aprxf, apuptg, apuptm, asvec, &
         & bflag, bivl, bivlno, bivlp, bnump, bunit, byrend, civlp, &
         & cnump, crpdat, crpday, crpfrc, datim, day, dayfg, delt, &
         & delt5, delt60, dum1, dum10, dum11, dum12, dum13, dum14, &
         & dum15, dum2, dum3, dum4, dum5, dum6, dum7, dum8, &
         & dum9, dumgen, dumper, dumw, ebyrfg, edayfg, emonfg, epyrfg, &
         & forpfg, frac, fracfp, gppm, hr, hrfg, ip, ipfp, &
         & itmaxp, iunits, ivl, ivl1, kplp, lgtfp, lgtmp, lip4s, &
         & lip4sx, lisdpx, lisedp, lkplp, lkplpm, llsm, lp, lpdfc, &
         & lpfp, lppm, lpputg, lprxf, lpuptg, lpuptm, lsid, lsno, &
         & lzs, messu, min, mon, msgfl, mst, mstfp, mstlfg, &
         & ncrp, nday, ndays, nitrfg, nuptfg, nxtmon, orpmn, orpmnx, &
         & osdpfp, ounits, p4imb, p4imbx, pcfx1, pcfx2, pcfx3, pcfx4, &
         & pcfx5, pcfx6, pcfx7, pdfct, pdfctx, pecnt, perbfg, perpfg, &
         & pestfg, pflag, phacfp, phacnm, phaddr, phaddx, phadep, phadfg, &
         & phadpx, phadwt, phadwx, phaffp, phafxm, phofg, phoif, phoifx, &
         & pholif, phosfg, pivl, pivlno, pmxrat, popfp, pophos, pqalfg, &
         & prec, precfp, psdif, pstfg, pswcnt, punit, puptfg, puptfm, &
         & puptg, puptgt, puptgx, pwatfg, pwcnt, pwgfg, pyldpm, pyrend, &
         & sdpfp, sedfg, sedp, skplp, skplpm, slme, slsm, sltfp, &
         & sltmp, snif, snowfg, soild, soilm, sosdfp, sosed, sosedp, &
         & sp, spafp, spaknd, spdfc, spfp, spivl, spnund, spopno, &
         & spout, sppm, spputg, sprxf, spuptg, spuptm, ssp4s, ssp4sx, &
         & stfg, surs, timfg, totp, totpho, tp, tpdfc, tpfp, &
         & tphfp, tpho, tphofp, tracfg, tsp4s, tsp4sx, ukplp, ukplpm, &
         & ulsm, ultfp, ultmp, unit, up, updfc, upfp, uppm, &
         & upputg, uprxf, upuptg, upuptm, uunits, uzs, vputfg, wiltpt, &
         & yr, maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_cplph

MODULE hspf_scratch_cplph_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CPLPH_STORAGE.INC'
END MODULE hspf_scratch_cplph_storage

MODULE hspf_scratch_cplph
   USE hspf_scratch_cplph_storage, ONLY: &
         agws => s_cplph_agws, akplp => s_cplph_akplp, akplpm => s_cplph_akplpm, alsm => s_cplph_alsm, &
         ap => s_cplph_ap, apdfc => s_cplph_apdfc, apfp => s_cplph_apfp, appm => s_cplph_appm, &
         apputg => s_cplph_apputg, aprxf => s_cplph_aprxf, apuptg => s_cplph_apuptg, apuptm => s_cplph_apuptm, &
         bflag => s_cplph_bflag, bivlp => s_cplph_bivlp, bnump => s_cplph_bnump, civlp => s_cplph_civlp, &
         cnump => s_cplph_cnump, crpdat => s_cplph_crpdat, crpday => s_cplph_crpday, crpfrc => s_cplph_crpfrc, &
         datim => s_cplph_datim, day => s_cplph_day, dayfg => s_cplph_dayfg, delt60 => s_cplph_delt60, &
         forpfg => s_cplph_forpfg, frac => s_cplph_frac, fracfp => s_cplph_fracfp, gppm => s_cplph_gppm, &
         ip => s_cplph_ip, ipfp => s_cplph_ipfp, itmaxp => s_cplph_itmaxp, ivl1 => s_cplph_ivl1, &
         kplp => s_cplph_kplp, lgtfp => s_cplph_lgtfp, lgtmp => s_cplph_lgtmp, lip4s => s_cplph_lip4s, &
         lip4sx => s_cplph_lip4sx, lisdpx => s_cplph_lisdpx, lisedp => s_cplph_lisedp, lkplp => s_cplph_lkplp, &
         lkplpm => s_cplph_lkplpm, llsm => s_cplph_llsm, lp => s_cplph_lp, lpdfc => s_cplph_lpdfc, &
         lpfp => s_cplph_lpfp, lppm => s_cplph_lppm, lpputg => s_cplph_lpputg, lprxf => s_cplph_lprxf, &
         lpuptg => s_cplph_lpuptg, lpuptm => s_cplph_lpuptm, lsno => s_cplph_lsno, lzs => s_cplph_lzs, &
         messu => s_cplph_messu, mon => s_cplph_mon, msgfl => s_cplph_msgfl, mst => s_cplph_mst, &
         mstfp => s_cplph_mstfp, mstlfg => s_cplph_mstlfg, ncrp => s_cplph_ncrp, nday => s_cplph_nday, &
         ndays => s_cplph_ndays, nitrfg => s_cplph_nitrfg, nuptfg => s_cplph_nuptfg, nxtmon => s_cplph_nxtmon, &
         orpmn => s_cplph_orpmn, orpmnx => s_cplph_orpmnx, osdpfp => s_cplph_osdpfp, p4imb => s_cplph_p4imb, &
         p4imbx => s_cplph_p4imbx, pcfx1 => s_cplph_pcfx1, pcfx2 => s_cplph_pcfx2, pcfx3 => s_cplph_pcfx3, &
         pcfx4 => s_cplph_pcfx4, pcfx5 => s_cplph_pcfx5, pcfx6 => s_cplph_pcfx6, pcfx7 => s_cplph_pcfx7, &
         pdfct => s_cplph_pdfct, pdfctx => s_cplph_pdfctx, pecnt => s_cplph_pecnt, pestfg => s_cplph_pestfg, &
         pflag => s_cplph_pflag, phacfp => s_cplph_phacfp, phacnm => s_cplph_phacnm, phaddr => s_cplph_phaddr, &
         phaddx => s_cplph_phaddx, phadep => s_cplph_phadep, phadfg => s_cplph_phadfg, phadpx => s_cplph_phadpx, &
         phadwt => s_cplph_phadwt, phadwx => s_cplph_phadwx, phaffp => s_cplph_phaffp, phafxm => s_cplph_phafxm, &
         phofg => s_cplph_phofg, phoif => s_cplph_phoif, phoifx => s_cplph_phoifx, pholif => s_cplph_pholif, &
         pmxrat => s_cplph_pmxrat, popfp => s_cplph_popfp, pophos => s_cplph_pophos, prec => s_cplph_prec, &
         precfp => s_cplph_precfp, psdif => s_cplph_psdif, pstfg => s_cplph_pstfg, pswcnt => s_cplph_pswcnt, &
         puptfg => s_cplph_puptfg, puptfm => s_cplph_puptfm, puptg => s_cplph_puptg, puptgt => s_cplph_puptgt, &
         puptgx => s_cplph_puptgx, pwcnt => s_cplph_pwcnt, pyldpm => s_cplph_pyldpm, sdpfp => s_cplph_sdpfp, &
         sedfg => s_cplph_sedfg, sedp => s_cplph_sedp, skplp => s_cplph_skplp, skplpm => s_cplph_skplpm, &
         slme => s_cplph_slme, slsm => s_cplph_slsm, sltfp => s_cplph_sltfp, sltmp => s_cplph_sltmp, &
         soild => s_cplph_soild, soilm => s_cplph_soilm, sosdfp => s_cplph_sosdfp, sosed => s_cplph_sosed, &
         sosedp => s_cplph_sosedp, sp => s_cplph_sp, spdfc => s_cplph_spdfc, spfp => s_cplph_spfp, &
         sppm => s_cplph_sppm, spputg => s_cplph_spputg, sprxf => s_cplph_sprxf, spuptg => s_cplph_spuptg, &
         spuptm => s_cplph_spuptm, ssp4s => s_cplph_ssp4s, ssp4sx => s_cplph_ssp4sx, stfg => s_cplph_stfg, &
         surs => s_cplph_surs, totp => s_cplph_totp, totpho => s_cplph_totpho, tp => s_cplph_tp, &
         tpdfc => s_cplph_tpdfc, tpfp => s_cplph_tpfp, tphfp => s_cplph_tphfp, tpho => s_cplph_tpho, &
         tphofp => s_cplph_tphofp, tsp4s => s_cplph_tsp4s, tsp4sx => s_cplph_tsp4sx, ukplp => s_cplph_ukplp, &
         ukplpm => s_cplph_ukplpm, ulsm => s_cplph_ulsm, ultfp => s_cplph_ultfp, ultmp => s_cplph_ultmp, &
         up => s_cplph_up, updfc => s_cplph_updfc, upfp => s_cplph_upfp, uppm => s_cplph_uppm, &
         upputg => s_cplph_upputg, uprxf => s_cplph_uprxf, upuptg => s_cplph_upuptg, upuptm => s_cplph_upuptm, &
         uunits => s_cplph_uunits, uzs => s_cplph_uzs, vputfg => s_cplph_vputfg, wiltpt => s_cplph_wiltpt, &
         yr => s_cplph_yr
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         agws, akplp, akplpm, alsm, ap, apdfc, apfp, appm, apputg, aprxf, apuptg, apuptm, bflag, &
         bivlp, bnump, &
         civlp, cnump, crpdat, crpday, crpfrc, datim, day, dayfg, delt60, forpfg, frac, fracfp, &
         gppm, ip, ipfp, &
         itmaxp, ivl1, kplp, lgtfp, lgtmp, lip4s, lip4sx, lisdpx, lisedp, lkplp, lkplpm, llsm, lp&
         , lpdfc, lpfp, &
         lppm, lpputg, lprxf, lpuptg, lpuptm, lsno, lzs, messu, mon, msgfl, mst, mstfp, mstlfg, &
         ncrp, nday, ndays, &
         nitrfg, nuptfg, nxtmon, orpmn, orpmnx, osdpfp, p4imb, p4imbx, pcfx1, pcfx2, pcfx3, pcfx4&
         , pcfx5, pcfx6, &
         pcfx7, pdfct, pdfctx, pecnt, pestfg, pflag, phacfp, phacnm, phaddr, phaddx, phadep, &
         phadfg, phadpx, phadwt, &
         phadwx, phaffp, phafxm, phofg, phoif, phoifx, pholif, pmxrat, popfp, pophos, prec, &
         precfp, psdif, pstfg, &
         pswcnt, puptfg, puptfm, puptg, puptgt, puptgx, pwcnt, pyldpm, sdpfp, sedfg, sedp, skplp, &
         skplpm, slme, &
         slsm, sltfp, sltmp, soild, soilm, sosdfp, sosed, sosedp, sp, spdfc, spfp, sppm, spputg, &
         sprxf, spuptg, &
         spuptm, ssp4s, ssp4sx, stfg, surs, totp, totpho, tp, tpdfc, tpfp, tphfp, tpho, tphofp, &
         tsp4s, tsp4sx, &
         ukplp, ukplpm, ulsm, ultfp, ultmp, up, updfc, upfp, uppm, upputg, uprxf, upuptg, upuptm, &
         uunits, uzs, &
         vputfg, wiltpt, yr
END MODULE hspf_scratch_cplph

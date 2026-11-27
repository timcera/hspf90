MODULE hspf_scratch_cplsn
   USE hspf_scratch_state, ONLY: &
         & agfg => s_cplsn_agfg, airtfg => s_cplsn_airtfg, airtfp => s_cplsn_airtfp, airtmp => &
         s_cplsn_airtmp, &
         & albedo => s_cplsn_albedo, albfp => s_cplsn_albfp, asvec => s_cplsn_asvec, bflag => &
         s_cplsn_bflag, &
         & bivl => s_cplsn_bivl, bivlno => s_cplsn_bivlno, bunit => s_cplsn_bunit, byrend => &
         s_cplsn_byrend, &
         & ccfact => s_cplsn_ccfact, ccfp => s_cplsn_ccfp, compct => s_cplsn_compct, covind => &
         s_cplsn_covind, &
         & covinx => s_cplsn_covinx, covxfp => s_cplsn_covxfp, datim => s_cplsn_datim, day => &
         s_cplsn_day, &
         & dayfg => s_cplsn_dayfg, delt => s_cplsn_delt, delt5 => s_cplsn_delt5, delt60 => &
         s_cplsn_delt60, &
         & dewtfp => s_cplsn_dewtfp, dewtmp => s_cplsn_dewtmp, dryfg => s_cplsn_dryfg, dtgfp => &
         s_cplsn_dtgfp, &
         & dtmpg => s_cplsn_dtmpg, dull => s_cplsn_dull, dullfp => s_cplsn_dullfp, dum1 => &
         s_cplsn_dum1, &
         & dum2 => s_cplsn_dum2, dum3 => s_cplsn_dum3, dumgen => s_cplsn_dumgen, dumper => &
         s_cplsn_dumper, &
         & dumw => s_cplsn_dumw, ebyrfg => s_cplsn_ebyrfg, edayfg => s_cplsn_edayfg, emonfg => &
         s_cplsn_emonfg, &
         & epyrfg => s_cplsn_epyrfg, gmeltr => s_cplsn_gmeltr, hr => s_cplsn_hr, hr6fg => &
         s_cplsn_hr6fg, &
         & hrfg => s_cplsn_hrfg, icefg => s_cplsn_icefg, iregfg => s_cplsn_iregfg, iunits => &
         s_cplsn_iunits, &
         & ivl => s_cplsn_ivl, ivl1 => s_cplsn_ivl1, kmelt => s_cplsn_kmelt, kmeltm => &
         s_cplsn_kmeltm, &
         & lat => s_cplsn_lat, lsid => s_cplsn_lsid, lsno => s_cplsn_lsno, melev => s_cplsn_melev, &
         & melt => s_cplsn_melt, meltfp => s_cplsn_meltfp, messu => s_cplsn_messu, mgmelt => &
         s_cplsn_mgmelt, &
         & min => s_cplsn_min, mneghs => s_cplsn_mneghs, mon => s_cplsn_mon, mostht => &
         s_cplsn_mostht, &
         & msgfl => s_cplsn_msgfl, mstlfg => s_cplsn_mstlfg, mwater => s_cplsn_mwater, nday => &
         s_cplsn_nday, &
         & ndays => s_cplsn_ndays, neght => s_cplsn_neght, neghts => s_cplsn_neghts, nhtsfp => &
         s_cplsn_nhtsfp, &
         & nitrfg => s_cplsn_nitrfg, nxtmon => s_cplsn_nxtmon, ounits => s_cplsn_ounits, pack => &
         s_cplsn_pack, &
         & packf => s_cplsn_packf, packfp => s_cplsn_packfp, packi => s_cplsn_packi, packw => &
         s_cplsn_packw, &
         & packwc => s_cplsn_packwc, pakdif => s_cplsn_pakdif, pakin => s_cplsn_pakin, paktfp => &
         s_cplsn_paktfp, &
         & paktmp => s_cplsn_paktmp, pdepfp => s_cplsn_pdepfp, pdepth => s_cplsn_pdepth, perbfg => &
         s_cplsn_perbfg, &
         & perpfg => s_cplsn_perpfg, pestfg => s_cplsn_pestfg, pffp => s_cplsn_pffp, pflag => &
         s_cplsn_pflag, &
         & phosfg => s_cplsn_phosfg, pifp => s_cplsn_pifp, pivl => s_cplsn_pivl, pivlno => &
         s_cplsn_pivlno, &
         & pqalfg => s_cplsn_pqalfg, prain => s_cplsn_prain, prec => s_cplsn_prec, precfp => &
         s_cplsn_precfp, &
         & prnfp => s_cplsn_prnfp, pstfg => s_cplsn_pstfg, punit => s_cplsn_punit, pwatfg => &
         s_cplsn_pwatfg, &
         & pwfp => s_cplsn_pwfp, pwgfg => s_cplsn_pwgfg, pyrend => s_cplsn_pyrend, rainf => &
         s_cplsn_rainf, &
         & rainfg => s_cplsn_rainfg, rdcsn => s_cplsn_rdcsn, rdenpf => s_cplsn_rdenpf, rdnsn => &
         s_cplsn_rdnsn, &
         & rdpffp => s_cplsn_rdpffp, rnffp => s_cplsn_rnffp, sedfg => s_cplsn_sedfg, shade => &
         s_cplsn_shade, &
         & skycfp => s_cplsn_skycfp, skyclr => s_cplsn_skyclr, sncf1 => s_cplsn_sncf1, sncf2 => &
         s_cplsn_sncf2, &
         & snecnt => s_cplsn_snecnt, snefp => s_cplsn_snefp, snffp => s_cplsn_snffp, snif => &
         s_cplsn_snif, &
         & snocfp => s_cplsn_snocfp, snocov => s_cplsn_snocov, snoevp => s_cplsn_snoevp, snoffg => &
         s_cplsn_snoffg, &
         & snopfg => s_cplsn_snopfg, snotfp => s_cplsn_snotfp, snotmp => s_cplsn_snotmp, snowcf => &
         s_cplsn_snowcf, &
         & snowe => s_cplsn_snowe, snowep => s_cplsn_snowep, snowf => s_cplsn_snowf, snowfg => &
         s_cplsn_snowfg, &
         & snpm1 => s_cplsn_snpm1, snpm2 => s_cplsn_snpm2, snst1 => s_cplsn_snst1, snst2 => &
         s_cplsn_snst2, &
         & snst3 => s_cplsn_snst3, snst4 => s_cplsn_snst4, snwcnt => s_cplsn_snwcnt, solrad => &
         s_cplsn_solrad, &
         & solrfp => s_cplsn_solrfp, spafp => s_cplsn_spafp, spaknd => s_cplsn_spaknd, spivl => &
         s_cplsn_spivl, &
         & spnund => s_cplsn_spnund, spopno => s_cplsn_spopno, spout => s_cplsn_spout, stfg => &
         s_cplsn_stfg, &
         & svp => s_cplsn_svp, tbase => s_cplsn_tbase, timfg => s_cplsn_timfg, tracfg => &
         s_cplsn_tracfg, &
         & tsnow => s_cplsn_tsnow, unit => s_cplsn_unit, uunits => s_cplsn_uunits, vap => &
         s_cplsn_vap, &
         & vkmfg => s_cplsn_vkmfg, winmfp => s_cplsn_winmfp, winmov => s_cplsn_winmov, wyfp => &
         s_cplsn_wyfp, &
         & wyield => s_cplsn_wyield, xlnmfp => s_cplsn_xlnmfp, xlnmlt => s_cplsn_xlnmlt, yr => &
         s_cplsn_yr, &
         & maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & agfg, airtfg, airtfp, airtmp, albedo, albfp, asvec, bflag, &
         & bivl, bivlno, bunit, byrend, ccfact, ccfp, compct, covind, &
         & covinx, covxfp, datim, day, dayfg, delt, delt5, delt60, &
         & dewtfp, dewtmp, dryfg, dtgfp, dtmpg, dull, dullfp, dum1, &
         & dum2, dum3, dumgen, dumper, dumw, ebyrfg, edayfg, emonfg, &
         & epyrfg, gmeltr, hr, hr6fg, hrfg, icefg, iregfg, iunits, &
         & ivl, ivl1, kmelt, kmeltm, lat, lsid, lsno, melev, &
         & melt, meltfp, messu, mgmelt, min, mneghs, mon, mostht, &
         & msgfl, mstlfg, mwater, nday, ndays, neght, neghts, nhtsfp, &
         & nitrfg, nxtmon, ounits, pack, packf, packfp, packi, packw, &
         & packwc, pakdif, pakin, paktfp, paktmp, pdepfp, pdepth, perbfg, &
         & perpfg, pestfg, pffp, pflag, phosfg, pifp, pivl, pivlno, &
         & pqalfg, prain, prec, precfp, prnfp, pstfg, punit, pwatfg, &
         & pwfp, pwgfg, pyrend, rainf, rainfg, rdcsn, rdenpf, rdnsn, &
         & rdpffp, rnffp, sedfg, shade, skycfp, skyclr, sncf1, sncf2, &
         & snecnt, snefp, snffp, snif, snocfp, snocov, snoevp, snoffg, &
         & snopfg, snotfp, snotmp, snowcf, snowe, snowep, snowf, snowfg, &
         & snpm1, snpm2, snst1, snst2, snst3, snst4, snwcnt, solrad, &
         & solrfp, spafp, spaknd, spivl, spnund, spopno, spout, stfg, &
         & svp, tbase, timfg, tracfg, tsnow, unit, uunits, vap, &
         & vkmfg, winmfp, winmov, wyfp, wyield, xlnmfp, xlnmlt, yr, &
         & maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_cplsn

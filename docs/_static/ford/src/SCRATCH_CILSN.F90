MODULE hspf_scratch_cilsn_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CILSN_STORAGE.INC'
END MODULE hspf_scratch_cilsn_storage

MODULE hspf_scratch_cilsn

   USE hspf_scratch_cilsn_storage, ONLY: &
         airtfg => s_cilsn_airtfg, airtfp => s_cilsn_airtfp, airtmp => s_cilsn_airtmp, albedo => &
         s_cilsn_albedo, &
         albfp => s_cilsn_albfp, asvec => s_cilsn_asvec, bflag => s_cilsn_bflag, bivl => &
         s_cilsn_bivl, &
         bivlno => s_cilsn_bivlno, bunit => s_cilsn_bunit, byrend => s_cilsn_byrend, ccfact => &
         s_cilsn_ccfact, &
         ccfp => s_cilsn_ccfp, compct => s_cilsn_compct, covind => s_cilsn_covind, covinx => &
         s_cilsn_covinx, &
         covxfp => s_cilsn_covxfp, datim => s_cilsn_datim, day => s_cilsn_day, dayfg => &
         s_cilsn_dayfg, &
         delt => s_cilsn_delt, delt60 => s_cilsn_delt60, dewtfp => s_cilsn_dewtfp, dewtmp => &
         s_cilsn_dewtmp, &
         dryfg => s_cilsn_dryfg, dtgfp => s_cilsn_dtgfp, dtmpg => s_cilsn_dtmpg, dull => &
         s_cilsn_dull, &
         dullfp => s_cilsn_dullfp, dum1 => s_cilsn_dum1, dum2 => s_cilsn_dum2, dum3 => &
         s_cilsn_dum3, &
         dumgen => s_cilsn_dumgen, dumimp => s_cilsn_dumimp, dumw => s_cilsn_dumw, dumx => &
         s_cilsn_dumx, &
         dumy => s_cilsn_dumy, dumz => s_cilsn_dumz, ebyrfg => s_cilsn_ebyrfg, edayfg => &
         s_cilsn_edayfg, &
         emonfg => s_cilsn_emonfg, epyrfg => s_cilsn_epyrfg, gmeltr => s_cilsn_gmeltr, hr => &
         s_cilsn_hr, &
         hr6fg => s_cilsn_hr6fg, hrfg => s_cilsn_hrfg, icefg => s_cilsn_icefg, impbfg => &
         s_cilsn_impbfg, &
         imppfg => s_cilsn_imppfg, iqalfg => s_cilsn_iqalfg, iregfg => s_cilsn_iregfg, iunits => &
         s_cilsn_iunits, &
         ivl => s_cilsn_ivl, ivl1 => s_cilsn_ivl1, iwatfg => s_cilsn_iwatfg, iwgfg => &
         s_cilsn_iwgfg, &
         kmelt => s_cilsn_kmelt, kmeltm => s_cilsn_kmeltm, lat => s_cilsn_lat, lsid => &
         s_cilsn_lsid, &
         lsno => s_cilsn_lsno, melev => s_cilsn_melev, melt => s_cilsn_melt, meltfp => &
         s_cilsn_meltfp, &
         messu => s_cilsn_messu, mgmelt => s_cilsn_mgmelt, min => s_cilsn_min, mneghs => &
         s_cilsn_mneghs, &
         mon => s_cilsn_mon, mostht => s_cilsn_mostht, msgfl => s_cilsn_msgfl, mwater => &
         s_cilsn_mwater, &
         nday => s_cilsn_nday, ndays => s_cilsn_ndays, neght => s_cilsn_neght, neghts => &
         s_cilsn_neghts, &
         nhtsfp => s_cilsn_nhtsfp, nxtmon => s_cilsn_nxtmon, ounits => s_cilsn_ounits, pack => &
         s_cilsn_pack, &
         packf => s_cilsn_packf, packfp => s_cilsn_packfp, packi => s_cilsn_packi, packw => &
         s_cilsn_packw, &
         packwc => s_cilsn_packwc, pakdif => s_cilsn_pakdif, pakin => s_cilsn_pakin, paktfp => &
         s_cilsn_paktfp, &
         paktmp => s_cilsn_paktmp, pdepfp => s_cilsn_pdepfp, pdepth => s_cilsn_pdepth, pffp => &
         s_cilsn_pffp, &
         pflag => s_cilsn_pflag, pifp => s_cilsn_pifp, pivl => s_cilsn_pivl, pivlno => &
         s_cilsn_pivlno, &
         prain => s_cilsn_prain, prec => s_cilsn_prec, precfp => s_cilsn_precfp, prnfp => &
         s_cilsn_prnfp, &
         punit => s_cilsn_punit, pwfp => s_cilsn_pwfp, pyrend => s_cilsn_pyrend, rainf => &
         s_cilsn_rainf, &
         rainfg => s_cilsn_rainfg, rdcsn => s_cilsn_rdcsn, rdenpf => s_cilsn_rdenpf, rdnsn => &
         s_cilsn_rdnsn, &
         rdpffp => s_cilsn_rdpffp, rnffp => s_cilsn_rnffp, shade => s_cilsn_shade, skycfp => &
         s_cilsn_skycfp, &
         skyclr => s_cilsn_skyclr, sldfg => s_cilsn_sldfg, sncf1 => s_cilsn_sncf1, sncf2 => &
         s_cilsn_sncf2, &
         snecnt => s_cilsn_snecnt, snefp => s_cilsn_snefp, snffp => s_cilsn_snffp, snif => &
         s_cilsn_snif, &
         snocfp => s_cilsn_snocfp, snocov => s_cilsn_snocov, snoevp => s_cilsn_snoevp, snoffg => &
         s_cilsn_snoffg, &
         snopfg => s_cilsn_snopfg, snotfp => s_cilsn_snotfp, snotmp => s_cilsn_snotmp, snowcf => &
         s_cilsn_snowcf, &
         snowe => s_cilsn_snowe, snowep => s_cilsn_snowep, snowf => s_cilsn_snowf, snowfg => &
         s_cilsn_snowfg, &
         snpm1 => s_cilsn_snpm1, snpm2 => s_cilsn_snpm2, snst1 => s_cilsn_snst1, snst2 => &
         s_cilsn_snst2, &
         snst3 => s_cilsn_snst3, snst4 => s_cilsn_snst4, snwcnt => s_cilsn_snwcnt, solrad => &
         s_cilsn_solrad, &
         solrfp => s_cilsn_solrfp, spafp => s_cilsn_spafp, spaknd => s_cilsn_spaknd, spivl => &
         s_cilsn_spivl, &
         spnund => s_cilsn_spnund, spopno => s_cilsn_spopno, spout => s_cilsn_spout, stfg => &
         s_cilsn_stfg, &
         svp => s_cilsn_svp, tbase => s_cilsn_tbase, timfg => s_cilsn_timfg, tsnow => &
         s_cilsn_tsnow, &
         unit => s_cilsn_unit, uunits => s_cilsn_uunits, vap => s_cilsn_vap, vkmfg => &
         s_cilsn_vkmfg, &
         winmfp => s_cilsn_winmfp, winmov => s_cilsn_winmov, wyfp => s_cilsn_wyfp, wyield => &
         s_cilsn_wyield, &
         xlnmfp => s_cilsn_xlnmfp, xlnmlt => s_cilsn_xlnmlt, yr => s_cilsn_yr

   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE

   PUBLIC :: airtfg, airtfp, airtmp, albedo, albfp, asvec, bflag, bivl, bivlno, bunit, byrend, &
         ccfact, ccfp, &
         compct, covind, covinx, covxfp, datim, day, dayfg, delt, delt60, dewtfp, dewtmp, dryfg, &
         dtgfp, dtmpg, dull, &
         dullfp, dum1, dum2, dum3, dumgen, dumimp, dumw, dumx, dumy, dumz, ebyrfg, edayfg, emonfg&
         , epyrfg, gmeltr, &
         hr, hr6fg, hrfg, icefg, impbfg, imppfg, iqalfg, iregfg, iunits, ivl, ivl1, iwatfg, iwgfg&
         , kmelt, kmeltm, &
         lat, lsid, lsno, melev, melt, meltfp, messu, mgmelt, min, mneghs, mon, mostht, msgfl, &
         mwater, nday, ndays, &
         neght, neghts, nhtsfp, nxtmon, ounits, pack, packf, packfp, packi, packw, packwc, pakdif&
         , pakin, paktfp, &
         paktmp, pdepfp, pdepth, pffp, pflag, pifp, pivl, pivlno, prain, prec, precfp, prnfp, &
         punit, pwfp, pyrend, &
         rainf, rainfg, rdcsn, rdenpf, rdnsn, rdpffp, rnffp, shade, skycfp, skyclr, sldfg, sncf1,&
         sncf2, snecnt, &
         snefp, snffp, snif, snocfp, snocov, snoevp, snoffg, snopfg, snotfp, snotmp, snowcf, &
         snowe, snowep, snowf, &
         snowfg, snpm1, snpm2, snst1, snst2, snst3, snst4, snwcnt, solrad, solrfp, spafp, spaknd,&
         spivl, spnund, &
         spopno, spout, stfg, svp, tbase, timfg, tsnow, unit, uunits, vap, vkmfg, winmfp, winmov,&
         wyfp, wyield, &
         xlnmfp, xlnmlt, yr

END MODULE hspf_scratch_cilsn

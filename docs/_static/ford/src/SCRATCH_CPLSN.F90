MODULE hspf_scratch_cplsn_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CPLSN_STORAGE.INC'
END MODULE hspf_scratch_cplsn_storage

MODULE hspf_scratch_cplsn
   USE hspf_scratch_cplsn_storage, ONLY: &
         airtfg => s_cplsn_airtfg, airtfp => s_cplsn_airtfp, airtmp => s_cplsn_airtmp, albedo => s_cplsn_albedo, &
         albfp => s_cplsn_albfp, bflag => s_cplsn_bflag, ccfact => s_cplsn_ccfact, ccfp => s_cplsn_ccfp, &
         compct => s_cplsn_compct, covind => s_cplsn_covind, covinx => s_cplsn_covinx, covxfp => s_cplsn_covxfp, &
         datim => s_cplsn_datim, day => s_cplsn_day, dayfg => s_cplsn_dayfg, delt => s_cplsn_delt, &
         delt60 => s_cplsn_delt60, dewtfp => s_cplsn_dewtfp, dewtmp => s_cplsn_dewtmp, dryfg => s_cplsn_dryfg, &
         dtgfp => s_cplsn_dtgfp, dtmpg => s_cplsn_dtmpg, dull => s_cplsn_dull, dullfp => s_cplsn_dullfp, &
         gmeltr => s_cplsn_gmeltr, hr => s_cplsn_hr, hr6fg => s_cplsn_hr6fg, hrfg => s_cplsn_hrfg, &
         icefg => s_cplsn_icefg, iregfg => s_cplsn_iregfg, ivl1 => s_cplsn_ivl1, kmelt => s_cplsn_kmelt, &
         kmeltm => s_cplsn_kmeltm, lat => s_cplsn_lat, lsno => s_cplsn_lsno, melev => s_cplsn_melev, &
         melt => s_cplsn_melt, meltfp => s_cplsn_meltfp, messu => s_cplsn_messu, mgmelt => s_cplsn_mgmelt, &
         mneghs => s_cplsn_mneghs, mon => s_cplsn_mon, mostht => s_cplsn_mostht, msgfl => s_cplsn_msgfl, &
         mwater => s_cplsn_mwater, ndays => s_cplsn_ndays, neght => s_cplsn_neght, neghts => s_cplsn_neghts, &
         nhtsfp => s_cplsn_nhtsfp, nxtmon => s_cplsn_nxtmon, pack => s_cplsn_pack, packf => s_cplsn_packf, &
         packfp => s_cplsn_packfp, packi => s_cplsn_packi, packw => s_cplsn_packw, packwc => s_cplsn_packwc, &
         pakdif => s_cplsn_pakdif, pakin => s_cplsn_pakin, paktfp => s_cplsn_paktfp, paktmp => s_cplsn_paktmp, &
         pdepfp => s_cplsn_pdepfp, pdepth => s_cplsn_pdepth, pffp => s_cplsn_pffp, pflag => s_cplsn_pflag, &
         pifp => s_cplsn_pifp, prain => s_cplsn_prain, prec => s_cplsn_prec, precfp => s_cplsn_precfp, &
         prnfp => s_cplsn_prnfp, pwfp => s_cplsn_pwfp, rainf => s_cplsn_rainf, rainfg => s_cplsn_rainfg, &
         rdcsn => s_cplsn_rdcsn, rdenpf => s_cplsn_rdenpf, rdnsn => s_cplsn_rdnsn, rdpffp => s_cplsn_rdpffp, &
         rnffp => s_cplsn_rnffp, shade => s_cplsn_shade, skycfp => s_cplsn_skycfp, skyclr => s_cplsn_skyclr, &
         sncf1 => s_cplsn_sncf1, sncf2 => s_cplsn_sncf2, snecnt => s_cplsn_snecnt, snefp => s_cplsn_snefp, &
         snffp => s_cplsn_snffp, snif => s_cplsn_snif, snocfp => s_cplsn_snocfp, snocov => s_cplsn_snocov, &
         snoevp => s_cplsn_snoevp, snoffg => s_cplsn_snoffg, snopfg => s_cplsn_snopfg, snotfp => s_cplsn_snotfp, &
         snotmp => s_cplsn_snotmp, snowcf => s_cplsn_snowcf, snowe => s_cplsn_snowe, snowep => s_cplsn_snowep, &
         snowf => s_cplsn_snowf, snpm1 => s_cplsn_snpm1, snpm2 => s_cplsn_snpm2, snst1 => s_cplsn_snst1, &
         snst2 => s_cplsn_snst2, snst3 => s_cplsn_snst3, snst4 => s_cplsn_snst4, snwcnt => s_cplsn_snwcnt, &
         solrad => s_cplsn_solrad, solrfp => s_cplsn_solrfp, svp => s_cplsn_svp, tbase => s_cplsn_tbase, &
         tsnow => s_cplsn_tsnow, uunits => s_cplsn_uunits, vap => s_cplsn_vap, vkmfg => s_cplsn_vkmfg, &
         winmfp => s_cplsn_winmfp, winmov => s_cplsn_winmov, wyfp => s_cplsn_wyfp, wyield => s_cplsn_wyield, &
         xlnmfp => s_cplsn_xlnmfp, xlnmlt => s_cplsn_xlnmlt
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         airtfg, airtfp, airtmp, albedo, albfp, bflag, ccfact, ccfp, compct, covind, covinx, &
         covxfp, datim, day, &
         dayfg, delt, delt60, dewtfp, dewtmp, dryfg, dtgfp, dtmpg, dull, dullfp, gmeltr, hr, &
         hr6fg, hrfg, icefg, &
         iregfg, ivl1, kmelt, kmeltm, lat, lsno, melev, melt, meltfp, messu, mgmelt, mneghs, mon, &
         mostht, msgfl, &
         mwater, ndays, neght, neghts, nhtsfp, nxtmon, pack, packf, packfp, packi, packw, packwc, &
         pakdif, pakin, &
         paktfp, paktmp, pdepfp, pdepth, pffp, pflag, pifp, prain, prec, precfp, prnfp, pwfp, &
         rainf, rainfg, rdcsn, &
         rdenpf, rdnsn, rdpffp, rnffp, shade, skycfp, skyclr, sncf1, sncf2, snecnt, snefp, snffp, &
         snif, snocfp, &
         snocov, snoevp, snoffg, snopfg, snotfp, snotmp, snowcf, snowe, snowep, snowf, snpm1, &
         snpm2, snst1, snst2, &
         snst3, snst4, snwcnt, solrad, solrfp, svp, tbase, tsnow, uunits, vap, vkmfg, winmfp, &
         winmov, wyfp, wyield, &
         xlnmfp, xlnmlt
END MODULE hspf_scratch_cplsn

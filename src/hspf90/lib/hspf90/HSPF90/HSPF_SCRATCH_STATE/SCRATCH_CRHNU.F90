MODULE hspf_scratch_crhnu_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CRHNU_STORAGE.INC'
END MODULE hspf_scratch_crhnu_storage

MODULE hspf_scratch_crhnu
   USE hspf_scratch_crhnu_storage, ONLY: &
         adnh4 => s_crhnu_adnh4, adnhfg => s_crhnu_adnhfg, adnhpm => s_crhnu_adnhpm, adpo4 => s_crhnu_adpo4, &
         adpofg => s_crhnu_adpofg, adpopm => s_crhnu_adpopm, amvfg => s_crhnu_amvfg, anaer => s_crhnu_anaer, &
         avdepe => s_crhnu_avdepe, bendox => s_crhnu_bendox, benrfg => s_crhnu_benrfg, bflag => s_crhnu_bflag, &
         bnh4 => s_crhnu_bnh4, bnrbod => s_crhnu_bnrbod, bnrpo4 => s_crhnu_bnrpo4, bnrtam => s_crhnu_bnrtam, &
         boddox => s_crhnu_boddox, bodno3 => s_crhnu_bodno3, bodox => s_crhnu_bodox, bodpo4 => s_crhnu_bodpo4, &
         bodtam => s_crhnu_bodtam, bpcntc => s_crhnu_bpcntc, bpo4 => s_crhnu_bpo4, brpo4 => s_crhnu_brpo4, &
         brtam => s_crhnu_brtam, cvbn => s_crhnu_cvbn, cvbo => s_crhnu_cvbo, cvbp => s_crhnu_cvbp, &
         cvbpc => s_crhnu_cvbpc, cvbpn => s_crhnu_cvbpn, cvoc => s_crhnu_cvoc, cvon => s_crhnu_cvon, &
         cvop => s_crhnu_cvop, datim => s_crhnu_datim, day => s_crhnu_day, dayfg => s_crhnu_dayfg, &
         decbod => s_crhnu_decbod, decco2 => s_crhnu_decco2, delt60 => s_crhnu_delt60, delts => s_crhnu_delts, &
         denbod => s_crhnu_denbod, denfg => s_crhnu_denfg, denno3 => s_crhnu_denno3, denoxt => s_crhnu_denoxt, &
         depcor => s_crhnu_depcor, depscr => s_crhnu_depscr, dnus2x => s_crhnu_dnus2x, dnust => s_crhnu_dnust, &
         dnust2 => s_crhnu_dnust2, dnustx => s_crhnu_dnustx, dox => s_crhnu_dox, dsnh4 => s_crhnu_dsnh4, &
         dspo4 => s_crhnu_dspo4, eovol => s_crhnu_eovol, erovol => s_crhnu_erovol, expnvg => s_crhnu_expnvg, &
         expnvl => s_crhnu_expnvl, hydrfg => s_crhnu_hydrfg, ino2 => s_crhnu_ino2, ino2fp => s_crhnu_ino2fp, &
         ino3 => s_crhnu_ino3, ino3fp => s_crhnu_ino3fp, ipo4 => s_crhnu_ipo4, ipo4fp => s_crhnu_ipo4fp, &
         isnh4 => s_crhnu_isnh4, isnhfp => s_crhnu_isnhfp, ispo4 => s_crhnu_ispo4, ispofp => s_crhnu_ispofp, &
         itam => s_crhnu_itam, itamfp => s_crhnu_itamfp, ivl1 => s_crhnu_ivl1, kno220 => s_crhnu_kno220, &
         kno320 => s_crhnu_kno320, korea => s_crhnu_korea, ktam20 => s_crhnu_ktam20, messu => s_crhnu_messu, &
         mon => s_crhnu_mon, msgfl => s_crhnu_msgfl, ndays => s_crhnu_ndays, nexits => s_crhnu_nexits, &
         nh3 => s_crhnu_nh3, nh4 => s_crhnu_nh4, nitdox => s_crhnu_nitdox, nitno2 => s_crhnu_nitno2, &
         nitno3 => s_crhnu_nitno3, nittam => s_crhnu_nittam, no2 => s_crhnu_no2, no2fg => s_crhnu_no2fg, &
         no3 => s_crhnu_no3, nuacfp => s_crhnu_nuacfp, nuacnm => s_crhnu_nuacnm, nuaddr => s_crhnu_nuaddr, &
         nuaddx => s_crhnu_nuaddx, nuadep => s_crhnu_nuadep, nuadfg => s_crhnu_nuadfg, nuadpm => s_crhnu_nuadpm, &
         nuadpx => s_crhnu_nuadpx, nuadwt => s_crhnu_nuadwt, nuadwx => s_crhnu_nuadwx, nuaffp => s_crhnu_nuaffp, &
         nuafxm => s_crhnu_nuafxm, nuc10x => s_crhnu_nuc10x, nucf1 => s_crhnu_nucf1, nucf10 => s_crhnu_nucf10, &
         nucf11 => s_crhnu_nucf11, nucf12 => s_crhnu_nucf12, nucf1x => s_crhnu_nucf1x, nucf2 => s_crhnu_nucf2, &
         nucf2x => s_crhnu_nucf2x, nucf3 => s_crhnu_nucf3, nucf3x => s_crhnu_nucf3x, nucf4 => s_crhnu_nucf4, &
         nucf4x => s_crhnu_nucf4x, nucf5 => s_crhnu_nucf5, nucf5x => s_crhnu_nucf5x, nucf6 => s_crhnu_nucf6, &
         nucf6x => s_crhnu_nucf6x, nucf7 => s_crhnu_nucf7, nucf7x => s_crhnu_nucf7x, nucf8 => s_crhnu_nucf8, &
         nucf8x => s_crhnu_nucf8x, nucf9 => s_crhnu_nucf9, nucf9x => s_crhnu_nucf9x, nuecnt => s_crhnu_nuecnt, &
         nuif1 => s_crhnu_nuif1, nuif2 => s_crhnu_nuif2, nupm1 => s_crhnu_nupm1, nupm2 => s_crhnu_nupm2, &
         nupm3 => s_crhnu_nupm3, nupm4 => s_crhnu_nupm4, nupm5 => s_crhnu_nupm5, nust => s_crhnu_nust, &
         nustx => s_crhnu_nustx, nutfg => s_crhnu_nutfg, nuwcnt => s_crhnu_nuwcnt, nxtmon => s_crhnu_nxtmon, &
         ono2 => s_crhnu_ono2, ono3 => s_crhnu_ono3, opo4 => s_crhnu_opo4, osed => s_crhnu_osed, &
         osnh4 => s_crhnu_osnh4, ospo4 => s_crhnu_ospo4, otam => s_crhnu_otam, pflag => s_crhnu_pflag, &
         ph => s_crhnu_ph, phfg => s_crhnu_phfg, phflag => s_crhnu_phflag, phval => s_crhnu_phval, &
         phvalm => s_crhnu_phvalm, phvfp => s_crhnu_phvfp, plkfg => s_crhnu_plkfg, po4 => s_crhnu_po4, &
         po4fg => s_crhnu_po4fg, prec => s_crhnu_prec, precfp => s_crhnu_precfp, rcdnux => s_crhnu_rcdnux, &
         rchno => s_crhnu_rchno, rcsnux => s_crhnu_rcsnux, readox => s_crhnu_readox, rono2 => s_crhnu_rono2, &
         rono3 => s_crhnu_rono3, ropo4 => s_crhnu_ropo4, rosed => s_crhnu_rosed, rosnh4 => s_crhnu_rosnh4, &
         rospo4 => s_crhnu_rospo4, rotam => s_crhnu_rotam, rsed => s_crhnu_rsed, rsnh4 => s_crhnu_rsnh4, &
         rsnh4x => s_crhnu_rsnh4x, rspo4 => s_crhnu_rspo4, rspo4x => s_crhnu_rspo4x, safp => s_crhnu_safp, &
         sarea => s_crhnu_sarea, scrfac => s_crhnu_scrfac, sedfg => s_crhnu_sedfg, snh4 => s_crhnu_snh4, &
         snh4x => s_crhnu_snh4x, snkbod => s_crhnu_snkbod, sovol => s_crhnu_sovol, spo4 => s_crhnu_spo4, &
         spo4x => s_crhnu_spo4x, srovol => s_crhnu_srovol, stcor => s_crhnu_stcor, tam => s_crhnu_tam, &
         tamfg => s_crhnu_tamfg, tcden => s_crhnu_tcden, tcnit => s_crhnu_tcnit, tnuc1x => s_crhnu_tnuc1x, &
         tnuc2x => s_crhnu_tnuc2x, tnucf1 => s_crhnu_tnucf1, tnucf2 => s_crhnu_tnucf2, tnuif => s_crhnu_tnuif, &
         tnuifx => s_crhnu_tnuifx, totbod => s_crhnu_totbod, totdox => s_crhnu_totdox, totno3 => s_crhnu_totno3, &
         totpo4 => s_crhnu_totpo4, tottam => s_crhnu_tottam, tw => s_crhnu_tw, uunits => s_crhnu_uunits, &
         vol => s_crhnu_vol, volnh3 => s_crhnu_volnh3, vols => s_crhnu_vols, wdfp => s_crhnu_wdfp, &
         wind => s_crhnu_wind
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         adnh4, adnhfg, adnhpm, adpo4, adpofg, adpopm, amvfg, anaer, avdepe, bendox, benrfg, &
         bflag, bnh4, bnrbod, &
         bnrpo4, bnrtam, boddox, bodno3, bodox, bodpo4, bodtam, bpcntc, bpo4, brpo4, brtam, cvbn, &
         cvbo, cvbp, cvbpc, &
         cvbpn, cvoc, cvon, cvop, datim, day, dayfg, decbod, decco2, delt60, delts, denbod, denfg&
         , denno3, denoxt, &
         depcor, depscr, dnus2x, dnust, dnust2, dnustx, dox, dsnh4, dspo4, eovol, erovol, expnvg, &
         expnvl, hydrfg, &
         ino2, ino2fp, ino3, ino3fp, ipo4, ipo4fp, isnh4, isnhfp, ispo4, ispofp, itam, itamfp, &
         ivl1, kno220, kno320, &
         korea, ktam20, messu, mon, msgfl, ndays, nexits, nh3, nh4, nitdox, nitno2, nitno3, &
         nittam, no2, no2fg, no3, &
         nuacfp, nuacnm, nuaddr, nuaddx, nuadep, nuadfg, nuadpm, nuadpx, nuadwt, nuadwx, nuaffp, &
         nuafxm, nuc10x, &
         nucf1, nucf10, nucf11, nucf12, nucf1x, nucf2, nucf2x, nucf3, nucf3x, nucf4, nucf4x, &
         nucf5, nucf5x, nucf6, &
         nucf6x, nucf7, nucf7x, nucf8, nucf8x, nucf9, nucf9x, nuecnt, nuif1, nuif2, nupm1, nupm2, &
         nupm3, nupm4, &
         nupm5, nust, nustx, nutfg, nuwcnt, nxtmon, ono2, ono3, opo4, osed, osnh4, ospo4, otam, &
         pflag, ph, phfg, &
         phflag, phval, phvalm, phvfp, plkfg, po4, po4fg, prec, precfp, rcdnux, rchno, rcsnux, &
         readox, rono2, rono3, &
         ropo4, rosed, rosnh4, rospo4, rotam, rsed, rsnh4, rsnh4x, rspo4, rspo4x, safp, sarea, &
         scrfac, sedfg, snh4, &
         snh4x, snkbod, sovol, spo4, spo4x, srovol, stcor, tam, tamfg, tcden, tcnit, tnuc1x, &
         tnuc2x, tnucf1, tnucf2, &
         tnuif, tnuifx, totbod, totdox, totno3, totpo4, tottam, tw, uunits, vol, volnh3, vols, &
         wdfp, wind
END MODULE hspf_scratch_crhnu

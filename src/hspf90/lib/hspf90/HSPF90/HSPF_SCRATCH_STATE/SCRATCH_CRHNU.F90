MODULE hspf_scratch_crhnu
   USE hspf_scratch_state, ONLY: &
         & acidfg => s_crhnu_acidfg, adfg => s_crhnu_adfg, adnh4 => s_crhnu_adnh4, adnhfg => s_crhnu_adnhfg, &
         & adnhpm => s_crhnu_adnhpm, adpo4 => s_crhnu_adpo4, adpofg => s_crhnu_adpofg, adpopm => &
         s_crhnu_adpopm, &
         & amvfg => s_crhnu_amvfg, anaer => s_crhnu_anaer, asvec => s_crhnu_asvec, avdepe => s_crhnu_avdepe, &
         & balbod => s_crhnu_balbod, baldox => s_crhnu_baldox, balno3 => s_crhnu_balno3, balpo4 => &
         s_crhnu_balpo4, &
         & baltam => s_crhnu_baltam, bendox => s_crhnu_bendox, benrfg => s_crhnu_benrfg, bflag => &
         s_crhnu_bflag, &
         & bivl => s_crhnu_bivl, bivlno => s_crhnu_bivlno, bnh4 => s_crhnu_bnh4, bnrbod => s_crhnu_bnrbod, &
         & bnrpo4 => s_crhnu_bnrpo4, bnrtam => s_crhnu_bnrtam, bod => s_crhnu_bod, boddox => s_crhnu_boddox, &
         & bodno3 => s_crhnu_bodno3, bodox => s_crhnu_bodox, bodpo4 => s_crhnu_bodpo4, bodtam => &
         s_crhnu_bodtam, &
         & bpcntc => s_crhnu_bpcntc, bpo4 => s_crhnu_bpo4, brpo4 => s_crhnu_brpo4, brtam => s_crhnu_brtam, &
         & bunit => s_crhnu_bunit, byrend => s_crhnu_byrend, consfg => s_crhnu_consfg, cvbn => s_crhnu_cvbn, &
         & cvbo => s_crhnu_cvbo, cvbp => s_crhnu_cvbp, cvbpc => s_crhnu_cvbpc, cvbpn => s_crhnu_cvbpn, &
         & cvoc => s_crhnu_cvoc, cvon => s_crhnu_cvon, cvop => s_crhnu_cvop, datim => s_crhnu_datim, &
         & day => s_crhnu_day, dayfg => s_crhnu_dayfg, decbod => s_crhnu_decbod, decco2 => s_crhnu_decco2, &
         & delt => s_crhnu_delt, delt60 => s_crhnu_delt60, delts => s_crhnu_delts, denbod => s_crhnu_denbod, &
         & denfg => s_crhnu_denfg, denno3 => s_crhnu_denno3, denoxt => s_crhnu_denoxt, depcor => &
         s_crhnu_depcor, &
         & depscr => s_crhnu_depscr, dnus2x => s_crhnu_dnus2x, dnust => s_crhnu_dnust, dnust2 => &
         s_crhnu_dnust2, &
         & dnustx => s_crhnu_dnustx, dox => s_crhnu_dox, dsnh4 => s_crhnu_dsnh4, dspo4 => s_crhnu_dspo4, &
         & dum1 => s_crhnu_dum1, dum10 => s_crhnu_dum10, dum11 => s_crhnu_dum11, dum12 => s_crhnu_dum12, &
         & dum13 => s_crhnu_dum13, dum14 => s_crhnu_dum14, dum15 => s_crhnu_dum15, dum16 => s_crhnu_dum16, &
         & dum17 => s_crhnu_dum17, dum18 => s_crhnu_dum18, dum19 => s_crhnu_dum19, dum2 => s_crhnu_dum2, &
         & dum20 => s_crhnu_dum20, dum21 => s_crhnu_dum21, dum22 => s_crhnu_dum22, dum23 => s_crhnu_dum23, &
         & dum24 => s_crhnu_dum24, dum25 => s_crhnu_dum25, dum26 => s_crhnu_dum26, dum27 => s_crhnu_dum27, &
         & dum3 => s_crhnu_dum3, dum4 => s_crhnu_dum4, dum5 => s_crhnu_dum5, dum6 => s_crhnu_dum6, &
         & dum7 => s_crhnu_dum7, dum8 => s_crhnu_dum8, dum9 => s_crhnu_dum9, dumgen => s_crhnu_dumgen, &
         & dumrch => s_crhnu_dumrch, dumy => s_crhnu_dumy, dumz => s_crhnu_dumz, ebyrfg => s_crhnu_ebyrfg, &
         & edayfg => s_crhnu_edayfg, emonfg => s_crhnu_emonfg, eovol => s_crhnu_eovol, epyrfg => &
         s_crhnu_epyrfg, &
         & erovol => s_crhnu_erovol, expnvg => s_crhnu_expnvg, expnvl => s_crhnu_expnvl, gqfg => &
         s_crhnu_gqfg, &
         & hr => s_crhnu_hr, hrfg => s_crhnu_hrfg, htfg => s_crhnu_htfg, hydrfg => s_crhnu_hydrfg, &
         & ino2 => s_crhnu_ino2, ino2fp => s_crhnu_ino2fp, ino3 => s_crhnu_ino3, ino3fp => s_crhnu_ino3fp, &
         & ipo4 => s_crhnu_ipo4, ipo4fp => s_crhnu_ipo4fp, isnh4 => s_crhnu_isnh4, isnhfp => s_crhnu_isnhfp, &
         & ispo4 => s_crhnu_ispo4, ispofp => s_crhnu_ispofp, itam => s_crhnu_itam, itamfp => s_crhnu_itamfp, &
         & iunits => s_crhnu_iunits, ivl => s_crhnu_ivl, ivl1 => s_crhnu_ivl1, kno220 => s_crhnu_kno220, &
         & kno320 => s_crhnu_kno320, korea => s_crhnu_korea, ktam20 => s_crhnu_ktam20, lkfg => s_crhnu_lkfg, &
         & messu => s_crhnu_messu, min => s_crhnu_min, mon => s_crhnu_mon, msgfl => s_crhnu_msgfl, &
         & nday => s_crhnu_nday, ndays => s_crhnu_ndays, nexits => s_crhnu_nexits, nh3 => s_crhnu_nh3, &
         & nh4 => s_crhnu_nh4, nitdox => s_crhnu_nitdox, nitno2 => s_crhnu_nitno2, nitno3 => s_crhnu_nitno3, &
         & nittam => s_crhnu_nittam, no2 => s_crhnu_no2, no2fg => s_crhnu_no2fg, no3 => s_crhnu_no3, &
         & nuacfp => s_crhnu_nuacfp, nuacnm => s_crhnu_nuacnm, nuaddr => s_crhnu_nuaddr, nuaddx => &
         s_crhnu_nuaddx, &
         & nuadep => s_crhnu_nuadep, nuadfg => s_crhnu_nuadfg, nuadpm => s_crhnu_nuadpm, nuadpx => &
         s_crhnu_nuadpx, &
         & nuadwt => s_crhnu_nuadwt, nuadwx => s_crhnu_nuadwx, nuaffp => s_crhnu_nuaffp, nuafxm => &
         s_crhnu_nuafxm, &
         & nuc10x => s_crhnu_nuc10x, nucf1 => s_crhnu_nucf1, nucf10 => s_crhnu_nucf10, nucf11 => &
         s_crhnu_nucf11, &
         & nucf12 => s_crhnu_nucf12, nucf1x => s_crhnu_nucf1x, nucf2 => s_crhnu_nucf2, nucf2x => &
         s_crhnu_nucf2x, &
         & nucf3 => s_crhnu_nucf3, nucf3x => s_crhnu_nucf3x, nucf4 => s_crhnu_nucf4, nucf4x => &
         s_crhnu_nucf4x, &
         & nucf5 => s_crhnu_nucf5, nucf5x => s_crhnu_nucf5x, nucf6 => s_crhnu_nucf6, nucf6x => &
         s_crhnu_nucf6x, &
         & nucf7 => s_crhnu_nucf7, nucf7x => s_crhnu_nucf7x, nucf8 => s_crhnu_nucf8, nucf8x => &
         s_crhnu_nucf8x, &
         & nucf9 => s_crhnu_nucf9, nucf9x => s_crhnu_nucf9x, nuecnt => s_crhnu_nuecnt, nuif1 => &
         s_crhnu_nuif1, &
         & nuif1x => s_crhnu_nuif1x, nuif2 => s_crhnu_nuif2, nuif2x => s_crhnu_nuif2x, nupm1 => &
         s_crhnu_nupm1, &
         & nupm2 => s_crhnu_nupm2, nupm3 => s_crhnu_nupm3, nupm4 => s_crhnu_nupm4, nupm5 => s_crhnu_nupm5, &
         & nust => s_crhnu_nust, nustx => s_crhnu_nustx, nutfg => s_crhnu_nutfg, nuwcnt => s_crhnu_nuwcnt, &
         & nxtmon => s_crhnu_nxtmon, ono2 => s_crhnu_ono2, ono3 => s_crhnu_ono3, opo4 => s_crhnu_opo4, &
         & osed => s_crhnu_osed, osnh4 => s_crhnu_osnh4, ospo4 => s_crhnu_ospo4, otam => s_crhnu_otam, &
         & ounits => s_crhnu_ounits, oxcf3 => s_crhnu_oxcf3, oxcf4 => s_crhnu_oxcf4, oxfg => s_crhnu_oxfg, &
         & oxst => s_crhnu_oxst, pflag => s_crhnu_pflag, ph => s_crhnu_ph, phfg => s_crhnu_phfg, &
         & phflag => s_crhnu_phflag, phval => s_crhnu_phval, phvalm => s_crhnu_phvalm, phvfp => &
         s_crhnu_phvfp, &
         & phybod => s_crhnu_phybod, phydox => s_crhnu_phydox, phyno3 => s_crhnu_phyno3, phypo4 => &
         s_crhnu_phypo4, &
         & phytam => s_crhnu_phytam, pivl => s_crhnu_pivl, pivlno => s_crhnu_pivlno, plkfg => s_crhnu_plkfg, &
         & po4 => s_crhnu_po4, po4fg => s_crhnu_po4fg, prec => s_crhnu_prec, precfp => s_crhnu_precfp, &
         & punit => s_crhnu_punit, pyrend => s_crhnu_pyrend, rcdnux => s_crhnu_rcdnux, rchbfg => &
         s_crhnu_rchbfg, &
         & rchid => s_crhnu_rchid, rchno => s_crhnu_rchno, rchpfg => s_crhnu_rchpfg, rcsnux => &
         s_crhnu_rcsnux, &
         & readox => s_crhnu_readox, rnh3 => s_crhnu_rnh3, rnh4 => s_crhnu_rnh4, rno2 => s_crhnu_rno2, &
         & rno3 => s_crhnu_rno3, rono2 => s_crhnu_rono2, rono3 => s_crhnu_rono3, ropo4 => s_crhnu_ropo4, &
         & rosed => s_crhnu_rosed, rosnh4 => s_crhnu_rosnh4, rospo4 => s_crhnu_rospo4, rotam => &
         s_crhnu_rotam, &
         & rpo4 => s_crhnu_rpo4, rrno2 => s_crhnu_rrno2, rrno3 => s_crhnu_rrno3, rrpo4 => s_crhnu_rrpo4, &
         & rrtam => s_crhnu_rrtam, rsed => s_crhnu_rsed, rsnh4 => s_crhnu_rsnh4, rsnh4x => s_crhnu_rsnh4x, &
         & rspo4 => s_crhnu_rspo4, rspo4x => s_crhnu_rspo4x, rtam => s_crhnu_rtam, safp => s_crhnu_safp, &
         & sarea => s_crhnu_sarea, scrfac => s_crhnu_scrfac, sdcf1 => s_crhnu_sdcf1, sdcf2 => s_crhnu_sdcf2, &
         & sdcf3 => s_crhnu_sdcf3, sedfg => s_crhnu_sedfg, snh4 => s_crhnu_snh4, snh4x => s_crhnu_snh4x, &
         & snkbod => s_crhnu_snkbod, sovol => s_crhnu_sovol, spafp => s_crhnu_spafp, spaknd => &
         s_crhnu_spaknd, &
         & spivl => s_crhnu_spivl, spnund => s_crhnu_spnund, spo4 => s_crhnu_spo4, spo4x => s_crhnu_spo4x, &
         & spopno => s_crhnu_spopno, spout => s_crhnu_spout, srovol => s_crhnu_srovol, ssed => s_crhnu_ssed, &
         & ssedfp => s_crhnu_ssedfp, stcor => s_crhnu_stcor, stfg => s_crhnu_stfg, tam => s_crhnu_tam, &
         & tamfg => s_crhnu_tamfg, tcden => s_crhnu_tcden, tcnit => s_crhnu_tcnit, timfg => s_crhnu_timfg, &
         & tnuc1x => s_crhnu_tnuc1x, tnuc2x => s_crhnu_tnuc2x, tnucf1 => s_crhnu_tnucf1, tnucf2 => &
         s_crhnu_tnucf2, &
         & tnuif => s_crhnu_tnuif, tnuifx => s_crhnu_tnuifx, totbod => s_crhnu_totbod, totdox => &
         s_crhnu_totdox, &
         & totno3 => s_crhnu_totno3, totpo4 => s_crhnu_totpo4, tottam => s_crhnu_tottam, tw => s_crhnu_tw, &
         & twfp => s_crhnu_twfp, unit => s_crhnu_unit, uunits => s_crhnu_uunits, vol => s_crhnu_vol, &
         & volfp => s_crhnu_volfp, volnh3 => s_crhnu_volnh3, vols => s_crhnu_vols, wdfp => s_crhnu_wdfp, &
         & wind => s_crhnu_wind, yr => s_crhnu_yr, zoobod => s_crhnu_zoobod, zoodox => s_crhnu_zoodox, &
         & zoono3 => s_crhnu_zoono3, zoopo4 => s_crhnu_zoopo4, zootam => s_crhnu_zootam, maxosv, &
         & mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & acidfg, adfg, adnh4, adnhfg, adnhpm, adpo4, adpofg, adpopm, &
         & amvfg, anaer, asvec, avdepe, balbod, baldox, balno3, balpo4, &
         & baltam, bendox, benrfg, bflag, bivl, bivlno, bnh4, bnrbod, &
         & bnrpo4, bnrtam, bod, boddox, bodno3, bodox, bodpo4, bodtam, &
         & bpcntc, bpo4, brpo4, brtam, bunit, byrend, consfg, cvbn, &
         & cvbo, cvbp, cvbpc, cvbpn, cvoc, cvon, cvop, datim, &
         & day, dayfg, decbod, decco2, delt, delt60, delts, denbod, &
         & denfg, denno3, denoxt, depcor, depscr, dnus2x, dnust, dnust2, &
         & dnustx, dox, dsnh4, dspo4, dum1, dum10, dum11, dum12, &
         & dum13, dum14, dum15, dum16, dum17, dum18, dum19, dum2, &
         & dum20, dum21, dum22, dum23, dum24, dum25, dum26, dum27, &
         & dum3, dum4, dum5, dum6, dum7, dum8, dum9, dumgen, &
         & dumrch, dumy, dumz, ebyrfg, edayfg, emonfg, eovol, epyrfg, &
         & erovol, expnvg, expnvl, gqfg, hr, hrfg, htfg, hydrfg, &
         & ino2, ino2fp, ino3, ino3fp, ipo4, ipo4fp, isnh4, isnhfp, &
         & ispo4, ispofp, itam, itamfp, iunits, ivl, ivl1, kno220, &
         & kno320, korea, ktam20, lkfg, messu, min, mon, msgfl, &
         & nday, ndays, nexits, nh3, nh4, nitdox, nitno2, nitno3, &
         & nittam, no2, no2fg, no3, nuacfp, nuacnm, nuaddr, nuaddx, &
         & nuadep, nuadfg, nuadpm, nuadpx, nuadwt, nuadwx, nuaffp, nuafxm, &
         & nuc10x, nucf1, nucf10, nucf11, nucf12, nucf1x, nucf2, nucf2x, &
         & nucf3, nucf3x, nucf4, nucf4x, nucf5, nucf5x, nucf6, nucf6x, &
         & nucf7, nucf7x, nucf8, nucf8x, nucf9, nucf9x, nuecnt, nuif1, &
         & nuif1x, nuif2, nuif2x, nupm1, nupm2, nupm3, nupm4, nupm5, &
         & nust, nustx, nutfg, nuwcnt, nxtmon, ono2, ono3, opo4, &
         & osed, osnh4, ospo4, otam, ounits, oxcf3, oxcf4, oxfg, &
         & oxst, pflag, ph, phfg, phflag, phval, phvalm, phvfp, &
         & phybod, phydox, phyno3, phypo4, phytam, pivl, pivlno, plkfg, &
         & po4, po4fg, prec, precfp, punit, pyrend, rcdnux, rchbfg, &
         & rchid, rchno, rchpfg, rcsnux, readox, rnh3, rnh4, rno2, &
         & rno3, rono2, rono3, ropo4, rosed, rosnh4, rospo4, rotam, &
         & rpo4, rrno2, rrno3, rrpo4, rrtam, rsed, rsnh4, rsnh4x, &
         & rspo4, rspo4x, rtam, safp, sarea, scrfac, sdcf1, sdcf2, &
         & sdcf3, sedfg, snh4, snh4x, snkbod, sovol, spafp, spaknd, &
         & spivl, spnund, spo4, spo4x, spopno, spout, srovol, ssed, &
         & ssedfp, stcor, stfg, tam, tamfg, tcden, tcnit, timfg, &
         & tnuc1x, tnuc2x, tnucf1, tnucf2, tnuif, tnuifx, totbod, totdox, &
         & totno3, totpo4, tottam, tw, twfp, unit, uunits, vol, &
         & volfp, volnh3, vols, wdfp, wind, yr, zoobod, zoodox, &
         & zoono3, zoopo4, zootam, maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_crhnu

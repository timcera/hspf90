MODULE hspf_scratch_crhox
   USE hspf_scratch_state, ONLY: &
         & acidfg => s_crhox_acidfg, adfg => s_crhox_adfg, asvec => s_crhox_asvec, avdepe => &
         s_crhox_avdepe, &
         & avvele => s_crhox_avvele, balbod => s_crhox_balbod, baldox => s_crhox_baldox, bendox => &
         s_crhox_bendox, &
         & benod => s_crhox_benod, benrfg => s_crhox_benrfg, bflag => s_crhox_bflag, bivl => &
         s_crhox_bivl, &
         & bivlno => s_crhox_bivlno, bnrbod => s_crhox_bnrbod, bod => s_crhox_bod, boddox => &
         s_crhox_boddox, &
         & bodfp => s_crhox_bodfp, bodox => s_crhox_bodox, brbod => s_crhox_brbod, bunit => &
         s_crhox_bunit, &
         & byrend => s_crhox_byrend, cforea => s_crhox_cforea, cfpres => s_crhox_cfpres, consfg => &
         s_crhox_consfg, &
         & datim => s_crhox_datim, day => s_crhox_day, dayfg => s_crhox_dayfg, decbod => &
         s_crhox_decbod, &
         & delt => s_crhox_delt, delt60 => s_crhox_delt60, delth => s_crhox_delth, delts => &
         s_crhox_delts, &
         & denbod => s_crhox_denbod, depcor => s_crhox_depcor, dofp => s_crhox_dofp, dopfg => &
         s_crhox_dopfg, &
         & dox => s_crhox_dox, dum1 => s_crhox_dum1, dum10 => s_crhox_dum10, dum11 => &
         s_crhox_dum11, &
         & dum12 => s_crhox_dum12, dum13 => s_crhox_dum13, dum14 => s_crhox_dum14, dum15 => &
         s_crhox_dum15, &
         & dum16 => s_crhox_dum16, dum17 => s_crhox_dum17, dum18 => s_crhox_dum18, dum2 => &
         s_crhox_dum2, &
         & dum3 => s_crhox_dum3, dum4 => s_crhox_dum4, dum5 => s_crhox_dum5, dum6 => s_crhox_dum6, &
         & dum7 => s_crhox_dum7, dum8 => s_crhox_dum8, dum9 => s_crhox_dum9, dumgen => &
         s_crhox_dumgen, &
         & dumrch => s_crhox_dumrch, dumy => s_crhox_dumy, dumz => s_crhox_dumz, ebyrfg => &
         s_crhox_ebyrfg, &
         & edayfg => s_crhox_edayfg, elev => s_crhox_elev, emonfg => s_crhox_emonfg, eovol => &
         s_crhox_eovol, &
         & epyrfg => s_crhox_epyrfg, erovol => s_crhox_erovol, expod => s_crhox_expod, expred => &
         s_crhox_expred, &
         & exprel => s_crhox_exprel, exprev => s_crhox_exprev, gatfp => s_crhox_gatfp, gatmp => &
         s_crhox_gatmp, &
         & gqalfg => s_crhox_gqalfg, gqfg => s_crhox_gqfg, hr => s_crhox_hr, hrfg => s_crhox_hrfg, &
         & htfg => s_crhox_htfg, hydrfg => s_crhox_hydrfg, ibod => s_crhox_ibod, idofp => &
         s_crhox_idofp, &
         & idox => s_crhox_idox, iodfp => s_crhox_iodfp, iunits => s_crhox_iunits, ivl => &
         s_crhox_ivl, &
         & ivl1 => s_crhox_ivl1, kbod20 => s_crhox_kbod20, kodset => s_crhox_kodset, korea => &
         s_crhox_korea, &
         & len => s_crhox_len, lkfg => s_crhox_lkfg, messu => s_crhox_messu, min => s_crhox_min, &
         & mon => s_crhox_mon, msgfl => s_crhox_msgfl, nday => s_crhox_nday, ndays => &
         s_crhox_ndays, &
         & nexits => s_crhox_nexits, nitdox => s_crhox_nitdox, nutfg => s_crhox_nutfg, nxtmon => &
         s_crhox_nxtmon, &
         & obod => s_crhox_obod, odofp => s_crhox_odofp, odox => s_crhox_odox, oodfp => &
         s_crhox_oodfp, &
         & ounits => s_crhox_ounits, oxcf1 => s_crhox_oxcf1, oxcf1x => s_crhox_oxcf1x, oxcf2 => &
         s_crhox_oxcf2, &
         & oxcf2x => s_crhox_oxcf2x, oxcf3 => s_crhox_oxcf3, oxcf3x => s_crhox_oxcf3x, oxcf4 => &
         s_crhox_oxcf4, &
         & oxcf4x => s_crhox_oxcf4x, oxfg => s_crhox_oxfg, oxif => s_crhox_oxif, oxifx => &
         s_crhox_oxifx, &
         & oxpm1 => s_crhox_reamfg, oxpm2 => s_crhox_oxpm2, oxpm3 => s_crhox_oxpm3, oxpm4 => &
         s_crhox_oxpm4, &
         & oxst => s_crhox_oxst, oxst2 => s_crhox_oxst2, oxstx => s_crhox_oxstx, oxwcnt => &
         s_crhox_oxwcnt, &
         & pflag => s_crhox_pflag, phfg => s_crhox_phfg, phybod => s_crhox_phybod, phydox => &
         s_crhox_phydox, &
         & pivl => s_crhox_pivl, pivlno => s_crhox_pivlno, plkfg => s_crhox_plkfg, prcdox => &
         s_crhox_prcdox, &
         & prec => s_crhox_prec, precfp => s_crhox_precfp, punit => s_crhox_punit, pyrend => &
         s_crhox_pyrend, &
         & rbod => s_crhox_rbod, rchbfg => s_crhox_rchbfg, rchid => s_crhox_rchid, rchno => &
         s_crhox_rchno, &
         & rchpfg => s_crhox_rchpfg, rcoxfp => s_crhox_rcoxfp, rdox => s_crhox_rdox, readox => &
         s_crhox_readox, &
         & reak => s_crhox_reak, reakt => s_crhox_reakt, reamfg => s_crhox_reamfg, robod => &
         s_crhox_robod, &
         & rodofp => s_crhox_rodofp, rodox => s_crhox_rodox, roodfp => s_crhox_roodfp, safp => &
         s_crhox_safp, &
         & sarea => s_crhox_sarea, satdo => s_crhox_satdo, satfp => s_crhox_satfp, scrfac => &
         s_crhox_scrfac, &
         & sedfg => s_crhox_sedfg, snkbod => s_crhox_snkbod, sovol => s_crhox_sovol, spafp => &
         s_crhox_spafp, &
         & spaknd => s_crhox_spaknd, spivl => s_crhox_spivl, spnund => s_crhox_spnund, spopno => &
         s_crhox_spopno, &
         & spout => s_crhox_spout, srovol => s_crhox_srovol, stcor => s_crhox_stcor, stfg => &
         s_crhox_stfg, &
         & supsat => s_crhox_supsat, tcben => s_crhox_tcben, tcbod => s_crhox_tcbod, tcginv => &
         s_crhox_tcginv, &
         & timfg => s_crhox_timfg, totbod => s_crhox_totbod, totdox => s_crhox_totdox, tw => &
         s_crhox_tw, &
         & twfp => s_crhox_twfp, unit => s_crhox_unit, uunits => s_crhox_uunits, vol => &
         s_crhox_vol, &
         & volfp => s_crhox_volfp, vols => s_crhox_vols, wdfp => s_crhox_wdfp, wind => &
         s_crhox_wind, &
         & yr => s_crhox_yr, zoobod => s_crhox_zoobod, zoodox => s_crhox_zoodox, maxosv, &
         & mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & acidfg, adfg, asvec, avdepe, avvele, balbod, baldox, bendox, &
         & benod, benrfg, bflag, bivl, bivlno, bnrbod, bod, boddox, &
         & bodfp, bodox, brbod, bunit, byrend, cforea, cfpres, consfg, &
         & datim, day, dayfg, decbod, delt, delt60, delth, delts, &
         & denbod, depcor, dofp, dopfg, dox, dum1, dum10, dum11, &
         & dum12, dum13, dum14, dum15, dum16, dum17, dum18, dum2, &
         & dum3, dum4, dum5, dum6, dum7, dum8, dum9, dumgen, &
         & dumrch, dumy, dumz, ebyrfg, edayfg, elev, emonfg, eovol, &
         & epyrfg, erovol, expod, expred, exprel, exprev, gatfp, gatmp, &
         & gqalfg, gqfg, hr, hrfg, htfg, hydrfg, ibod, idofp, &
         & idox, iodfp, iunits, ivl, ivl1, kbod20, kodset, korea, &
         & len, lkfg, messu, min, mon, msgfl, nday, ndays, &
         & nexits, nitdox, nutfg, nxtmon, obod, odofp, odox, oodfp, &
         & ounits, oxcf1, oxcf1x, oxcf2, oxcf2x, oxcf3, oxcf3x, oxcf4, &
         & oxcf4x, oxfg, oxif, oxifx, oxpm1, oxpm2, oxpm3, oxpm4, &
         & oxst, oxst2, oxstx, oxwcnt, pflag, phfg, phybod, phydox, &
         & pivl, pivlno, plkfg, prcdox, prec, precfp, punit, pyrend, &
         & rbod, rchbfg, rchid, rchno, rchpfg, rcoxfp, rdox, readox, &
         & reak, reakt, reamfg, robod, rodofp, rodox, roodfp, safp, &
         & sarea, satdo, satfp, scrfac, sedfg, snkbod, sovol, spafp, &
         & spaknd, spivl, spnund, spopno, spout, srovol, stcor, stfg, &
         & supsat, tcben, tcbod, tcginv, timfg, totbod, totdox, tw, &
         & twfp, unit, uunits, vol, volfp, vols, wdfp, wind, &
         & yr, zoobod, zoodox, maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_crhox

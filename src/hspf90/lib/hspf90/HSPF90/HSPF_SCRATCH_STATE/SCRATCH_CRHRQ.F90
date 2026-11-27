MODULE hspf_scratch_crhrq
   USE hspf_scratch_state, ONLY: &
         & acidfg => s_crhrq_acidfg, adfg => s_crhrq_adfg, adnhfg => s_crhrq_adnhfg, adpofg => &
         s_crhrq_adpofg, &
         & amvfg => s_crhrq_amvfg, asvec => s_crhrq_asvec, avdep => s_crhrq_avdep, avdepe => &
         s_crhrq_avdepe, &
         & avdfp => s_crhrq_avdfp, avvel => s_crhrq_avvel, avvele => s_crhrq_avvele, avvfp => &
         s_crhrq_avvfp, &
         & baldox => s_crhrq_baldox, bendox => s_crhrq_bendox, benrfg => s_crhrq_benrfg, bflag => &
         s_crhrq_bflag, &
         & bivl => s_crhrq_bivl, bivlno => s_crhrq_bivlno, bod => s_crhrq_bod, boddox => &
         s_crhrq_boddox, &
         & bunit => s_crhrq_bunit, byrend => s_crhrq_byrend, consfg => s_crhrq_consfg, datim => &
         s_crhrq_datim, &
         & day => s_crhrq_day, dayfg => s_crhrq_dayfg, delt => s_crhrq_delt, delt60 => &
         s_crhrq_delt60, &
         & delts => s_crhrq_delts, denfg => s_crhrq_denfg, depcor => s_crhrq_depcor, dnust => &
         s_crhrq_dnust, &
         & dnust2 => s_crhrq_dnust2, dox => s_crhrq_dox, dum1 => s_crhrq_dum1, dum10 => &
         s_crhrq_dum10, &
         & dum11 => s_crhrq_dum11, dum12 => s_crhrq_dum12, dum13 => s_crhrq_dum13, dum14 => &
         s_crhrq_dum14, &
         & dum15 => s_crhrq_dum15, dum2 => s_crhrq_dum2, dum3 => s_crhrq_dum3, dum4 => &
         s_crhrq_dum4, &
         & dum5 => s_crhrq_dum5, dum6 => s_crhrq_dum6, dum7 => s_crhrq_dum7, dum8 => s_crhrq_dum8, &
         & dum9 => s_crhrq_dum9, dumgen => s_crhrq_dumgen, dumrch => s_crhrq_dumrch, dumy => &
         s_crhrq_dumy, &
         & dumz => s_crhrq_dumz, ebyrfg => s_crhrq_ebyrfg, edayfg => s_crhrq_edayfg, emonfg => &
         s_crhrq_emonfg, &
         & epyrfg => s_crhrq_epyrfg, gqfg => s_crhrq_gqfg, hr => s_crhrq_hr, hrfg => s_crhrq_hrfg, &
         & htfg => s_crhrq_htfg, hydrfg => s_crhrq_hydrfg, iunits => s_crhrq_iunits, ivl => &
         s_crhrq_ivl, &
         & ivl1 => s_crhrq_ivl1, lkfg => s_crhrq_lkfg, messu => s_crhrq_messu, min => s_crhrq_min, &
         & mon => s_crhrq_mon, msgfl => s_crhrq_msgfl, nday => s_crhrq_nday, ndays => &
         s_crhrq_ndays, &
         & nexits => s_crhrq_nexits, nh3 => s_crhrq_nh3, nh4 => s_crhrq_nh4, nitdox => &
         s_crhrq_nitdox, &
         & no2 => s_crhrq_no2, no2fg => s_crhrq_no2fg, no3 => s_crhrq_no3, nupm1 => s_crhrq_nupm1, &
         & nust => s_crhrq_nust, nutfg => s_crhrq_nutfg, nxtmon => s_crhrq_nxtmon, ounits => &
         s_crhrq_ounits, &
         & oxcf3 => s_crhrq_oxcf3, oxfg => s_crhrq_oxfg, oxst => s_crhrq_oxst, oxst2 => &
         s_crhrq_oxst2, &
         & pflag => s_crhrq_pflag, phfg => s_crhrq_phfg, phydox => s_crhrq_phydox, pivl => &
         s_crhrq_pivl, &
         & pivlno => s_crhrq_pivlno, plkfg => s_crhrq_plkfg, po4 => s_crhrq_po4, po4fg => &
         s_crhrq_po4fg, &
         & punit => s_crhrq_punit, pyrend => s_crhrq_pyrend, rbod => s_crhrq_rbod, rchbfg => &
         s_crhrq_rchbfg, &
         & rchid => s_crhrq_rchid, rchno => s_crhrq_rchno, rchpfg => s_crhrq_rchpfg, rdox => &
         s_crhrq_rdox, &
         & readox => s_crhrq_readox, rnh3 => s_crhrq_rnh3, rnh4 => s_crhrq_rnh4, rno2 => &
         s_crhrq_rno2, &
         & rno3 => s_crhrq_rno3, rpo4 => s_crhrq_rpo4, rqflid => s_crhrq_rqflid, rrno2 => &
         s_crhrq_rrno2, &
         & rrno3 => s_crhrq_rrno3, rrpo4 => s_crhrq_rrpo4, rrtam => s_crhrq_rrtam, rsnh4 => &
         s_crhrq_rsnh4, &
         & rspo4 => s_crhrq_rspo4, rtam => s_crhrq_rtam, satdo => s_crhrq_satdo, scrfac => &
         s_crhrq_scrfac, &
         & scrmul => s_crhrq_scrmul, scrpm => s_crhrq_scrpm, scrvel => s_crhrq_scrvel, sedfg => &
         s_crhrq_sedfg, &
         & spafp => s_crhrq_spafp, spaknd => s_crhrq_spaknd, spivl => s_crhrq_spivl, spnund => &
         s_crhrq_spnund, &
         & spopno => s_crhrq_spopno, spout => s_crhrq_spout, stfg => s_crhrq_stfg, supsat => &
         s_crhrq_supsat, &
         & tam => s_crhrq_tam, tamfg => s_crhrq_tamfg, timfg => s_crhrq_timfg, totdox => &
         s_crhrq_totdox, &
         & tw => s_crhrq_tw, twfp => s_crhrq_twfp, unit => s_crhrq_unit, uunits => s_crhrq_uunits, &
         & vol => s_crhrq_vol, volfp => s_crhrq_volfp, vols => s_crhrq_vols, yr => s_crhrq_yr, &
         & zoodox => s_crhrq_zoodox, maxosv, mxcat, mxcusr, &
         & mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & acidfg, adfg, adnhfg, adpofg, amvfg, asvec, avdep, avdepe, &
         & avdfp, avvel, avvele, avvfp, baldox, bendox, benrfg, bflag, &
         & bivl, bivlno, bod, boddox, bunit, byrend, consfg, datim, &
         & day, dayfg, delt, delt60, delts, denfg, depcor, dnust, &
         & dnust2, dox, dum1, dum10, dum11, dum12, dum13, dum14, &
         & dum15, dum2, dum3, dum4, dum5, dum6, dum7, dum8, &
         & dum9, dumgen, dumrch, dumy, dumz, ebyrfg, edayfg, emonfg, &
         & epyrfg, gqfg, hr, hrfg, htfg, hydrfg, iunits, ivl, &
         & ivl1, lkfg, messu, min, mon, msgfl, nday, ndays, &
         & nexits, nh3, nh4, nitdox, no2, no2fg, no3, nupm1, &
         & nust, nutfg, nxtmon, ounits, oxcf3, oxfg, oxst, oxst2, &
         & pflag, phfg, phydox, pivl, pivlno, plkfg, po4, po4fg, &
         & punit, pyrend, rbod, rchbfg, rchid, rchno, rchpfg, rdox, &
         & readox, rnh3, rnh4, rno2, rno3, rpo4, rqflid, rrno2, &
         & rrno3, rrpo4, rrtam, rsnh4, rspo4, rtam, satdo, scrfac, &
         & scrmul, scrpm, scrvel, sedfg, spafp, spaknd, spivl, spnund, &
         & spopno, spout, stfg, supsat, tam, tamfg, timfg, totdox, &
         & tw, twfp, unit, uunits, vol, volfp, vols, yr, &
         & zoodox, maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_crhrq

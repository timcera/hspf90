MODULE hspf_scratch_crhph
   USE hspf_scratch_state, ONLY: &
         & acidfg => s_crhph_acidfg, adfg => s_crhph_adfg, alkcon => s_crhph_alkcon, anaer => &
         s_crhph_anaer, &
         & asvec => s_crhph_asvec, avdepe => s_crhph_avdepe, baco2 => s_crhph_baco2, balco2 => &
         s_crhph_balco2, &
         & benco2 => s_crhph_benco2, benrfg => s_crhph_benrfg, bflag => s_crhph_bflag, bivl => &
         s_crhph_bivl, &
         & bivlno => s_crhph_bivlno, bodco2 => s_crhph_bodco2, brco2 => s_crhph_brco2, bunit => &
         s_crhph_bunit, &
         & byrend => s_crhph_byrend, cdfp => s_crhph_cdfp, cfcinv => s_crhph_cfcinv, cfpres => &
         s_crhph_cfpres, &
         & cnfp => s_crhph_cnfp, co2 => s_crhph_co2, con => s_crhph_con, consfg => s_crhph_consfg, &
         & datim => s_crhph_datim, day => s_crhph_day, dayfg => s_crhph_dayfg, decco2 => &
         s_crhph_decco2, &
         & decfg => s_crhph_decfg, delt => s_crhph_delt, delt60 => s_crhph_delt60, delts => &
         s_crhph_delts, &
         & depcor => s_crhph_depcor, dofp => s_crhph_dofp, dox => s_crhph_dox, dum1 => &
         s_crhph_dum1, &
         & dum10 => s_crhph_dum10, dum11 => s_crhph_dum11, dum12 => s_crhph_dum12, dum13 => &
         s_crhph_dum13, &
         & dum14 => s_crhph_dum14, dum15 => s_crhph_dum15, dum16 => s_crhph_dum16, dum17 => &
         s_crhph_dum17, &
         & dum18 => s_crhph_dum18, dum19 => s_crhph_dum19, dum2 => s_crhph_dum2, dum3 => &
         s_crhph_dum3, &
         & dum4 => s_crhph_dum4, dum5 => s_crhph_dum5, dum6 => s_crhph_dum6, dum7 => s_crhph_dum7, &
         & dum8 => s_crhph_dum8, dum9 => s_crhph_dum9, dumgen => s_crhph_dumgen, dumrch => &
         s_crhph_dumrch, &
         & dumy => s_crhph_dumy, dumz => s_crhph_dumz, ebyrfg => s_crhph_ebyrfg, edayfg => &
         s_crhph_edayfg, &
         & emonfg => s_crhph_emonfg, eovol => s_crhph_eovol, epyrfg => s_crhph_epyrfg, erovol => &
         s_crhph_erovol, &
         & gqfg => s_crhph_gqfg, hr => s_crhph_hr, hrfg => s_crhph_hrfg, htfg => s_crhph_htfg, &
         & hydrfg => s_crhph_hydrfg, icdfp => s_crhph_icdfp, icfp => s_crhph_icfp, ico2 => &
         s_crhph_ico2, &
         & iicfp => s_crhph_iicfp, invco2 => s_crhph_invco2, itic => s_crhph_itic, iunits => &
         s_crhph_iunits, &
         & ivl => s_crhph_ivl, ivl1 => s_crhph_ivl1, korea => s_crhph_korea, lkfg => s_crhph_lkfg, &
         & messu => s_crhph_messu, min => s_crhph_min, mon => s_crhph_mon, msgfl => s_crhph_msgfl, &
         & mxcons => s_crhph_mxcons, ncons => s_crhph_ncons, nday => s_crhph_nday, ndays => &
         s_crhph_ndays, &
         & nexits => s_crhph_nexits, nutfg => s_crhph_nutfg, nxtmon => s_crhph_nxtmon, ocdfp => &
         s_crhph_ocdfp, &
         & oco2 => s_crhph_oco2, oicfp => s_crhph_oicfp, otic => s_crhph_otic, ounits => &
         s_crhph_ounits, &
         & oxfg => s_crhph_oxfg, oxst => s_crhph_oxst, oxstx => s_crhph_oxstx, pflag => &
         s_crhph_pflag, &
         & ph => s_crhph_ph, phcf1 => s_crhph_phcf1, phcf1x => s_crhph_phcf1x, phcf2 => &
         s_crhph_phcf2, &
         & phcf2x => s_crhph_phcf2x, phcf3 => s_crhph_phcf3, phcf3x => s_crhph_phcf3x, phcnt => &
         s_crhph_phcnt, &
         & phecnt => s_crhph_phecnt, phfg => s_crhph_phfg, phfp => s_crhph_phfp, phif => &
         s_crhph_phif, &
         & phifx => s_crhph_phifx, phpm1 => s_crhph_phpm1, phpm2 => s_crhph_phpm2, phst => &
         s_crhph_phst, &
         & phstx => s_crhph_phstx, phyco2 => s_crhph_phyco2, pivl => s_crhph_pivl, pivlno => &
         s_crhph_pivlno, &
         & plkfg => s_crhph_plkfg, punit => s_crhph_punit, pyco2 => s_crhph_pyco2, pyrend => &
         s_crhph_pyrend, &
         & rchbfg => s_crhph_rchbfg, rchid => s_crhph_rchid, rchno => s_crhph_rchno, rchpfg => &
         s_crhph_rchpfg, &
         & rcphfp => s_crhph_rcphfp, rocdfp => s_crhph_rocdfp, roco2 => s_crhph_roco2, roicfp => &
         s_crhph_roicfp, &
         & rotic => s_crhph_rotic, satcfp => s_crhph_satcfp, satco2 => s_crhph_satco2, scrfac => &
         s_crhph_scrfac, &
         & sedfg => s_crhph_sedfg, sovol => s_crhph_sovol, spafp => s_crhph_spafp, spaknd => &
         s_crhph_spaknd, &
         & spivl => s_crhph_spivl, spnund => s_crhph_spnund, spopno => s_crhph_spopno, spout => &
         s_crhph_spout, &
         & srovol => s_crhph_srovol, stfg => s_crhph_stfg, tic => s_crhph_tic, timfg => &
         s_crhph_timfg, &
         & totco2 => s_crhph_totco2, tw => s_crhph_tw, twfp => s_crhph_twfp, unit => s_crhph_unit, &
         & uunits => s_crhph_uunits, vol => s_crhph_vol, volfp => s_crhph_volfp, vols => &
         s_crhph_vols, &
         & yr => s_crhph_yr, zoco2 => s_crhph_zoco2, zooco2 => s_crhph_zooco2, maxosv, &
         & mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & acidfg, adfg, alkcon, anaer, asvec, avdepe, baco2, balco2, &
         & benco2, benrfg, bflag, bivl, bivlno, bodco2, brco2, bunit, &
         & byrend, cdfp, cfcinv, cfpres, cnfp, co2, con, consfg, &
         & datim, day, dayfg, decco2, decfg, delt, delt60, delts, &
         & depcor, dofp, dox, dum1, dum10, dum11, dum12, dum13, &
         & dum14, dum15, dum16, dum17, dum18, dum19, dum2, dum3, &
         & dum4, dum5, dum6, dum7, dum8, dum9, dumgen, dumrch, &
         & dumy, dumz, ebyrfg, edayfg, emonfg, eovol, epyrfg, erovol, &
         & gqfg, hr, hrfg, htfg, hydrfg, icdfp, icfp, ico2, &
         & iicfp, invco2, itic, iunits, ivl, ivl1, korea, lkfg, &
         & messu, min, mon, msgfl, mxcons, ncons, nday, ndays, &
         & nexits, nutfg, nxtmon, ocdfp, oco2, oicfp, otic, ounits, &
         & oxfg, oxst, oxstx, pflag, ph, phcf1, phcf1x, phcf2, &
         & phcf2x, phcf3, phcf3x, phcnt, phecnt, phfg, phfp, phif, &
         & phifx, phpm1, phpm2, phst, phstx, phyco2, pivl, pivlno, &
         & plkfg, punit, pyco2, pyrend, rchbfg, rchid, rchno, rchpfg, &
         & rcphfp, rocdfp, roco2, roicfp, rotic, satcfp, satco2, scrfac, &
         & sedfg, sovol, spafp, spaknd, spivl, spnund, spopno, spout, &
         & srovol, stfg, tic, timfg, totco2, tw, twfp, unit, &
         & uunits, vol, volfp, vols, yr, zoco2, zooco2, maxosv, &
         & mxcat, mxcusr, mxexit
END MODULE hspf_scratch_crhph

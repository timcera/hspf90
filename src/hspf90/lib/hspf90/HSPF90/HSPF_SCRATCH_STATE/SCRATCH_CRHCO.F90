MODULE hspf_scratch_crhco
   USE hspf_scratch_state, ONLY: &
         & acidfg => s_crhco_acidfg, adfg => s_crhco_adfg, asvec => s_crhco_asvec, bflag => &
         s_crhco_bflag, &
         & bivl => s_crhco_bivl, bivlno => s_crhco_bivlno, bunit => s_crhco_bunit, byrend => &
         s_crhco_byrend, &
         & cconcd => s_crhco_cconcd, cconv => s_crhco_cconv, cncf1 => s_crhco_cncf1, cncf2 => &
         s_crhco_cncf2, &
         & cncf3 => s_crhco_cncf3, cncf4 => s_crhco_cncf4, cnfp => s_crhco_cnfp, cnif => &
         s_crhco_cnif, &
         & cnst => s_crhco_cnst, cnwcnt => s_crhco_cnwcnt, coacfp => s_crhco_coacfp, coacnm => &
         s_crhco_coacnm, &
         & coaddr => s_crhco_coaddr, coaddx => s_crhco_coaddx, coadep => s_crhco_coadep, coadfg => &
         s_crhco_coadfg, &
         & coadpx => s_crhco_coadpx, coadwt => s_crhco_coadwt, coadwx => s_crhco_coadwx, coaffp => &
         s_crhco_coaffp, &
         & coafxm => s_crhco_coafxm, con => s_crhco_con, conid => s_crhco_conid, consfg => &
         s_crhco_consfg, &
         & cqtyid => s_crhco_cqtyid, datim => s_crhco_datim, day => s_crhco_day, dayfg => &
         s_crhco_dayfg, &
         & delt => s_crhco_delt, delt60 => s_crhco_delt60, delts => s_crhco_delts, dum1 => &
         s_crhco_dum1, &
         & dum2 => s_crhco_dum2, dum3 => s_crhco_dum3, dum4 => s_crhco_dum4, dum5 => s_crhco_dum5, &
         & dum6 => s_crhco_dum6, dum7 => s_crhco_dum7, dumgen => s_crhco_dumgen, dumrch => &
         s_crhco_dumrch, &
         & dumy => s_crhco_dumy, dumz => s_crhco_dumz, ebyrfg => s_crhco_ebyrfg, edayfg => &
         s_crhco_edayfg, &
         & emonfg => s_crhco_emonfg, eovol => s_crhco_eovol, epyrfg => s_crhco_epyrfg, erovol => &
         s_crhco_erovol, &
         & gqfg => s_crhco_gqfg, hr => s_crhco_hr, hrfg => s_crhco_hrfg, htfg => s_crhco_htfg, &
         & hydrfg => s_crhco_hydrfg, icnfp => s_crhco_icnfp, icon => s_crhco_icon, iunits => &
         s_crhco_iunits, &
         & ivl => s_crhco_ivl, ivl1 => s_crhco_ivl1, lkfg => s_crhco_lkfg, messu => s_crhco_messu, &
         & min => s_crhco_min, mon => s_crhco_mon, msgfl => s_crhco_msgfl, mxcon2 => &
         s_crhco_mxcon2, &
         & mxcons => s_crhco_mxcons, ncons => s_crhco_ncons, nday => s_crhco_nday, ndays => &
         s_crhco_ndays, &
         & nexits => s_crhco_nexits, nutfg => s_crhco_nutfg, nxtmon => s_crhco_nxtmon, ocnfp => &
         s_crhco_ocnfp, &
         & ocon => s_crhco_ocon, ounits => s_crhco_ounits, oxfg => s_crhco_oxfg, pflag => &
         s_crhco_pflag, &
         & phfg => s_crhco_phfg, pivl => s_crhco_pivl, pivlno => s_crhco_pivlno, plkfg => &
         s_crhco_plkfg, &
         & prec => s_crhco_prec, precfp => s_crhco_precfp, punit => s_crhco_punit, pyrend => &
         s_crhco_pyrend, &
         & rccnfp => s_crhco_rccnfp, rchbfg => s_crhco_rchbfg, rchid => s_crhco_rchid, rchno => &
         s_crhco_rchno, &
         & rchpfg => s_crhco_rchpfg, rcon => s_crhco_rcon, rocnfp => s_crhco_rocnfp, rocon => &
         s_crhco_rocon, &
         & safp => s_crhco_safp, sarea => s_crhco_sarea, sedfg => s_crhco_sedfg, sovol => &
         s_crhco_sovol, &
         & spafp => s_crhco_spafp, spaknd => s_crhco_spaknd, spivl => s_crhco_spivl, spnund => &
         s_crhco_spnund, &
         & spopno => s_crhco_spopno, spout => s_crhco_spout, srovol => s_crhco_srovol, stfg => &
         s_crhco_stfg, &
         & timfg => s_crhco_timfg, unit => s_crhco_unit, uunits => s_crhco_uunits, vol => &
         s_crhco_vol, &
         & volfp => s_crhco_volfp, vols => s_crhco_vols, yr => s_crhco_yr, maxosv, &
         & mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & acidfg, adfg, asvec, bflag, bivl, bivlno, bunit, byrend, &
         & cconcd, cconv, cncf1, cncf2, cncf3, cncf4, cnfp, cnif, &
         & cnst, cnwcnt, coacfp, coacnm, coaddr, coaddx, coadep, coadfg, &
         & coadpx, coadwt, coadwx, coaffp, coafxm, con, conid, consfg, &
         & cqtyid, datim, day, dayfg, delt, delt60, delts, dum1, &
         & dum2, dum3, dum4, dum5, dum6, dum7, dumgen, dumrch, &
         & dumy, dumz, ebyrfg, edayfg, emonfg, eovol, epyrfg, erovol, &
         & gqfg, hr, hrfg, htfg, hydrfg, icnfp, icon, iunits, &
         & ivl, ivl1, lkfg, messu, min, mon, msgfl, mxcon2, &
         & mxcons, ncons, nday, ndays, nexits, nutfg, nxtmon, ocnfp, &
         & ocon, ounits, oxfg, pflag, phfg, pivl, pivlno, plkfg, &
         & prec, precfp, punit, pyrend, rccnfp, rchbfg, rchid, rchno, &
         & rchpfg, rcon, rocnfp, rocon, safp, sarea, sedfg, sovol, &
         & spafp, spaknd, spivl, spnund, spopno, spout, srovol, stfg, &
         & timfg, unit, uunits, vol, volfp, vols, yr, maxosv, &
         & mxcat, mxcusr, mxexit
END MODULE hspf_scratch_crhco

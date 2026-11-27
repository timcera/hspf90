MODULE hspf_scratch_cpltr
   USE hspf_scratch_state, ONLY: &
         & agfg => s_cpltr_agfg, aggtfg => s_cpltr_aggtfg, airtfg => s_cpltr_airtfg, asvec => &
         s_cpltr_asvec, &
         & atrsfp => s_cpltr_atrsfp, atrsu => s_cpltr_atrsu, bflag => s_cpltr_bflag, bivl => &
         s_cpltr_bivl, &
         & bivlno => s_cpltr_bivlno, bunit => s_cpltr_bunit, byrend => s_cpltr_byrend, datim => &
         s_cpltr_datim, &
         & day => s_cpltr_day, dayfg => s_cpltr_dayfg, delt => s_cpltr_delt, delt5 => &
         s_cpltr_delt5, &
         & delt60 => s_cpltr_delt60, dum1 => s_cpltr_dum1, dum2 => s_cpltr_dum2, dum3 => &
         s_cpltr_dum3, &
         & dum4 => s_cpltr_dum4, dum5 => s_cpltr_dum5, dumgen => s_cpltr_dumgen, dumper => &
         s_cpltr_dumper, &
         & dumw => s_cpltr_dumw, ebyrfg => s_cpltr_ebyrfg, edayfg => s_cpltr_edayfg, emonfg => &
         s_cpltr_emonfg, &
         & epyrfg => s_cpltr_epyrfg, frac => s_cpltr_frac, fracfp => s_cpltr_fracfp, hr => &
         s_cpltr_hr, &
         & hrfg => s_cpltr_hrfg, itrsfp => s_cpltr_itrsfp, itrsu => s_cpltr_itrsu, iunits => &
         s_cpltr_iunits, &
         & ivl => s_cpltr_ivl, ivl1 => s_cpltr_ivl1, litrs => s_cpltr_litrs, litrsx => &
         s_cpltr_litrsx, &
         & lsid => s_cpltr_lsid, lsno => s_cpltr_lsno, ltrsfp => s_cpltr_ltrsfp, ltrsu => &
         s_cpltr_ltrsu, &
         & messu => s_cpltr_messu, min => s_cpltr_min, mon => s_cpltr_mon, msgfl => s_cpltr_msgfl, &
         & mst => s_cpltr_mst, mstfp => s_cpltr_mstfp, mstlfg => s_cpltr_mstlfg, nday => &
         s_cpltr_nday, &
         & ndays => s_cpltr_ndays, nitrfg => s_cpltr_nitrfg, nxtmon => s_cpltr_nxtmon, ounits => &
         s_cpltr_ounits, &
         & perbfg => s_cpltr_perbfg, perpfg => s_cpltr_perpfg, pestfg => s_cpltr_pestfg, pflag => &
         s_cpltr_pflag, &
         & phosfg => s_cpltr_phosfg, pivl => s_cpltr_pivl, pivlno => s_cpltr_pivlno, potrfp => &
         s_cpltr_potrfp, &
         & potrs => s_cpltr_potrs, pqalfg => s_cpltr_pqalfg, prec => s_cpltr_prec, precfp => &
         s_cpltr_precfp, &
         & pstfg => s_cpltr_pstfg, punit => s_cpltr_punit, pwatfg => s_cpltr_pwatfg, pwgfg => &
         s_cpltr_pwgfg, &
         & pyrend => s_cpltr_pyrend, sedfg => s_cpltr_sedfg, snif => s_cpltr_snif, snowfg => &
         s_cpltr_snowfg, &
         & spafp => s_cpltr_spafp, spaknd => s_cpltr_spaknd, spivl => s_cpltr_spivl, spnund => &
         s_cpltr_spnund, &
         & spopno => s_cpltr_spopno, spout => s_cpltr_spout, sstrfp => s_cpltr_sstrfp, sstrs => &
         s_cpltr_sstrs, &
         & stfg => s_cpltr_stfg, strsfp => s_cpltr_strsfp, strsu => s_cpltr_strsu, timfg => &
         s_cpltr_timfg, &
         & tottr => s_cpltr_tottr, tracfg => s_cpltr_tracfg, tracfp => s_cpltr_tracfp, tracid => &
         s_cpltr_tracid, &
         & tracnm => s_cpltr_tracnm, traddr => s_cpltr_traddr, traddx => s_cpltr_traddx, tradep => &
         s_cpltr_tradep, &
         & tradfg => s_cpltr_tradfg, tradpx => s_cpltr_tradpx, tradwt => s_cpltr_tradwt, tradwx => &
         s_cpltr_tradwx, &
         & traffp => s_cpltr_traffp, trafxm => s_cpltr_trafxm, trcfx1 => s_cpltr_trcfx1, trcfx2 => &
         s_cpltr_trcfx2, &
         & trcfx3 => s_cpltr_trcfx3, trcfx4 => s_cpltr_trcfx4, trlif => s_cpltr_trlif, trst1 => &
         s_cpltr_trst1, &
         & trsu => s_cpltr_trsu, trsufp => s_cpltr_trsufp, trwcnt => s_cpltr_trwcnt, tstrfp => &
         s_cpltr_tstrfp, &
         & tstrs => s_cpltr_tstrs, unit => s_cpltr_unit, utrsfp => s_cpltr_utrsfp, utrsu => &
         s_cpltr_utrsu, &
         & uunits => s_cpltr_uunits, yr => s_cpltr_yr, maxosv, mxcat, &
         & mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & agfg, aggtfg, airtfg, asvec, atrsfp, atrsu, bflag, bivl, &
         & bivlno, bunit, byrend, datim, day, dayfg, delt, delt5, &
         & delt60, dum1, dum2, dum3, dum4, dum5, dumgen, dumper, &
         & dumw, ebyrfg, edayfg, emonfg, epyrfg, frac, fracfp, hr, &
         & hrfg, itrsfp, itrsu, iunits, ivl, ivl1, litrs, litrsx, &
         & lsid, lsno, ltrsfp, ltrsu, messu, min, mon, msgfl, &
         & mst, mstfp, mstlfg, nday, ndays, nitrfg, nxtmon, ounits, &
         & perbfg, perpfg, pestfg, pflag, phosfg, pivl, pivlno, potrfp, &
         & potrs, pqalfg, prec, precfp, pstfg, punit, pwatfg, pwgfg, &
         & pyrend, sedfg, snif, snowfg, spafp, spaknd, spivl, spnund, &
         & spopno, spout, sstrfp, sstrs, stfg, strsfp, strsu, timfg, &
         & tottr, tracfg, tracfp, tracid, tracnm, traddr, traddx, tradep, &
         & tradfg, tradpx, tradwt, tradwx, traffp, trafxm, trcfx1, trcfx2, &
         & trcfx3, trcfx4, trlif, trst1, trsu, trsufp, trwcnt, tstrfp, &
         & tstrs, unit, utrsfp, utrsu, uunits, yr, maxosv, mxcat, &
         & mxcusr, mxexit
END MODULE hspf_scratch_cpltr

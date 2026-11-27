MODULE hspf_scratch_crhac
   USE hspf_scratch_state, ONLY: &
         & accnfp => s_crhac_accnfp, acconc => s_crhac_acconc, acconv => s_crhac_acconv, acecnt => &
         s_crhac_acecnt, &
         & acf1fp => s_crhac_acf1fp, acf2fp => s_crhac_acf2fp, acfcfp => s_crhac_acfcfp, acfgfp => &
         s_crhac_acfgfp, &
         & acflag => s_crhac_acflag, acflx1 => s_crhac_acflx1, acflx2 => s_crhac_acflx2, acflx3 => &
         s_crhac_acflx3, &
         & acflxc => s_crhac_acflxc, acflxg => s_crhac_acflxg, acidfg => s_crhac_acidfg, acinfl => &
         s_crhac_acinfl, &
         & acinfp => s_crhac_acinfp, acname => s_crhac_acname, acparm => s_crhac_acparm, acph => &
         s_crhac_acph, &
         & acphfp => s_crhac_acphfp, acstfp => s_crhac_acstfp, acstor => s_crhac_acstor, acwcnt => &
         s_crhac_acwcnt, &
         & addcpm => s_crhac_addcpm, adfg => s_crhac_adfg, adfp => s_crhac_adfp, adpm => s_crhac_adpm, &
         & adqal => s_crhac_adqal, alph => s_crhac_alph, asvec => s_crhac_asvec, avdep => s_crhac_avdep, &
         & avdfp => s_crhac_avdfp, bflag => s_crhac_bflag, bio => s_crhac_bio, biofp => s_crhac_biofp, &
         & biom => s_crhac_biom, biopm => s_crhac_biopm, bivl => s_crhac_bivl, bivlno => s_crhac_bivlno, &
         & bunit => s_crhac_bunit, byrend => s_crhac_byrend, c => s_crhac_c, cfgas => s_crhac_cfgas, &
         & cfpres => s_crhac_cfpres, cinv => s_crhac_cinv, cld => s_crhac_cld, cldfg => s_crhac_cldfg, &
         & cldm => s_crhac_cldm, cnfp => s_crhac_cnfp, con => s_crhac_con, concid => s_crhac_concid, &
         & consfg => s_crhac_consfg, conv => s_crhac_conv, datim => s_crhac_datim, daugfg => s_crhac_daugfg, &
         & day => s_crhac_day, dayfg => s_crhac_dayfg, ddfp => s_crhac_ddfp, ddqal => s_crhac_ddqal, &
         & del => s_crhac_del, delt => s_crhac_delt, delt60 => s_crhac_delt60, delts => s_crhac_delts, &
         & depscr => s_crhac_depscr, dqal => s_crhac_dqal, dqfp => s_crhac_dqfp, dsfp => s_crhac_dsfp, &
         & dsqal => s_crhac_dsqal, dum1 => s_crhac_dum1, dum10 => s_crhac_dum10, dum11 => s_crhac_dum11, &
         & dum12 => s_crhac_dum12, dum13 => s_crhac_dum13, dum14 => s_crhac_dum14, dum15 => s_crhac_dum15, &
         & dum16 => s_crhac_dum16, dum17 => s_crhac_dum17, dum2 => s_crhac_dum2, dum3 => s_crhac_dum3, &
         & dum4 => s_crhac_dum4, dum5 => s_crhac_dum5, dum6 => s_crhac_dum6, dum7 => s_crhac_dum7, &
         & dum8 => s_crhac_dum8, dum9 => s_crhac_dum9, dumgen => s_crhac_dumgen, dumrch => s_crhac_dumrch, &
         & dumy => s_crhac_dumy, dumz => s_crhac_dumz, ebyrfg => s_crhac_ebyrfg, edayfg => s_crhac_edayfg, &
         & emonfg => s_crhac_emonfg, eovol => s_crhac_eovol, epyrfg => s_crhac_epyrfg, erovol => &
         s_crhac_erovol, &
         & fact1 => s_crhac_fact1, gamm => s_crhac_gamm, gdaufg => s_crhac_gdaufg, genpm => s_crhac_genpm, &
         & gqacfp => s_crhac_gqacfp, gqacnm => s_crhac_gqacnm, gqaddr => s_crhac_gqaddr, gqaddx => &
         s_crhac_gqaddx, &
         & gqadep => s_crhac_gqadep, gqadfg => s_crhac_gqadfg, gqadpx => s_crhac_gqadpx, gqadwt => &
         s_crhac_gqadwt, &
         & gqadwx => s_crhac_gqadwx, gqaffp => s_crhac_gqaffp, gqafxm => s_crhac_gqafxm, gqalfg => &
         s_crhac_gqalfg, &
         & gqcf1 => s_crhac_gqcf1, gqcf10 => s_crhac_gqcf10, gqcf11 => s_crhac_gqcf11, gqcf2 => &
         s_crhac_gqcf2, &
         & gqcf3 => s_crhac_gqcf3, gqcf4 => s_crhac_gqcf4, gqcf5 => s_crhac_gqcf5, gqcf6 => s_crhac_gqcf6, &
         & gqcf7 => s_crhac_gqcf7, gqcf8 => s_crhac_gqcf8, gqcf9 => s_crhac_gqcf9, gqecnt => s_crhac_gqecnt, &
         & gqfg => s_crhac_gqfg, gqid => s_crhac_gqid, gqif1 => s_crhac_gqif1, gqif1x => s_crhac_gqif1x, &
         & gqif2 => s_crhac_gqif2, gqif2x => s_crhac_gqif2x, gqpm1 => s_crhac_gqpm1, gqpm2 => s_crhac_gqpm2, &
         & gqst => s_crhac_gqst, gqwcnt => s_crhac_gqwcnt, hr => s_crhac_hr, hrfg => s_crhac_hrfg, &
         & htfg => s_crhac_htfg, hydpm => s_crhac_hydpm, hydrfg => s_crhac_hydrfg, idqal => s_crhac_idqal, &
         & isqal => s_crhac_isqal, iunits => s_crhac_iunits, ivl => s_crhac_ivl, ivl1 => s_crhac_ivl1, &
         & kcld => s_crhac_kcld, lat => s_crhac_lat, lit => s_crhac_lit, litfg => s_crhac_litfg, &
         & lkfg => s_crhac_lkfg, lset => s_crhac_lset, messu => s_crhac_messu, min => s_crhac_min, &
         & mon => s_crhac_mon, msgfl => s_crhac_msgfl, mxcons => s_crhac_mxcons, mxgq2 => s_crhac_mxgq2, &
         & mxgqal => s_crhac_mxgqal, ncons => s_crhac_ncons, nday => s_crhac_nday, ndays => s_crhac_ndays, &
         & nexits => s_crhac_nexits, ngq3 => s_crhac_ngq3, ngqual => s_crhac_ngqual, numchm => &
         s_crhac_numchm, &
         & numcon => s_crhac_numcon, numgql => s_crhac_numgql, nutfg => s_crhac_nutfg, nxtmon => &
         s_crhac_nxtmon, &
         & odfp => s_crhac_odfp, odqal => s_crhac_odqal, osed => s_crhac_osed, osfp => s_crhac_osfp, &
         & osqal => s_crhac_osqal, ounits => s_crhac_ounits, oxfg => s_crhac_oxfg, pdfp => s_crhac_pdfp, &
         & pdqal => s_crhac_pdqal, pflag => s_crhac_pflag, phfg => s_crhac_phfg, phflag => s_crhac_phflag, &
         & photpm => s_crhac_photpm, phval => s_crhac_phval, phvalm => s_crhac_phvalm, phvfp => &
         s_crhac_phvfp, &
         & phy => s_crhac_phy, phym => s_crhac_phym, phytfg => s_crhac_phytfg, pivl => s_crhac_pivl, &
         & pivlno => s_crhac_pivlno, plkfg => s_crhac_plkfg, punit => s_crhac_punit, pyrend => &
         s_crhac_pyrend, &
         & qalfg => s_crhac_qalfg, qalgfg => s_crhac_qalgfg, qtyid => s_crhac_qtyid, rcacix => &
         s_crhac_rcacix, &
         & rcdqfp => s_crhac_rcdqfp, rchbfg => s_crhac_rchbfg, rchid => s_crhac_rchid, rchno => &
         s_crhac_rchno, &
         & rchpfg => s_crhac_rchpfg, rcsqfp => s_crhac_rcsqfp, rdfp => s_crhac_rdfp, rdqal => s_crhac_rdqal, &
         & roc => s_crhac_roc, rocfp => s_crhac_rocfp, rocm => s_crhac_rocm, rodfp => s_crhac_rodfp, &
         & rodqal => s_crhac_rodqal, rosed => s_crhac_rosed, rosfp => s_crhac_rosfp, rosqal => &
         s_crhac_rosqal, &
         & roxfg => s_crhac_roxfg, roxpm => s_crhac_roxpm, rrfp => s_crhac_rrfp, rrqal => s_crhac_rrqal, &
         & rsed => s_crhac_rsed, rsfp => s_crhac_rsfp, rsqal => s_crhac_rsqal, sdcf1 => s_crhac_sdcf1, &
         & sdcf2 => s_crhac_sdcf2, sdcf3 => s_crhac_sdcf3, sdcnc => s_crhac_sdcnc, sdcncm => s_crhac_sdcncm, &
         & sdfg => s_crhac_sdfg, sedfg => s_crhac_sedfg, sovol => s_crhac_sovol, spafp => s_crhac_spafp, &
         & spaknd => s_crhac_spaknd, spivl => s_crhac_spivl, spnund => s_crhac_spnund, spopno => &
         s_crhac_spopno, &
         & spout => s_crhac_spout, sqal => s_crhac_sqal, sqdec => s_crhac_sqdec, sqdfp => s_crhac_sqdfp, &
         & sqfp => s_crhac_sqfp, srovol => s_crhac_srovol, ssed => s_crhac_ssed, ssedfp => s_crhac_ssedfp, &
         & stfg => s_crhac_stfg, tempfg => s_crhac_tempfg, tempm => s_crhac_tempm, timfg => s_crhac_timfg, &
         & tiqal => s_crhac_tiqal, tiqalx => s_crhac_tiqalx, toqal => s_crhac_toqal, toqfp => s_crhac_toqfp, &
         & tosfp => s_crhac_tosfp, tosqal => s_crhac_tosqal, troqal => s_crhac_troqal, troqfp => &
         s_crhac_troqfp, &
         & tw => s_crhac_tw, twat => s_crhac_twat, twfp => s_crhac_twfp, unit => s_crhac_unit, &
         & uunits => s_crhac_uunits, vol => s_crhac_vol, volfp => s_crhac_volfp, vols => s_crhac_vols, &
         & yr => s_crhac_yr, maxosv, mxcat, mxcusr, &
         & mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & accnfp, acconc, acconv, acecnt, acf1fp, acf2fp, acfcfp, acfgfp, &
         & acflag, acflx1, acflx2, acflx3, acflxc, acflxg, acidfg, acinfl, &
         & acinfp, acname, acparm, acph, acphfp, acstfp, acstor, acwcnt, &
         & addcpm, adfg, adfp, adpm, adqal, alph, asvec, avdep, &
         & avdfp, bflag, bio, biofp, biom, biopm, bivl, bivlno, &
         & bunit, byrend, c, cfgas, cfpres, cinv, cld, cldfg, &
         & cldm, cnfp, con, concid, consfg, conv, datim, daugfg, &
         & day, dayfg, ddfp, ddqal, del, delt, delt60, delts, &
         & depscr, dqal, dqfp, dsfp, dsqal, dum1, dum10, dum11, &
         & dum12, dum13, dum14, dum15, dum16, dum17, dum2, dum3, &
         & dum4, dum5, dum6, dum7, dum8, dum9, dumgen, dumrch, &
         & dumy, dumz, ebyrfg, edayfg, emonfg, eovol, epyrfg, erovol, &
         & fact1, gamm, gdaufg, genpm, gqacfp, gqacnm, gqaddr, gqaddx, &
         & gqadep, gqadfg, gqadpx, gqadwt, gqadwx, gqaffp, gqafxm, gqalfg, &
         & gqcf1, gqcf10, gqcf11, gqcf2, gqcf3, gqcf4, gqcf5, gqcf6, &
         & gqcf7, gqcf8, gqcf9, gqecnt, gqfg, gqid, gqif1, gqif1x, &
         & gqif2, gqif2x, gqpm1, gqpm2, gqst, gqwcnt, hr, hrfg, &
         & htfg, hydpm, hydrfg, idqal, isqal, iunits, ivl, ivl1, &
         & kcld, lat, lit, litfg, lkfg, lset, messu, min, &
         & mon, msgfl, mxcons, mxgq2, mxgqal, ncons, nday, ndays, &
         & nexits, ngq3, ngqual, numchm, numcon, numgql, nutfg, nxtmon, &
         & odfp, odqal, osed, osfp, osqal, ounits, oxfg, pdfp, &
         & pdqal, pflag, phfg, phflag, photpm, phval, phvalm, phvfp, &
         & phy, phym, phytfg, pivl, pivlno, plkfg, punit, pyrend, &
         & qalfg, qalgfg, qtyid, rcacix, rcdqfp, rchbfg, rchid, rchno, &
         & rchpfg, rcsqfp, rdfp, rdqal, roc, rocfp, rocm, rodfp, &
         & rodqal, rosed, rosfp, rosqal, roxfg, roxpm, rrfp, rrqal, &
         & rsed, rsfp, rsqal, sdcf1, sdcf2, sdcf3, sdcnc, sdcncm, &
         & sdfg, sedfg, sovol, spafp, spaknd, spivl, spnund, spopno, &
         & spout, sqal, sqdec, sqdfp, sqfp, srovol, ssed, ssedfp, &
         & stfg, tempfg, tempm, timfg, tiqal, tiqalx, toqal, toqfp, &
         & tosfp, tosqal, troqal, troqfp, tw, twat, twfp, unit, &
         & uunits, vol, volfp, vols, yr, maxosv, mxcat, mxcusr, &
         & mxexit
END MODULE hspf_scratch_crhac

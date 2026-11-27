MODULE hspf_scratch_crhgq
   USE hspf_scratch_state, ONLY: &
         & acidfg => s_crhgq_acidfg, addcpm => s_crhgq_addcpm, adfg => s_crhgq_adfg, adfp => s_crhgq_adfp, &
         & adpm => s_crhgq_adpm, adqal => s_crhgq_adqal, alph => s_crhgq_alph, asvec => s_crhgq_asvec, &
         & aux1fg => s_crhgq_aux1fg, aux2fg => s_crhgq_aux2fg, avdep => s_crhgq_avdep, avdfp => &
         s_crhgq_avdfp, &
         & avvel => s_crhgq_avvel, avvfp => s_crhgq_avvfp, bflag => s_crhgq_bflag, bio => s_crhgq_bio, &
         & biofp => s_crhgq_biofp, biom => s_crhgq_biom, biopm => s_crhgq_biopm, bivl => s_crhgq_bivl, &
         & bivlno => s_crhgq_bivlno, bunit => s_crhgq_bunit, byrend => s_crhgq_byrend, c => s_crhgq_c, &
         & ccfp => s_crhgq_ccfp, cfgas => s_crhgq_cfgas, cforea => s_crhgq_cforea, cfpres => s_crhgq_cfpres, &
         & cfsaex => s_crhgq_cfsaex, cinv => s_crhgq_cinv, cld => s_crhgq_cld, cldfg => s_crhgq_cldfg, &
         & cldm => s_crhgq_cldm, cloud => s_crhgq_cloud, concid => s_crhgq_concid, consfg => s_crhgq_consfg, &
         & conv => s_crhgq_conv, datim => s_crhgq_datim, daugfg => s_crhgq_daugfg, day => s_crhgq_day, &
         & dayfg => s_crhgq_dayfg, ddfp => s_crhgq_ddfp, ddqal => s_crhgq_ddqal, del => s_crhgq_del, &
         & delt => s_crhgq_delt, delt60 => s_crhgq_delt60, delth => s_crhgq_delth, delts => s_crhgq_delts, &
         & depscr => s_crhgq_depscr, dopfg => s_crhgq_dopfg, dqal => s_crhgq_dqal, dqfp => s_crhgq_dqfp, &
         & dsfp => s_crhgq_dsfp, dsqal => s_crhgq_dsqal, dum1 => s_crhgq_dum1, dum10 => s_crhgq_dum10, &
         & dum11 => s_crhgq_dum11, dum12 => s_crhgq_dum12, dum13 => s_crhgq_dum13, dum14 => s_crhgq_dum14, &
         & dum15 => s_crhgq_dum15, dum16 => s_crhgq_dum16, dum17 => s_crhgq_dum17, dum18 => s_crhgq_dum18, &
         & dum19 => s_crhgq_dum19, dum2 => s_crhgq_dum2, dum20 => s_crhgq_dum20, dum21 => s_crhgq_dum21, &
         & dum22 => s_crhgq_dum22, dum23 => s_crhgq_dum23, dum24 => s_crhgq_dum24, dum25 => s_crhgq_dum25, &
         & dum26 => s_crhgq_dum26, dum27 => s_crhgq_dum27, dum28 => s_crhgq_dum28, dum29 => s_crhgq_dum29, &
         & dum3 => s_crhgq_dum3, dum30 => s_crhgq_dum30, dum31 => s_crhgq_dum31, dum32 => s_crhgq_dum32, &
         & dum33 => s_crhgq_dum33, dum4 => s_crhgq_dum4, dum5 => s_crhgq_dum5, dum6 => s_crhgq_dum6, &
         & dum7 => s_crhgq_dum7, dum8 => s_crhgq_dum8, dum9 => s_crhgq_dum9, dumgen => s_crhgq_dumgen, &
         & dumrch => s_crhgq_dumrch, dumy => s_crhgq_dumy, dumz => s_crhgq_dumz, ebyrfg => s_crhgq_ebyrfg, &
         & edayfg => s_crhgq_edayfg, elev => s_crhgq_elev, emonfg => s_crhgq_emonfg, eovol => s_crhgq_eovol, &
         & epyrfg => s_crhgq_epyrfg, erovol => s_crhgq_erovol, expred => s_crhgq_expred, exprev => &
         s_crhgq_exprev, &
         & fact1 => s_crhgq_fact1, gamm => s_crhgq_gamm, gdaufg => s_crhgq_gdaufg, genpm => s_crhgq_genpm, &
         & gqacfp => s_crhgq_gqacfp, gqacnm => s_crhgq_gqacnm, gqaddr => s_crhgq_gqaddr, gqaddx => &
         s_crhgq_gqaddx, &
         & gqadep => s_crhgq_gqadep, gqadfg => s_crhgq_gqadfg, gqadpx => s_crhgq_gqadpx, gqadwt => &
         s_crhgq_gqadwt, &
         & gqadwx => s_crhgq_gqadwx, gqaffp => s_crhgq_gqaffp, gqafxm => s_crhgq_gqafxm, gqalfg => &
         s_crhgq_gqalfg, &
         & gqcf1 => s_crhgq_gqcf1, gqcf10 => s_crhgq_gqcf10, gqcf11 => s_crhgq_gqcf11, gqcf2 => &
         s_crhgq_gqcf2, &
         & gqcf3 => s_crhgq_gqcf3, gqcf4 => s_crhgq_gqcf4, gqcf5 => s_crhgq_gqcf5, gqcf6 => s_crhgq_gqcf6, &
         & gqcf7 => s_crhgq_gqcf7, gqcf8 => s_crhgq_gqcf8, gqcf9 => s_crhgq_gqcf9, gqecnt => s_crhgq_gqecnt, &
         & gqfg => s_crhgq_gqfg, gqid => s_crhgq_gqid, gqif1 => s_crhgq_gqif1, gqif1x => s_crhgq_gqif1x, &
         & gqif2 => s_crhgq_gqif2, gqif2x => s_crhgq_gqif2x, gqpm1 => s_crhgq_gqpm1, gqpm2 => s_crhgq_gqpm2, &
         & gqst => s_crhgq_gqst, gqwcnt => s_crhgq_gqwcnt, hr => s_crhgq_hr, hrfg => s_crhgq_hrfg, &
         & htfg => s_crhgq_htfg, hydpm => s_crhgq_hydpm, hydrfg => s_crhgq_hydrfg, idqal => s_crhgq_idqal, &
         & isqal => s_crhgq_isqal, iunits => s_crhgq_iunits, ivl => s_crhgq_ivl, ivl1 => s_crhgq_ivl1, &
         & kcld => s_crhgq_kcld, korea => s_crhgq_korea, lat => s_crhgq_lat, len => s_crhgq_len, &
         & lit => s_crhgq_lit, litfg => s_crhgq_litfg, lkfg => s_crhgq_lkfg, lset => s_crhgq_lset, &
         & messu => s_crhgq_messu, min => s_crhgq_min, mon => s_crhgq_mon, msgfl => s_crhgq_msgfl, &
         & mxgq2 => s_crhgq_mxgq2, mxgqal => s_crhgq_mxgqal, nday => s_crhgq_nday, ndays => s_crhgq_ndays, &
         & nexits => s_crhgq_nexits, ngq3 => s_crhgq_ngq3, ngqual => s_crhgq_ngqual, nutfg => s_crhgq_nutfg, &
         & nxtmon => s_crhgq_nxtmon, odfp => s_crhgq_odfp, odqal => s_crhgq_odqal, osed => s_crhgq_osed, &
         & osfp => s_crhgq_osfp, osqal => s_crhgq_osqal, ounits => s_crhgq_ounits, oxfg => s_crhgq_oxfg, &
         & oxpm1 => s_crhgq_reamfg, oxpm4 => s_crhgq_oxpm4, pdfp => s_crhgq_pdfp, pdqal => s_crhgq_pdqal, &
         & pflag => s_crhgq_pflag, ph => s_crhgq_ph, phfg => s_crhgq_phfg, phflag => s_crhgq_phflag, &
         & photpm => s_crhgq_photpm, phval => s_crhgq_phval, phvalm => s_crhgq_phvalm, phvfp => &
         s_crhgq_phvfp, &
         & phy => s_crhgq_phy, phyfg => s_crhgq_phyfg, phym => s_crhgq_phym, phytfg => s_crhgq_phytfg, &
         & phyto => s_crhgq_phyto, pivl => s_crhgq_pivl, pivlno => s_crhgq_pivlno, plkfg => s_crhgq_plkfg, &
         & prec => s_crhgq_prec, precfp => s_crhgq_precfp, punit => s_crhgq_punit, pyfp => s_crhgq_pyfp, &
         & pyrend => s_crhgq_pyrend, qalfg => s_crhgq_qalfg, qalgfg => s_crhgq_qalgfg, qtyid => &
         s_crhgq_qtyid, &
         & rcdqfp => s_crhgq_rcdqfp, rchbfg => s_crhgq_rchbfg, rchid => s_crhgq_rchid, rchno => &
         s_crhgq_rchno, &
         & rchpfg => s_crhgq_rchpfg, rcsqfp => s_crhgq_rcsqfp, rdfp => s_crhgq_rdfp, rdqal => s_crhgq_rdqal, &
         & reak => s_crhgq_reak, reakt => s_crhgq_reakt, reamfg => s_crhgq_reamfg, roc => s_crhgq_roc, &
         & rocfp => s_crhgq_rocfp, rocm => s_crhgq_rocm, rodfp => s_crhgq_rodfp, rodqal => s_crhgq_rodqal, &
         & rosed => s_crhgq_rosed, rosfp => s_crhgq_rosfp, rosqal => s_crhgq_rosqal, roxfg => s_crhgq_roxfg, &
         & roxpm => s_crhgq_roxpm, rrfp => s_crhgq_rrfp, rrqal => s_crhgq_rrqal, rsed => s_crhgq_rsed, &
         & rsfp => s_crhgq_rsfp, rsqal => s_crhgq_rsqal, safp => s_crhgq_safp, sarea => s_crhgq_sarea, &
         & sdcf1 => s_crhgq_sdcf1, sdcf2 => s_crhgq_sdcf2, sdcf3 => s_crhgq_sdcf3, sdcnc => s_crhgq_sdcnc, &
         & sdcncm => s_crhgq_sdcncm, sdfg => s_crhgq_sdfg, sedfg => s_crhgq_sedfg, sovol => s_crhgq_sovol, &
         & spafp => s_crhgq_spafp, spaknd => s_crhgq_spaknd, spivl => s_crhgq_spivl, spnund => &
         s_crhgq_spnund, &
         & spopno => s_crhgq_spopno, spout => s_crhgq_spout, sqal => s_crhgq_sqal, sqdec => s_crhgq_sqdec, &
         & sqdfp => s_crhgq_sqdfp, sqfp => s_crhgq_sqfp, srovol => s_crhgq_srovol, ssed => s_crhgq_ssed, &
         & ssedfp => s_crhgq_ssedfp, stcor => s_crhgq_stcor, stfg => s_crhgq_stfg, tcginv => s_crhgq_tcginv, &
         & tempfg => s_crhgq_tempfg, tempm => s_crhgq_tempm, timfg => s_crhgq_timfg, tiqal => s_crhgq_tiqal, &
         & tiqalx => s_crhgq_tiqalx, toqal => s_crhgq_toqal, toqfp => s_crhgq_toqfp, tosfp => s_crhgq_tosfp, &
         & tosqal => s_crhgq_tosqal, troqal => s_crhgq_troqal, troqfp => s_crhgq_troqfp, tw => s_crhgq_tw, &
         & twat => s_crhgq_twat, twfp => s_crhgq_twfp, unit => s_crhgq_unit, uunits => s_crhgq_uunits, &
         & vol => s_crhgq_vol, vols => s_crhgq_vols, wdfp => s_crhgq_wdfp, wind => s_crhgq_wind, &
         & yr => s_crhgq_yr, maxosv, mxcat, mxcusr, &
         & mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & acidfg, addcpm, adfg, adfp, adpm, adqal, alph, asvec, &
         & aux1fg, aux2fg, avdep, avdfp, avvel, avvfp, bflag, bio, &
         & biofp, biom, biopm, bivl, bivlno, bunit, byrend, c, &
         & ccfp, cfgas, cforea, cfpres, cfsaex, cinv, cld, cldfg, &
         & cldm, cloud, concid, consfg, conv, datim, daugfg, day, &
         & dayfg, ddfp, ddqal, del, delt, delt60, delth, delts, &
         & depscr, dopfg, dqal, dqfp, dsfp, dsqal, dum1, dum10, &
         & dum11, dum12, dum13, dum14, dum15, dum16, dum17, dum18, &
         & dum19, dum2, dum20, dum21, dum22, dum23, dum24, dum25, &
         & dum26, dum27, dum28, dum29, dum3, dum30, dum31, dum32, &
         & dum33, dum4, dum5, dum6, dum7, dum8, dum9, dumgen, &
         & dumrch, dumy, dumz, ebyrfg, edayfg, elev, emonfg, eovol, &
         & epyrfg, erovol, expred, exprev, fact1, gamm, gdaufg, genpm, &
         & gqacfp, gqacnm, gqaddr, gqaddx, gqadep, gqadfg, gqadpx, gqadwt, &
         & gqadwx, gqaffp, gqafxm, gqalfg, gqcf1, gqcf10, gqcf11, gqcf2, &
         & gqcf3, gqcf4, gqcf5, gqcf6, gqcf7, gqcf8, gqcf9, gqecnt, &
         & gqfg, gqid, gqif1, gqif1x, gqif2, gqif2x, gqpm1, gqpm2, &
         & gqst, gqwcnt, hr, hrfg, htfg, hydpm, hydrfg, idqal, &
         & isqal, iunits, ivl, ivl1, kcld, korea, lat, len, &
         & lit, litfg, lkfg, lset, messu, min, mon, msgfl, &
         & mxgq2, mxgqal, nday, ndays, nexits, ngq3, ngqual, nutfg, &
         & nxtmon, odfp, odqal, osed, osfp, osqal, ounits, oxfg, &
         & oxpm1, oxpm4, pdfp, pdqal, pflag, ph, phfg, phflag, &
         & photpm, phval, phvalm, phvfp, phy, phyfg, phym, phytfg, &
         & phyto, pivl, pivlno, plkfg, prec, precfp, punit, pyfp, &
         & pyrend, qalfg, qalgfg, qtyid, rcdqfp, rchbfg, rchid, rchno, &
         & rchpfg, rcsqfp, rdfp, rdqal, reak, reakt, reamfg, roc, &
         & rocfp, rocm, rodfp, rodqal, rosed, rosfp, rosqal, roxfg, &
         & roxpm, rrfp, rrqal, rsed, rsfp, rsqal, safp, sarea, &
         & sdcf1, sdcf2, sdcf3, sdcnc, sdcncm, sdfg, sedfg, sovol, &
         & spafp, spaknd, spivl, spnund, spopno, spout, sqal, sqdec, &
         & sqdfp, sqfp, srovol, ssed, ssedfp, stcor, stfg, tcginv, &
         & tempfg, tempm, timfg, tiqal, tiqalx, toqal, toqfp, tosfp, &
         & tosqal, troqal, troqfp, tw, twat, twfp, unit, uunits, &
         & vol, vols, wdfp, wind, yr, maxosv, mxcat, mxcusr, &
         & mxexit
END MODULE hspf_scratch_crhgq

MODULE hspf_scratch_crhgq_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CRHGQ_STORAGE.INC'
END MODULE hspf_scratch_crhgq_storage

MODULE hspf_scratch_crhgq
   USE hspf_scratch_crhgq_storage, ONLY: &
         addcpm => s_crhgq_addcpm, adfp => s_crhgq_adfp, adpm => s_crhgq_adpm, adqal => s_crhgq_adqal, &
         alph => s_crhgq_alph, aux1fg => s_crhgq_aux1fg, aux2fg => s_crhgq_aux2fg, avdep => s_crhgq_avdep, &
         avdfp => s_crhgq_avdfp, avvel => s_crhgq_avvel, avvfp => s_crhgq_avvfp, bflag => s_crhgq_bflag, &
         bio => s_crhgq_bio, biofp => s_crhgq_biofp, biom => s_crhgq_biom, biopm => s_crhgq_biopm, c => s_crhgq_c, &
         ccfp => s_crhgq_ccfp, cfgas => s_crhgq_cfgas, cforea => s_crhgq_cforea, cfpres => s_crhgq_cfpres, &
         cfsaex => s_crhgq_cfsaex, cinv => s_crhgq_cinv, cld => s_crhgq_cld, cldfg => s_crhgq_cldfg, &
         cldm => s_crhgq_cldm, cloud => s_crhgq_cloud, concid => s_crhgq_concid, conv => s_crhgq_conv, &
         datim => s_crhgq_datim, daugfg => s_crhgq_daugfg, day => s_crhgq_day, dayfg => s_crhgq_dayfg, &
         ddfp => s_crhgq_ddfp, ddqal => s_crhgq_ddqal, del => s_crhgq_del, delt => s_crhgq_delt, &
         delt60 => s_crhgq_delt60, delth => s_crhgq_delth, delts => s_crhgq_delts, depscr => s_crhgq_depscr, &
         dopfg => s_crhgq_dopfg, dqal => s_crhgq_dqal, dqfp => s_crhgq_dqfp, dsfp => s_crhgq_dsfp, &
         dsqal => s_crhgq_dsqal, elev => s_crhgq_elev, emonfg => s_crhgq_emonfg, eovol => s_crhgq_eovol, &
         erovol => s_crhgq_erovol, expred => s_crhgq_expred, exprev => s_crhgq_exprev, fact1 => s_crhgq_fact1, &
         gamm => s_crhgq_gamm, gdaufg => s_crhgq_gdaufg, genpm => s_crhgq_genpm, gqacfp => s_crhgq_gqacfp, &
         gqacnm => s_crhgq_gqacnm, gqaddr => s_crhgq_gqaddr, gqaddx => s_crhgq_gqaddx, gqadep => s_crhgq_gqadep, &
         gqadfg => s_crhgq_gqadfg, gqadpx => s_crhgq_gqadpx, gqadwt => s_crhgq_gqadwt, gqadwx => s_crhgq_gqadwx, &
         gqaffp => s_crhgq_gqaffp, gqafxm => s_crhgq_gqafxm, gqalfg => s_crhgq_gqalfg, gqcf1 => s_crhgq_gqcf1, &
         gqcf10 => s_crhgq_gqcf10, gqcf11 => s_crhgq_gqcf11, gqcf2 => s_crhgq_gqcf2, gqcf3 => s_crhgq_gqcf3, &
         gqcf4 => s_crhgq_gqcf4, gqcf5 => s_crhgq_gqcf5, gqcf6 => s_crhgq_gqcf6, gqcf7 => s_crhgq_gqcf7, &
         gqcf8 => s_crhgq_gqcf8, gqcf9 => s_crhgq_gqcf9, gqecnt => s_crhgq_gqecnt, gqfg => s_crhgq_gqfg, &
         gqid => s_crhgq_gqid, gqif1 => s_crhgq_gqif1, gqif1x => s_crhgq_gqif1x, gqif2 => s_crhgq_gqif2, &
         gqif2x => s_crhgq_gqif2x, gqpm1 => s_crhgq_gqpm1, gqpm2 => s_crhgq_gqpm2, gqst => s_crhgq_gqst, &
         gqwcnt => s_crhgq_gqwcnt, hr => s_crhgq_hr, htfg => s_crhgq_htfg, hydpm => s_crhgq_hydpm, &
         hydrfg => s_crhgq_hydrfg, idqal => s_crhgq_idqal, isqal => s_crhgq_isqal, ivl1 => s_crhgq_ivl1, &
         kcld => s_crhgq_kcld, korea => s_crhgq_korea, lat => s_crhgq_lat, len => s_crhgq_len, lit => s_crhgq_lit, &
         litfg => s_crhgq_litfg, lkfg => s_crhgq_lkfg, lset => s_crhgq_lset, messu => s_crhgq_messu, &
         mon => s_crhgq_mon, msgfl => s_crhgq_msgfl, mxgq2 => s_crhgq_mxgq2, mxgqal => s_crhgq_mxgqal, &
         nday => s_crhgq_nday, ndays => s_crhgq_ndays, nexits => s_crhgq_nexits, ngq3 => s_crhgq_ngq3, &
         ngqual => s_crhgq_ngqual, nxtmon => s_crhgq_nxtmon, odfp => s_crhgq_odfp, odqal => s_crhgq_odqal, &
         osed => s_crhgq_osed, osfp => s_crhgq_osfp, osqal => s_crhgq_osqal, oxpm1 => s_crhgq_reamfg, &
         oxpm4 => s_crhgq_oxpm4, pdfp => s_crhgq_pdfp, pdqal => s_crhgq_pdqal, pflag => s_crhgq_pflag, &
         ph => s_crhgq_ph, phfg => s_crhgq_phfg, phflag => s_crhgq_phflag, photpm => s_crhgq_photpm, &
         phval => s_crhgq_phval, phvalm => s_crhgq_phvalm, phvfp => s_crhgq_phvfp, phy => s_crhgq_phy, &
         phyfg => s_crhgq_phyfg, phym => s_crhgq_phym, phytfg => s_crhgq_phytfg, phyto => s_crhgq_phyto, &
         pivl => s_crhgq_pivl, plkfg => s_crhgq_plkfg, prec => s_crhgq_prec, precfp => s_crhgq_precfp, &
         pyfp => s_crhgq_pyfp, pyrend => s_crhgq_pyrend, qalfg => s_crhgq_qalfg, qalgfg => s_crhgq_qalgfg, &
         qtyid => s_crhgq_qtyid, rcdqfp => s_crhgq_rcdqfp, rchno => s_crhgq_rchno, rcsqfp => s_crhgq_rcsqfp, &
         rdfp => s_crhgq_rdfp, rdqal => s_crhgq_rdqal, reak => s_crhgq_reak, reakt => s_crhgq_reakt, &
         reamfg => s_crhgq_reamfg, roc => s_crhgq_roc, rocfp => s_crhgq_rocfp, rocm => s_crhgq_rocm, &
         rodfp => s_crhgq_rodfp, rodqal => s_crhgq_rodqal, rosed => s_crhgq_rosed, rosfp => s_crhgq_rosfp, &
         rosqal => s_crhgq_rosqal, roxfg => s_crhgq_roxfg, roxpm => s_crhgq_roxpm, rrfp => s_crhgq_rrfp, &
         rrqal => s_crhgq_rrqal, rsed => s_crhgq_rsed, rsfp => s_crhgq_rsfp, rsqal => s_crhgq_rsqal, &
         safp => s_crhgq_safp, sarea => s_crhgq_sarea, sdcnc => s_crhgq_sdcnc, sdcncm => s_crhgq_sdcncm, &
         sdfg => s_crhgq_sdfg, sedfg => s_crhgq_sedfg, sovol => s_crhgq_sovol, sqal => s_crhgq_sqal, &
         sqdec => s_crhgq_sqdec, sqdfp => s_crhgq_sqdfp, sqfp => s_crhgq_sqfp, srovol => s_crhgq_srovol, &
         ssed => s_crhgq_ssed, ssedfp => s_crhgq_ssedfp, stcor => s_crhgq_stcor, tcginv => s_crhgq_tcginv, &
         tempfg => s_crhgq_tempfg, tempm => s_crhgq_tempm, tiqal => s_crhgq_tiqal, tiqalx => s_crhgq_tiqalx, &
         toqal => s_crhgq_toqal, tosfp => s_crhgq_tosfp, tosqal => s_crhgq_tosqal, troqal => s_crhgq_troqal, &
         troqfp => s_crhgq_troqfp, tw => s_crhgq_tw, twat => s_crhgq_twat, twfp => s_crhgq_twfp, &
         uunits => s_crhgq_uunits, vol => s_crhgq_vol, vols => s_crhgq_vols, wdfp => s_crhgq_wdfp, &
         wind => s_crhgq_wind
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         addcpm, adfp, adpm, adqal, alph, aux1fg, aux2fg, avdep, avdfp, avvel, avvfp, bflag, bio, &
         biofp, biom, &
         biopm, c, ccfp, cfgas, cforea, cfpres, cfsaex, cinv, cld, cldfg, cldm, cloud, concid, &
         conv, datim, daugfg, &
         day, dayfg, ddfp, ddqal, del, delt, delt60, delth, delts, depscr, dopfg, dqal, dqfp, &
         dsfp, dsqal, elev, &
         emonfg, eovol, erovol, expred, exprev, fact1, gamm, gdaufg, genpm, gqacfp, gqacnm, &
         gqaddr, gqaddx, gqadep, &
         gqadfg, gqadpx, gqadwt, gqadwx, gqaffp, gqafxm, gqalfg, gqcf1, gqcf10, gqcf11, gqcf2, &
         gqcf3, gqcf4, gqcf5, &
         gqcf6, gqcf7, gqcf8, gqcf9, gqecnt, gqfg, gqid, gqif1, gqif1x, gqif2, gqif2x, gqpm1, &
         gqpm2, gqst, gqwcnt, &
         hr, htfg, hydpm, hydrfg, idqal, isqal, ivl1, kcld, korea, lat, len, lit, litfg, lkfg, &
         lset, messu, mon, &
         msgfl, mxgq2, mxgqal, nday, ndays, nexits, ngq3, ngqual, nxtmon, odfp, odqal, osed, osfp&
         , osqal, oxpm1, &
         oxpm4, pdfp, pdqal, pflag, ph, phfg, phflag, photpm, phval, phvalm, phvfp, phy, phyfg, &
         phym, phytfg, phyto, &
         pivl, plkfg, prec, precfp, pyfp, pyrend, qalfg, qalgfg, qtyid, rcdqfp, rchno, rcsqfp, &
         rdfp, rdqal, reak, &
         reakt, reamfg, roc, rocfp, rocm, rodfp, rodqal, rosed, rosfp, rosqal, roxfg, roxpm, rrfp&
         , rrqal, rsed, &
         rsfp, rsqal, safp, sarea, sdcnc, sdcncm, sdfg, sedfg, sovol, sqal, sqdec, sqdfp, sqfp, &
         srovol, ssed, &
         ssedfp, stcor, tcginv, tempfg, tempm, tiqal, tiqalx, toqal, tosfp, tosqal, troqal, &
         troqfp, tw, twat, twfp, &
         uunits, vol, vols, wdfp, wind
END MODULE hspf_scratch_crhgq

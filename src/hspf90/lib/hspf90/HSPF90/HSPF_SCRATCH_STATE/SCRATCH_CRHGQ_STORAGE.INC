   ! CRHGQ.INC
   INTEGER :: s_crhgq_mxgqal, s_crhgq_mxgq2
   PARAMETER(s_crhgq_mxgqal=7)
   PARAMETER(s_crhgq_mxgq2=14)
   INTEGER :: s_crhgq_hydrfg, s_crhgq_adfg, s_crhgq_consfg, s_crhgq_htfg, s_crhgq_sedfg, &
         s_crhgq_gqfg, s_crhgq_oxfg, s_crhgq_nutfg, s_crhgq_plkfg, s_crhgq_phfg, s_crhgq_acidfg, &
         s_crhgq_dumz(2), s_crhgq_pflag(11), s_crhgq_bflag(11), s_crhgq_dumy(1), s_crhgq_pivl, &
         s_crhgq_bivl, s_crhgq_pyrend, s_crhgq_byrend, s_crhgq_rchpfg, s_crhgq_rchbfg, &
         s_crhgq_uunits, s_crhgq_iunits, s_crhgq_ounits, s_crhgq_punit(2), s_crhgq_bunit(2), &
         s_crhgq_messu, s_crhgq_msgfl, s_crhgq_rchno, s_crhgq_rchid(5), s_crhgq_nday(12), &
         s_crhgq_ndays, s_crhgq_lkfg, s_crhgq_nexits, s_crhgq_hrfg, s_crhgq_dayfg, s_crhgq_stfg, &
         s_crhgq_edayfg, s_crhgq_emonfg, s_crhgq_epyrfg, s_crhgq_ebyrfg, s_crhgq_yr, s_crhgq_mon, &
         s_crhgq_day, s_crhgq_hr, s_crhgq_min, s_crhgq_ivl, s_crhgq_ivl1, s_crhgq_pivlno, &
         s_crhgq_bivlno, s_crhgq_nxtmon, s_crhgq_spafp, s_crhgq_spaknd, s_crhgq_spivl, &
         s_crhgq_spopno, s_crhgq_spout, s_crhgq_spnund, s_crhgq_dumgen(13), s_crhgq_precfp, &
         s_crhgq_aux1fg, s_crhgq_aux2fg, s_crhgq_avdfp, s_crhgq_safp, s_crhgq_avvfp, s_crhgq_ccfp, &
         s_crhgq_wdfp, s_crhgq_twfp, s_crhgq_ssedfp(4), s_crhgq_gqif1x(s_crhgq_mxgqal), &
         s_crhgq_rcdqfp(s_crhgq_mxgqal), s_crhgq_gqif2x(3, s_crhgq_mxgqal), s_crhgq_rcsqfp(4, &
         s_crhgq_mxgqal), s_crhgq_tiqalx(s_crhgq_mxgqal), s_crhgq_phvfp, s_crhgq_rocfp, &
         s_crhgq_biofp(s_crhgq_mxgqal), s_crhgq_gqaffp(s_crhgq_mxgqal), s_crhgq_gqacfp(&
         s_crhgq_mxgqal), &
         s_crhgq_ngqual, s_crhgq_tempfg, s_crhgq_phflag, s_crhgq_roxfg, &
         s_crhgq_cldfg, s_crhgq_sdfg, s_crhgq_phytfg, s_crhgq_lat, s_crhgq_gqadfg(s_crhgq_mxgq2), &
         s_crhgq_gqpm2(7, s_crhgq_mxgqal), s_crhgq_daugfg(s_crhgq_mxgqal), s_crhgq_gdaufg(6), &
         s_crhgq_qalfg(7, s_crhgq_mxgqal), s_crhgq_qalgfg(s_crhgq_mxgqal), s_crhgq_gqalfg(7), &
         s_crhgq_ngq3, s_crhgq_litfg, s_crhgq_lset, s_crhgq_gqecnt(8), s_crhgq_gqwcnt(&
         s_crhgq_mxgqal), s_crhgq_dqfp(s_crhgq_mxgqal), s_crhgq_sqfp(6, s_crhgq_mxgqal), &
         s_crhgq_rdfp(s_crhgq_mxgqal), s_crhgq_rsfp(12, s_crhgq_mxgqal)
   INTEGER :: s_crhgq_rrfp(s_crhgq_mxgqal), s_crhgq_pdfp(s_crhgq_mxgqal), s_crhgq_ddfp(7, &
         s_crhgq_mxgqal), s_crhgq_rodfp(s_crhgq_mxgqal), s_crhgq_dsfp(4, s_crhgq_mxgqal), &
         s_crhgq_rosfp(4, s_crhgq_mxgqal), s_crhgq_troqfp(s_crhgq_mxgqal), s_crhgq_sqdfp(7, &
         s_crhgq_mxgqal), s_crhgq_adfp(7, s_crhgq_mxgqal), s_crhgq_odfp(mxexit, s_crhgq_mxgqal), &
         s_crhgq_osfp(mxexit, 3, s_crhgq_mxgqal), s_crhgq_tosfp(mxexit, s_crhgq_mxgqal), &
         s_crhgq_toqfp(mxexit, s_crhgq_mxgqal), s_crhgq_gqaddx(s_crhgq_mxgqal), s_crhgq_gqadwx(&
         s_crhgq_mxgqal), s_crhgq_gqadpx(s_crhgq_mxgqal), s_crhgq_reamfg, s_crhgq_dopfg, &
         s_crhgq_phyfg, s_crhgq_pyfp
   REAL :: s_crhgq_delt, s_crhgq_delt60, s_crhgq_delts, s_crhgq_prec, s_crhgq_delth, &
         s_crhgq_len, s_crhgq_stcor, s_crhgq_avdep, s_crhgq_sarea, s_crhgq_avvel, s_crhgq_srovol, &
         s_crhgq_erovol, s_crhgq_sovol(MXEXIT), s_crhgq_eovol(MXEXIT), s_crhgq_cloud, s_crhgq_wind, &
         s_crhgq_elev, s_crhgq_cfsaex, s_crhgq_cfpres, s_crhgq_tw, s_crhgq_rsed(10), &
         s_crhgq_ssed(4), &
         s_crhgq_sdcf1(4, 5), s_crhgq_sdcf2(4, 5), s_crhgq_sdcf3(MXEXIT, 4, 5), &
         s_crhgq_gqif1(s_crhgq_mxgqal, 5), s_crhgq_gqif2(4, s_crhgq_mxgqal, 5), &
         s_crhgq_tiqal(s_crhgq_mxgqal), &
         s_crhgq_phval, s_crhgq_roc, s_crhgq_bio(s_crhgq_mxgqal), s_crhgq_gqid(5, s_crhgq_mxgqal), &
         s_crhgq_qtyid(2, s_crhgq_mxgqal), s_crhgq_concid(s_crhgq_mxgqal), s_crhgq_conv(&
         s_crhgq_mxgqal), &
         s_crhgq_cinv(s_crhgq_mxgqal), s_crhgq_gqafxm(12, s_crhgq_mxgqal), &
         s_crhgq_gqacnm(12, s_crhgq_mxgqal), s_crhgq_tempm(12), s_crhgq_phvalm(12), &
         s_crhgq_hydpm(4, s_crhgq_mxgqal), &
         s_crhgq_rocm(12), s_crhgq_roxpm(2, s_crhgq_mxgqal), s_crhgq_sdcncm(12), &
         s_crhgq_phym(12), s_crhgq_cldm(12), s_crhgq_alph(18), s_crhgq_gamm(18), s_crhgq_del(18), &
         s_crhgq_lit(18, 4), s_crhgq_photpm(20, s_crhgq_mxgqal), s_crhgq_fact1, s_crhgq_kcld(18), &
         s_crhgq_cfgas(s_crhgq_mxgqal), s_crhgq_biom(12, s_crhgq_mxgqal), s_crhgq_biopm(2, &
         s_crhgq_mxgqal), s_crhgq_genpm(2, s_crhgq_mxgqal), s_crhgq_c(s_crhgq_mxgqal, &
         s_crhgq_mxgqal, 6), s_crhgq_adpm(6, 3, s_crhgq_mxgqal), s_crhgq_addcpm(4, s_crhgq_mxgqal), &
         s_crhgq_twat, s_crhgq_phy, s_crhgq_sdcnc, s_crhgq_cld, s_crhgq_dqal(s_crhgq_mxgqal), &
         s_crhgq_sqal(6, s_crhgq_mxgqal), s_crhgq_rdqal(s_crhgq_mxgqal), s_crhgq_rsqal(12, &
         s_crhgq_mxgqal), s_crhgq_rrqal(s_crhgq_mxgqal), s_crhgq_gqcf1(s_crhgq_mxgqal, 5), &
         s_crhgq_gqcf2(7, s_crhgq_mxgqal, 5)
   REAL :: s_crhgq_gqcf3(s_crhgq_mxgqal, 5), s_crhgq_gqcf4(4, s_crhgq_mxgqal, 5), &
         s_crhgq_gqcf5(4, s_crhgq_mxgqal, 5), s_crhgq_troqal(s_crhgq_mxgqal), s_crhgq_gqcf6(7, &
         s_crhgq_mxgqal, 5), s_crhgq_gqcf7(7, s_crhgq_mxgqal, 5), s_crhgq_gqcf8(mxexit, &
         s_crhgq_mxgqal, 5), s_crhgq_gqcf9(mxexit, 3, s_crhgq_mxgqal, 5), s_crhgq_tosqal(mxexit, &
         s_crhgq_mxgqal), s_crhgq_toqal(mxexit, s_crhgq_mxgqal), s_crhgq_gqcf10(s_crhgq_mxgqal, 5), &
         s_crhgq_gqcf11(s_crhgq_mxgqal, 5), s_crhgq_gqadep(s_crhgq_mxgqal), s_crhgq_cforea, &
         s_crhgq_reakt, s_crhgq_tcginv, s_crhgq_reak, s_crhgq_expred, s_crhgq_exprev, &
         s_crhgq_korea, &
         s_crhgq_phyto, s_crhgq_ph
   REAL(KIND=REAL64) :: s_crhgq_vol, s_crhgq_vols, s_crhgq_gqst(s_crhgq_mxgqal, 5)
   INTEGER :: s_crhgq_dum1(505), s_crhgq_dum2(207), s_crhgq_dum3(1523), s_crhgq_dum4(505), &
         s_crhgq_dum5(1004), s_crhgq_dum6(14), s_crhgq_dum7(712), s_crhgq_dum8(2), &
         s_crhgq_dum9(709), &
         s_crhgq_dum10(2), s_crhgq_dum11(8084), s_crhgq_dum12(1097), s_crhgq_dum13(2), &
         s_crhgq_dum14(4), s_crhgq_dum15(2), s_crhgq_dum16(5), s_crhgq_dum17, s_crhgq_dum18(27), &
         s_crhgq_dum19(230), s_crhgq_dum20, s_crhgq_dum21(181), s_crhgq_dum22(14), &
         s_crhgq_dum23(4), s_crhgq_dum24(8), s_crhgq_dum25(20), s_crhgq_dum26(23), &
         s_crhgq_dum27(4), s_crhgq_dum28(6), &
         s_crhgq_dum29(29), s_crhgq_dum30(1319), s_crhgq_dum31(229), s_crhgq_dum32(33), &
         s_crhgq_dum33(670), s_crhgq_dumrch(32089)
   INTEGER :: s_crhgq_asvec(11), s_crhgq_unit(7), s_crhgq_timfg(6), s_crhgq_datim(5), &
         s_crhgq_gqpm1(8)
   REAL :: s_crhgq_depscr(4), s_crhgq_rosed(4), s_crhgq_osed(mxexit, 4), s_crhgq_idqal(&
         s_crhgq_mxgqal), s_crhgq_isqal(4, s_crhgq_mxgqal), s_crhgq_pdqal(s_crhgq_mxgqal), &
         s_crhgq_ddqal(7, s_crhgq_mxgqal), s_crhgq_rodqal(s_crhgq_mxgqal), s_crhgq_dsqal(4, &
         s_crhgq_mxgqal), s_crhgq_rosqal(4, s_crhgq_mxgqal), s_crhgq_sqdec(7, s_crhgq_mxgqal), &
         s_crhgq_adqal(7, s_crhgq_mxgqal), s_crhgq_odqal(mxexit, s_crhgq_mxgqal), s_crhgq_osqal(&
         mxexit, 3, s_crhgq_mxgqal), s_crhgq_gqaddr(s_crhgq_mxgqal), &
         s_crhgq_gqadwt(s_crhgq_mxgqal), s_crhgq_oxpm4(4)

   PUBLIC :: &
         s_crhgq_mxgqal, s_crhgq_mxgq2, s_crhgq_hydrfg, s_crhgq_htfg, s_crhgq_sedfg, s_crhgq_gqfg, s_crhgq_plkfg, &
         s_crhgq_phfg, s_crhgq_pflag, s_crhgq_bflag, s_crhgq_pivl, s_crhgq_pyrend, s_crhgq_uunits, s_crhgq_messu, &
         s_crhgq_msgfl, s_crhgq_rchno, s_crhgq_nday, s_crhgq_ndays, s_crhgq_lkfg, s_crhgq_nexits, s_crhgq_dayfg, &
         s_crhgq_emonfg, s_crhgq_mon, s_crhgq_day, s_crhgq_hr, s_crhgq_ivl1, s_crhgq_nxtmon, s_crhgq_precfp, &
         s_crhgq_aux1fg, s_crhgq_aux2fg, s_crhgq_avdfp, s_crhgq_safp, s_crhgq_avvfp, s_crhgq_ccfp, s_crhgq_wdfp, &
         s_crhgq_twfp, s_crhgq_ssedfp, s_crhgq_gqif1x, s_crhgq_rcdqfp, s_crhgq_gqif2x, s_crhgq_rcsqfp, &
         s_crhgq_tiqalx, s_crhgq_phvfp, s_crhgq_rocfp, s_crhgq_biofp, s_crhgq_gqaffp, s_crhgq_gqacfp, &
         s_crhgq_ngqual, s_crhgq_tempfg, s_crhgq_phflag, s_crhgq_roxfg, s_crhgq_cldfg, s_crhgq_sdfg, &
         s_crhgq_phytfg, s_crhgq_lat, s_crhgq_gqadfg, s_crhgq_gqpm2, s_crhgq_daugfg, s_crhgq_gdaufg, s_crhgq_qalfg, &
         s_crhgq_qalgfg, s_crhgq_gqalfg, s_crhgq_ngq3, s_crhgq_litfg, s_crhgq_lset, s_crhgq_gqecnt, s_crhgq_gqwcnt, &
         s_crhgq_dqfp, s_crhgq_sqfp, s_crhgq_rdfp, s_crhgq_rsfp, s_crhgq_rrfp, s_crhgq_pdfp, s_crhgq_ddfp, &
         s_crhgq_rodfp, s_crhgq_dsfp, s_crhgq_rosfp, s_crhgq_troqfp, s_crhgq_sqdfp, s_crhgq_adfp, s_crhgq_odfp, &
         s_crhgq_osfp, s_crhgq_tosfp, s_crhgq_gqaddx, s_crhgq_gqadwx, s_crhgq_gqadpx, s_crhgq_reamfg, &
         s_crhgq_dopfg, s_crhgq_phyfg, s_crhgq_pyfp, s_crhgq_delt, s_crhgq_delt60, s_crhgq_delts, s_crhgq_prec, &
         s_crhgq_delth, s_crhgq_len, s_crhgq_stcor, s_crhgq_avdep, s_crhgq_sarea, s_crhgq_avvel, s_crhgq_srovol, &
         s_crhgq_erovol, s_crhgq_sovol, s_crhgq_eovol, s_crhgq_cloud, s_crhgq_wind, s_crhgq_elev, s_crhgq_cfsaex, &
         s_crhgq_cfpres, s_crhgq_tw, s_crhgq_rsed, s_crhgq_ssed, s_crhgq_gqif1, s_crhgq_gqif2, s_crhgq_tiqal, &
         s_crhgq_phval, s_crhgq_roc, s_crhgq_bio, s_crhgq_gqid, s_crhgq_qtyid, s_crhgq_concid, s_crhgq_conv, &
         s_crhgq_cinv, s_crhgq_gqafxm, s_crhgq_gqacnm, s_crhgq_tempm, s_crhgq_phvalm, s_crhgq_hydpm, s_crhgq_rocm, &
         s_crhgq_roxpm, s_crhgq_sdcncm, s_crhgq_phym, s_crhgq_cldm, s_crhgq_alph, s_crhgq_gamm, s_crhgq_del, &
         s_crhgq_lit, s_crhgq_photpm, s_crhgq_fact1, s_crhgq_kcld, s_crhgq_cfgas, s_crhgq_biom, s_crhgq_biopm, &
         s_crhgq_genpm, s_crhgq_c, s_crhgq_adpm, s_crhgq_addcpm, s_crhgq_twat, s_crhgq_phy, s_crhgq_sdcnc, &
         s_crhgq_cld, s_crhgq_dqal, s_crhgq_sqal, s_crhgq_rdqal, s_crhgq_rsqal, s_crhgq_rrqal, s_crhgq_gqcf1, &
         s_crhgq_gqcf2, s_crhgq_gqcf3, s_crhgq_gqcf4, s_crhgq_gqcf5, s_crhgq_troqal, s_crhgq_gqcf6, s_crhgq_gqcf7, &
         s_crhgq_gqcf8, s_crhgq_gqcf9, s_crhgq_tosqal, s_crhgq_toqal, s_crhgq_gqcf10, s_crhgq_gqcf11, &
         s_crhgq_gqadep, s_crhgq_cforea, s_crhgq_reakt, s_crhgq_tcginv, s_crhgq_reak, s_crhgq_expred, &
         s_crhgq_exprev, s_crhgq_korea, s_crhgq_phyto, s_crhgq_ph, s_crhgq_vol, s_crhgq_vols, s_crhgq_gqst, &
         s_crhgq_datim, s_crhgq_gqpm1, s_crhgq_depscr, s_crhgq_rosed, s_crhgq_osed, s_crhgq_idqal, s_crhgq_isqal, &
         s_crhgq_pdqal, s_crhgq_ddqal, s_crhgq_rodqal, s_crhgq_dsqal, s_crhgq_rosqal, s_crhgq_sqdec, s_crhgq_adqal, &
         s_crhgq_odqal, s_crhgq_osqal, s_crhgq_gqaddr, s_crhgq_gqadwt, s_crhgq_oxpm4

   EQUIVALENCE &
         (s_crhgq_hydrfg, hspf_scratch_storage(1)), (s_crhgq_adfg, hspf_scratch_storage(2)), &
         (s_crhgq_consfg, hspf_scratch_storage(3)), (s_crhgq_htfg, hspf_scratch_storage(4)), &
         (s_crhgq_sedfg, hspf_scratch_storage(5)), (s_crhgq_gqfg, hspf_scratch_storage(6)), &
         (s_crhgq_oxfg, hspf_scratch_storage(7)), (s_crhgq_nutfg, hspf_scratch_storage(8)), &
         (s_crhgq_plkfg, hspf_scratch_storage(9)), (s_crhgq_phfg, hspf_scratch_storage(10)), &
         (s_crhgq_acidfg, hspf_scratch_storage(11)), (s_crhgq_dumz, hspf_scratch_storage(12)), &
         (s_crhgq_pflag, hspf_scratch_storage(14)), (s_crhgq_bflag, hspf_scratch_storage(25)), &
         (s_crhgq_dumy, hspf_scratch_storage(36)), (s_crhgq_pivl, hspf_scratch_storage(37)), &
         (s_crhgq_bivl, hspf_scratch_storage(38)), (s_crhgq_pyrend, hspf_scratch_storage(39)), &
         (s_crhgq_byrend, hspf_scratch_storage(40)), (s_crhgq_rchpfg, hspf_scratch_storage(41)), &
         (s_crhgq_rchbfg, hspf_scratch_storage(42)), (s_crhgq_uunits, hspf_scratch_storage(43)), &
         (s_crhgq_iunits, hspf_scratch_storage(44)), (s_crhgq_ounits, hspf_scratch_storage(45)), &
         (s_crhgq_punit, hspf_scratch_storage(46)), (s_crhgq_bunit, hspf_scratch_storage(48)), &
         (s_crhgq_messu, hspf_scratch_storage(50)), (s_crhgq_msgfl, hspf_scratch_storage(51)), &
         (s_crhgq_rchno, hspf_scratch_storage(52)), (s_crhgq_rchid, hspf_scratch_storage(53)), &
         (s_crhgq_delt, hspf_scratch_storage(58)), (s_crhgq_delt60, hspf_scratch_storage(59)), &
         (s_crhgq_delts, hspf_scratch_storage(60)), (s_crhgq_nday, hspf_scratch_storage(61)), &
         (s_crhgq_ndays, hspf_scratch_storage(73)), (s_crhgq_lkfg, hspf_scratch_storage(74)), &
         (s_crhgq_nexits, hspf_scratch_storage(75)), (s_crhgq_hrfg, hspf_scratch_storage(76)), &
         (s_crhgq_dayfg, hspf_scratch_storage(77)), (s_crhgq_stfg, hspf_scratch_storage(78)), &
         (s_crhgq_edayfg, hspf_scratch_storage(79)), (s_crhgq_emonfg, hspf_scratch_storage(80)), &
         (s_crhgq_epyrfg, hspf_scratch_storage(81)), (s_crhgq_ebyrfg, hspf_scratch_storage(82)), &
         (s_crhgq_yr, hspf_scratch_storage(83)), (s_crhgq_mon, hspf_scratch_storage(84)), &
         (s_crhgq_day, hspf_scratch_storage(85)), (s_crhgq_hr, hspf_scratch_storage(86)), &
         (s_crhgq_min, hspf_scratch_storage(87)), (s_crhgq_ivl, hspf_scratch_storage(88)), &
         (s_crhgq_ivl1, hspf_scratch_storage(89)), (s_crhgq_pivlno, hspf_scratch_storage(90)), &
         (s_crhgq_bivlno, hspf_scratch_storage(91)), (s_crhgq_nxtmon, hspf_scratch_storage(92)), &
         (s_crhgq_spafp, hspf_scratch_storage(93)), (s_crhgq_spaknd, hspf_scratch_storage(94)), &
         (s_crhgq_spivl, hspf_scratch_storage(95)), (s_crhgq_spopno, hspf_scratch_storage(96)), &
         (s_crhgq_spout, hspf_scratch_storage(97)), (s_crhgq_spnund, hspf_scratch_storage(98)), &
         (s_crhgq_dumgen, hspf_scratch_storage(99)), (s_crhgq_dum1, hspf_scratch_storage(112)), &
         (s_crhgq_prec, hspf_scratch_storage(617)), (s_crhgq_dum2, hspf_scratch_storage(618)), &
         (s_crhgq_precfp, hspf_scratch_storage(825)), (s_crhgq_dum3, hspf_scratch_storage(826)), &
         (s_crhgq_aux1fg, hspf_scratch_storage(2349)), (s_crhgq_aux2fg, hspf_scratch_storage(2350))&
         , &
         (s_crhgq_dum4, hspf_scratch_storage(2351)), (s_crhgq_delth, hspf_scratch_storage(2856)), &
         (s_crhgq_dum5, hspf_scratch_storage(2857)), (s_crhgq_len, hspf_scratch_storage(3861)), &
         (s_crhgq_stcor, hspf_scratch_storage(3862)), (s_crhgq_dum6, hspf_scratch_storage(3863)), &
         (s_crhgq_vol, hspf_scratch_storage(3877)), (s_crhgq_vols, hspf_scratch_storage(3879)), &
         (s_crhgq_dum7, hspf_scratch_storage(3881)), (s_crhgq_avdep, hspf_scratch_storage(4593)), &
         (s_crhgq_dum8, hspf_scratch_storage(4594)), (s_crhgq_sarea, hspf_scratch_storage(4596)), &
         (s_crhgq_avvel, hspf_scratch_storage(4597)), (s_crhgq_dum9, hspf_scratch_storage(4598)), &
         (s_crhgq_avdfp, hspf_scratch_storage(5307)), (s_crhgq_dum10, hspf_scratch_storage(5308)), &
         (s_crhgq_safp, hspf_scratch_storage(5310)), (s_crhgq_avvfp, hspf_scratch_storage(5311)), &
         (s_crhgq_dum11, hspf_scratch_storage(5312)), (s_crhgq_srovol, hspf_scratch_storage(13396))&
         , &
         (s_crhgq_erovol, hspf_scratch_storage(13397)), (s_crhgq_sovol, hspf_scratch_storage(13398)&
         ), &
         (s_crhgq_eovol, hspf_scratch_storage(13403)), (s_crhgq_dum12, hspf_scratch_storage(13408))&
         , &
         (s_crhgq_cloud, hspf_scratch_storage(14505)), (s_crhgq_dum13, hspf_scratch_storage(14506))&
         , &
         (s_crhgq_wind, hspf_scratch_storage(14508)), (s_crhgq_dum14, hspf_scratch_storage(14509)), &
         (s_crhgq_ccfp, hspf_scratch_storage(14513)), (s_crhgq_dum15, hspf_scratch_storage(14514)), &
         (s_crhgq_wdfp, hspf_scratch_storage(14516)), (s_crhgq_dum16, hspf_scratch_storage(14517)), &
         (s_crhgq_elev, hspf_scratch_storage(14522)), (s_crhgq_dum17, hspf_scratch_storage(14523)), &
         (s_crhgq_cfsaex, hspf_scratch_storage(14524)), (s_crhgq_dum18, hspf_scratch_storage(14525)&
         ), &
         (s_crhgq_cfpres, hspf_scratch_storage(14552)), (s_crhgq_dum19, hspf_scratch_storage(14553)&
         ), &
         (s_crhgq_tw, hspf_scratch_storage(14783)), (s_crhgq_dum20, hspf_scratch_storage(14784)), &
         (s_crhgq_twfp, hspf_scratch_storage(14785)), (s_crhgq_dum21, hspf_scratch_storage(14786)), &
         (s_crhgq_rsed, hspf_scratch_storage(14967)), (s_crhgq_ssed, hspf_scratch_storage(14977)), &
         (s_crhgq_dum22, hspf_scratch_storage(14981)), (s_crhgq_ssedfp, hspf_scratch_storage(14995)&
         ), &
         (s_crhgq_dum23, hspf_scratch_storage(14999)), (s_crhgq_sdcf1, hspf_scratch_storage(15003))&
         , &
         (s_crhgq_sdcf2, hspf_scratch_storage(15023)), (s_crhgq_dum24, hspf_scratch_storage(15043))&
         , &
         (s_crhgq_sdcf3, hspf_scratch_storage(15051)), (s_crhgq_dum25, hspf_scratch_storage(15151))&
         , &
         (s_crhgq_gqif1, hspf_scratch_storage(15171)), (s_crhgq_gqif2, hspf_scratch_storage(15206))&
         , &
         (s_crhgq_tiqal, hspf_scratch_storage(15346)), (s_crhgq_phval, hspf_scratch_storage(15353))&
         , &
         (s_crhgq_roc, hspf_scratch_storage(15354)), (s_crhgq_bio, hspf_scratch_storage(15355)), &
         (s_crhgq_gqif1x, hspf_scratch_storage(15362)), &
         (s_crhgq_rcdqfp, hspf_scratch_storage(15369)), &
         (s_crhgq_gqif2x, hspf_scratch_storage(15376)), &
         (s_crhgq_rcsqfp, hspf_scratch_storage(15397)), &
         (s_crhgq_tiqalx, hspf_scratch_storage(15425)), (s_crhgq_phvfp, hspf_scratch_storage(15432)&
         ), &
         (s_crhgq_rocfp, hspf_scratch_storage(15433)), (s_crhgq_biofp, hspf_scratch_storage(15434))&
         , &
         (s_crhgq_gqaffp, hspf_scratch_storage(15441)), &
         (s_crhgq_gqacfp, hspf_scratch_storage(15448)), &
         (s_crhgq_ngqual, hspf_scratch_storage(15455)), &
         (s_crhgq_tempfg, hspf_scratch_storage(15456)), &
         (s_crhgq_phflag, hspf_scratch_storage(15457)), (s_crhgq_roxfg, hspf_scratch_storage(15458)&
         ), &
         (s_crhgq_cldfg, hspf_scratch_storage(15459)), (s_crhgq_sdfg, hspf_scratch_storage(15460)), &
         (s_crhgq_phytfg, hspf_scratch_storage(15461)), (s_crhgq_lat, hspf_scratch_storage(15462)), &
         (s_crhgq_gqadfg, hspf_scratch_storage(15463)), (s_crhgq_gqpm2, hspf_scratch_storage(15477)&
         ), &
         (s_crhgq_daugfg, hspf_scratch_storage(15526)), &
         (s_crhgq_gdaufg, hspf_scratch_storage(15533)), &
         (s_crhgq_qalfg, hspf_scratch_storage(15539)), (s_crhgq_qalgfg, hspf_scratch_storage(15588)&
         ), &
         (s_crhgq_gqalfg, hspf_scratch_storage(15595)), (s_crhgq_ngq3, hspf_scratch_storage(15602))&
         , &
         (s_crhgq_gqid, hspf_scratch_storage(15603)), (s_crhgq_qtyid, hspf_scratch_storage(15638)), &
         (s_crhgq_concid, hspf_scratch_storage(15652)), (s_crhgq_conv, hspf_scratch_storage(15659))&
         , &
         (s_crhgq_cinv, hspf_scratch_storage(15666)), (s_crhgq_gqafxm, hspf_scratch_storage(15673))&
         , &
         (s_crhgq_gqacnm, hspf_scratch_storage(15757)), (s_crhgq_tempm, hspf_scratch_storage(15841)&
         ), &
         (s_crhgq_phvalm, hspf_scratch_storage(15853)), (s_crhgq_hydpm, hspf_scratch_storage(15865)&
         ), &
         (s_crhgq_rocm, hspf_scratch_storage(15893)), (s_crhgq_roxpm, hspf_scratch_storage(15905)), &
         (s_crhgq_sdcncm, hspf_scratch_storage(15919)), (s_crhgq_phym, hspf_scratch_storage(15931))&
         , &
         (s_crhgq_cldm, hspf_scratch_storage(15943)), (s_crhgq_alph, hspf_scratch_storage(15955)), &
         (s_crhgq_gamm, hspf_scratch_storage(15973)), (s_crhgq_del, hspf_scratch_storage(15991)), &
         (s_crhgq_lit, hspf_scratch_storage(16009)), (s_crhgq_photpm, hspf_scratch_storage(16081)), &
         (s_crhgq_fact1, hspf_scratch_storage(16221)), (s_crhgq_kcld, hspf_scratch_storage(16222)), &
         (s_crhgq_cfgas, hspf_scratch_storage(16240)), (s_crhgq_biom, hspf_scratch_storage(16247)), &
         (s_crhgq_biopm, hspf_scratch_storage(16331)), (s_crhgq_genpm, hspf_scratch_storage(16345))&
         , &
         (s_crhgq_c, hspf_scratch_storage(16359)), (s_crhgq_adpm, hspf_scratch_storage(16653)), &
         (s_crhgq_addcpm, hspf_scratch_storage(16779)), (s_crhgq_litfg, hspf_scratch_storage(16807)&
         ), &
         (s_crhgq_lset, hspf_scratch_storage(16808)), (s_crhgq_gqecnt, hspf_scratch_storage(16809))&
         , &
         (s_crhgq_gqwcnt, hspf_scratch_storage(16817)), (s_crhgq_twat, hspf_scratch_storage(16824))&
         , &
         (s_crhgq_phy, hspf_scratch_storage(16825)), (s_crhgq_sdcnc, hspf_scratch_storage(16826)), &
         (s_crhgq_cld, hspf_scratch_storage(16827)), (s_crhgq_dqal, hspf_scratch_storage(16828)), &
         (s_crhgq_sqal, hspf_scratch_storage(16835)), (s_crhgq_rdqal, hspf_scratch_storage(16877)), &
         (s_crhgq_rsqal, hspf_scratch_storage(16884)), (s_crhgq_rrqal, hspf_scratch_storage(16968))&
         , &
         (s_crhgq_gqst, hspf_scratch_storage(16975)), (s_crhgq_dqfp, hspf_scratch_storage(17045)), &
         (s_crhgq_sqfp, hspf_scratch_storage(17052)), (s_crhgq_rdfp, hspf_scratch_storage(17094)), &
         (s_crhgq_rsfp, hspf_scratch_storage(17101)), (s_crhgq_rrfp, hspf_scratch_storage(17185)), &
         (s_crhgq_gqcf1, hspf_scratch_storage(17192)), (s_crhgq_gqcf2, hspf_scratch_storage(17227))&
         , &
         (s_crhgq_gqcf3, hspf_scratch_storage(17472)), (s_crhgq_gqcf4, hspf_scratch_storage(17507))&
         , &
         (s_crhgq_gqcf5, hspf_scratch_storage(17647)), (s_crhgq_troqal, hspf_scratch_storage(17787)&
         ), &
         (s_crhgq_gqcf6, hspf_scratch_storage(17794)), (s_crhgq_gqcf7, hspf_scratch_storage(18039))&
         , &
         (s_crhgq_gqcf8, hspf_scratch_storage(18284)), (s_crhgq_gqcf9, hspf_scratch_storage(18459))&
         , &
         (s_crhgq_tosqal, hspf_scratch_storage(18984)), (s_crhgq_toqal, hspf_scratch_storage(19019)&
         ), &
         (s_crhgq_gqcf10, hspf_scratch_storage(19054)), &
         (s_crhgq_gqcf11, hspf_scratch_storage(19089)), &
         (s_crhgq_gqadep, hspf_scratch_storage(19124)), (s_crhgq_pdfp, hspf_scratch_storage(19131))&
         , &
         (s_crhgq_ddfp, hspf_scratch_storage(19138)), (s_crhgq_rodfp, hspf_scratch_storage(19187)), &
         (s_crhgq_dsfp, hspf_scratch_storage(19194)), (s_crhgq_rosfp, hspf_scratch_storage(19222)), &
         (s_crhgq_troqfp, hspf_scratch_storage(19250)), (s_crhgq_sqdfp, hspf_scratch_storage(19257)&
         ), &
         (s_crhgq_adfp, hspf_scratch_storage(19306)), (s_crhgq_odfp, hspf_scratch_storage(19355)), &
         (s_crhgq_osfp, hspf_scratch_storage(19390)), (s_crhgq_tosfp, hspf_scratch_storage(19495)), &
         (s_crhgq_toqfp, hspf_scratch_storage(19530)), (s_crhgq_gqaddx, hspf_scratch_storage(19565)&
         ), &
         (s_crhgq_gqadwx, hspf_scratch_storage(19572)), &
         (s_crhgq_gqadpx, hspf_scratch_storage(19579)), &
         (s_crhgq_dum26, hspf_scratch_storage(19586)), (s_crhgq_reamfg, hspf_scratch_storage(19609)&
         ), &
         (s_crhgq_dopfg, hspf_scratch_storage(19610)), (s_crhgq_dum27, hspf_scratch_storage(19611))&
         , &
         (s_crhgq_cforea, hspf_scratch_storage(19615)), (s_crhgq_reakt, hspf_scratch_storage(19616)&
         ), &
         (s_crhgq_dum28, hspf_scratch_storage(19617)), (s_crhgq_tcginv, hspf_scratch_storage(19623)&
         ), &
         (s_crhgq_reak, hspf_scratch_storage(19624)), (s_crhgq_expred, hspf_scratch_storage(19625))&
         , &
         (s_crhgq_exprev, hspf_scratch_storage(19626)), (s_crhgq_dum29, hspf_scratch_storage(19627)&
         ), &
         (s_crhgq_korea, hspf_scratch_storage(19656)), (s_crhgq_dum30, hspf_scratch_storage(19657))&
         , &
         (s_crhgq_phyfg, hspf_scratch_storage(20976)), (s_crhgq_dum31, hspf_scratch_storage(20977))&
         , &
         (s_crhgq_phyto, hspf_scratch_storage(21206)), (s_crhgq_dum32, hspf_scratch_storage(21207))&
         , &
         (s_crhgq_pyfp, hspf_scratch_storage(21240)), (s_crhgq_dum33, hspf_scratch_storage(21241)), &
         (s_crhgq_ph, hspf_scratch_storage(21911)), (s_crhgq_dumrch, hspf_scratch_storage(21912))
   EQUIVALENCE(s_crhgq_asvec, s_crhgq_hydrfg), (s_crhgq_unit, s_crhgq_uunits), (s_crhgq_timfg, &
         s_crhgq_hrfg), (s_crhgq_datim, s_crhgq_yr), (s_crhgq_depscr, s_crhgq_sdcf1(1, 1)), (&
         s_crhgq_rosed, &
         s_crhgq_sdcf2(1, 1)), (s_crhgq_osed, s_crhgq_sdcf3(1, 1, 1)), (s_crhgq_idqal, &
         s_crhgq_gqif1(1, 1)), &
         (s_crhgq_isqal, s_crhgq_gqif2(1, 1, 1)), (s_crhgq_gqpm1, s_crhgq_ngqual), (s_crhgq_pdqal, &
         s_crhgq_gqcf1(1, 1)), (s_crhgq_ddqal, &
         s_crhgq_gqcf2(1, 1, 1)), (s_crhgq_rodqal, s_crhgq_gqcf3(1, 1)), (s_crhgq_dsqal, &
         s_crhgq_gqcf4(1, 1, 1)), (s_crhgq_rosqal, s_crhgq_gqcf5(1, 1, 1)), (s_crhgq_sqdec, &
         s_crhgq_gqcf6(1, 1, 1)), (s_crhgq_adqal, s_crhgq_gqcf7(1, 1, 1)), (s_crhgq_odqal, &
         s_crhgq_gqcf8(1, 1, 1)), (s_crhgq_osqal, s_crhgq_gqcf9(1, 1, 1, 1)), (s_crhgq_gqaddr, &
         s_crhgq_gqcf10(1, 1)), (s_crhgq_gqadwt, s_crhgq_gqcf11(1, 1))
   EQUIVALENCE(s_crhgq_oxpm4, s_crhgq_tcginv)

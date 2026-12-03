   ! CRHAC.INC
   INTEGER :: s_crhac_mxcons, s_crhac_mxgqal, s_crhac_mxgq2
   PARAMETER(s_crhac_mxcons=10)
   PARAMETER(s_crhac_mxgqal=7)
   PARAMETER(s_crhac_mxgq2=14)
   INTEGER :: s_crhac_hydrfg, s_crhac_adfg, s_crhac_consfg, s_crhac_htfg, s_crhac_sedfg, &
         s_crhac_gqfg, s_crhac_oxfg, s_crhac_nutfg, s_crhac_plkfg, s_crhac_phfg, s_crhac_acidfg, &
         s_crhac_dumz(2), s_crhac_pflag(11), s_crhac_bflag(11), s_crhac_dumy(1), s_crhac_pivl, &
         s_crhac_bivl, s_crhac_pyrend, s_crhac_byrend, s_crhac_rchpfg, s_crhac_rchbfg, &
         s_crhac_uunits, s_crhac_iunits, s_crhac_ounits, s_crhac_punit(2), s_crhac_bunit(2), &
         s_crhac_messu, s_crhac_msgfl, s_crhac_rchno, s_crhac_rchid(5), s_crhac_nday(12), &
         s_crhac_ndays, s_crhac_lkfg, s_crhac_nexits, s_crhac_hrfg, s_crhac_dayfg, s_crhac_stfg, &
         s_crhac_edayfg, s_crhac_emonfg, s_crhac_epyrfg, s_crhac_ebyrfg, s_crhac_yr, s_crhac_mon, &
         s_crhac_day, s_crhac_hr, s_crhac_min, s_crhac_ivl, s_crhac_ivl1, s_crhac_pivlno, &
         s_crhac_bivlno, s_crhac_nxtmon, s_crhac_spafp, s_crhac_spaknd, s_crhac_spivl, &
         s_crhac_spopno, s_crhac_spout, s_crhac_spnund, s_crhac_dumgen(13), s_crhac_volfp, &
         s_crhac_avdfp, s_crhac_ncons, s_crhac_cnfp(s_crhac_mxcons), s_crhac_twfp, &
         s_crhac_ssedfp(4), &
         s_crhac_gqif1x(s_crhac_mxgqal), s_crhac_rcdqfp(s_crhac_mxgqal), s_crhac_gqif2x(3, &
         s_crhac_mxgqal), s_crhac_rcsqfp(4, s_crhac_mxgqal), s_crhac_tiqalx(s_crhac_mxgqal), &
         s_crhac_phvfp, s_crhac_rocfp, s_crhac_biofp(s_crhac_mxgqal), &
         s_crhac_gqaffp(s_crhac_mxgqal), &
         s_crhac_gqacfp(s_crhac_mxgqal), s_crhac_ngqual, s_crhac_tempfg, s_crhac_phflag, &
         s_crhac_roxfg, s_crhac_cldfg, s_crhac_sdfg, s_crhac_phytfg, s_crhac_lat, s_crhac_gqadfg(&
         s_crhac_mxgq2), s_crhac_gqpm2(7, s_crhac_mxgqal), s_crhac_daugfg(s_crhac_mxgqal), &
         s_crhac_gdaufg(6), s_crhac_qalfg(7, s_crhac_mxgqal), s_crhac_qalgfg(s_crhac_mxgqal), &
         s_crhac_gqalfg(7), s_crhac_ngq3, s_crhac_litfg, s_crhac_lset, s_crhac_gqecnt(8), &
         s_crhac_gqwcnt(s_crhac_mxgqal), s_crhac_dqfp(s_crhac_mxgqal), s_crhac_sqfp(6, &
         s_crhac_mxgqal), s_crhac_rdfp(s_crhac_mxgqal), s_crhac_rsfp(12, s_crhac_mxgqal), &
         s_crhac_rrfp(s_crhac_mxgqal)
   INTEGER :: s_crhac_pdfp(s_crhac_mxgqal), s_crhac_ddfp(7, s_crhac_mxgqal), s_crhac_rodfp(&
         s_crhac_mxgqal), s_crhac_dsfp(4, s_crhac_mxgqal), s_crhac_rosfp(4, s_crhac_mxgqal), &
         s_crhac_troqfp(s_crhac_mxgqal), s_crhac_sqdfp(7, s_crhac_mxgqal), s_crhac_adfp(7, &
         s_crhac_mxgqal), s_crhac_odfp(mxexit, s_crhac_mxgqal), s_crhac_osfp(mxexit, 3, &
         s_crhac_mxgqal), s_crhac_tosfp(mxexit, s_crhac_mxgqal), s_crhac_toqfp(mxexit, &
         s_crhac_mxgqal), s_crhac_gqaddx(s_crhac_mxgqal), s_crhac_gqadwx(s_crhac_mxgqal), &
         s_crhac_gqadpx(s_crhac_mxgqal), s_crhac_acflag(14), s_crhac_numchm, s_crhac_numcon, &
         s_crhac_numgql, s_crhac_acname(7, 3), s_crhac_acecnt(10), s_crhac_acwcnt(5), &
         s_crhac_accnfp(7), s_crhac_acstfp(7), s_crhac_acinfp(7), s_crhac_rcacix(7), &
         s_crhac_acf1fp(7), s_crhac_acf2fp(mxexit, 7), s_crhac_acfcfp(s_crhac_mxcons), &
         s_crhac_acfgfp(s_crhac_mxgqal), s_crhac_acphfp
   REAL :: s_crhac_delt, s_crhac_delt60, s_crhac_delts, s_crhac_avdep, s_crhac_srovol, &
         s_crhac_erovol, s_crhac_sovol(mxexit), s_crhac_eovol(mxexit), s_crhac_cfpres, s_crhac_tw, &
         s_crhac_rsed(10), s_crhac_ssed(4), s_crhac_sdcf1(4, 5), s_crhac_sdcf2(4, 5), &
         s_crhac_sdcf3(mxexit, 4, 5), s_crhac_gqif1(s_crhac_mxgqal, 5), s_crhac_gqif2(4, &
         s_crhac_mxgqal, 5), &
         s_crhac_tiqal(s_crhac_mxgqal), s_crhac_phval, s_crhac_roc, s_crhac_bio(s_crhac_mxgqal), &
         s_crhac_gqid(5, s_crhac_mxgqal), s_crhac_qtyid(2, s_crhac_mxgqal), s_crhac_concid(&
         s_crhac_mxgqal), &
         s_crhac_conv(s_crhac_mxgqal), s_crhac_cinv(s_crhac_mxgqal), &
         s_crhac_gqafxm(12, s_crhac_mxgqal), s_crhac_gqacnm(12, s_crhac_mxgqal), s_crhac_tempm(12), &
         s_crhac_phvalm(12), s_crhac_hydpm(4, s_crhac_mxgqal), s_crhac_rocm(12), s_crhac_roxpm(2, &
         s_crhac_mxgqal), s_crhac_sdcncm(12), s_crhac_phym(12), s_crhac_cldm(12), s_crhac_alph(18), &
         s_crhac_gamm(18), s_crhac_del(18), s_crhac_lit(18, 4), s_crhac_photpm(20, s_crhac_mxgqal), &
         s_crhac_fact1, s_crhac_kcld(18), s_crhac_cfgas(s_crhac_mxgqal), s_crhac_biom(12, &
         s_crhac_mxgqal), s_crhac_biopm(2, s_crhac_mxgqal), s_crhac_genpm(2, s_crhac_mxgqal), &
         s_crhac_c(s_crhac_mxgqal, s_crhac_mxgqal, 6), s_crhac_adpm(6, 3, s_crhac_mxgqal), &
         s_crhac_addcpm(4, s_crhac_mxgqal), s_crhac_twat, s_crhac_phy, s_crhac_sdcnc, s_crhac_cld, &
         s_crhac_dqal(s_crhac_mxgqal), s_crhac_sqal(6, s_crhac_mxgqal), s_crhac_rdqal(&
         s_crhac_mxgqal), &
         s_crhac_rsqal(12, s_crhac_mxgqal), s_crhac_rrqal(s_crhac_mxgqal), &
         s_crhac_gqcf1(s_crhac_mxgqal, 5), s_crhac_gqcf2(7, s_crhac_mxgqal, 5), &
         s_crhac_gqcf3(s_crhac_mxgqal, 5), s_crhac_gqcf4(4, s_crhac_mxgqal, 5), &
         s_crhac_gqcf5(4, s_crhac_mxgqal, 5), s_crhac_troqal(s_crhac_mxgqal)
   REAL :: s_crhac_gqcf6(7, s_crhac_mxgqal, 5), s_crhac_gqcf7(7, s_crhac_mxgqal, 5), &
         s_crhac_gqcf8(mxexit, s_crhac_mxgqal, 5), s_crhac_gqcf9(mxexit, 3, s_crhac_mxgqal, 5), &
         s_crhac_tosqal(mxexit, s_crhac_mxgqal), s_crhac_toqal(mxexit, s_crhac_mxgqal), &
         s_crhac_gqcf10(s_crhac_mxgqal, 5), s_crhac_gqcf11(s_crhac_mxgqal, 5), &
         s_crhac_gqadep(s_crhac_mxgqal), s_crhac_acparm(7), s_crhac_acconc(7), &
         s_crhac_acstor(7, 5), s_crhac_acinfl(7, 5), s_crhac_acflx1(7, 5), &
         s_crhac_acflx2(mxexit, 7, 5), s_crhac_acflxc(s_crhac_mxcons, 5), &
         s_crhac_acflxg(s_crhac_mxgqal, 5), s_crhac_acflx3(7, 5), s_crhac_acph, &
         s_crhac_acconv(7)
   REAL(KIND=REAL64) :: s_crhac_vol, s_crhac_vols, s_crhac_con(s_crhac_mxcons), &
         s_crhac_gqst(s_crhac_mxgqal, 5)
   INTEGER :: s_crhac_dum1(3765), s_crhac_dum2(712), s_crhac_dum3(110), s_crhac_dum4(602), &
         s_crhac_dum5(8088), s_crhac_dum6(90), s_crhac_dum7(370), s_crhac_dum8(100), &
         s_crhac_dum9(553), &
         s_crhac_dum10(230), s_crhac_dum11, s_crhac_dum12(181), s_crhac_dum13(14), &
         s_crhac_dum14(4), s_crhac_dum15(8), s_crhac_dum16(20), s_crhac_dum17(2445), &
         s_crhac_dumrch(31407)
   INTEGER :: s_crhac_asvec(11), s_crhac_unit(7), s_crhac_timfg(6), s_crhac_datim(5), &
         s_crhac_gqpm1(8)
   REAL :: s_crhac_depscr(4), s_crhac_rosed(4), s_crhac_osed(mxexit, 4), &
         s_crhac_idqal(s_crhac_mxgqal), s_crhac_isqal(4, s_crhac_mxgqal), s_crhac_pdqal(&
         s_crhac_mxgqal), &
         s_crhac_ddqal(7, s_crhac_mxgqal), s_crhac_rodqal(s_crhac_mxgqal), s_crhac_dsqal(4, &
         s_crhac_mxgqal), s_crhac_rosqal(4, s_crhac_mxgqal), s_crhac_sqdec(7, s_crhac_mxgqal), &
         s_crhac_adqal(7, s_crhac_mxgqal), s_crhac_odqal(mxexit, s_crhac_mxgqal), &
         s_crhac_osqal(mxexit, 3, s_crhac_mxgqal), s_crhac_gqaddr(s_crhac_mxgqal), &
         s_crhac_gqadwt(s_crhac_mxgqal)

   PUBLIC :: &
         s_crhac_hydrfg, s_crhac_htfg, s_crhac_pflag, s_crhac_bflag, s_crhac_uunits, s_crhac_messu, s_crhac_msgfl, &
         s_crhac_rchno, s_crhac_nexits, s_crhac_ivl1, s_crhac_avdfp, s_crhac_ncons, s_crhac_twfp, s_crhac_ngqual, &
         s_crhac_acflag, s_crhac_numchm, s_crhac_numcon, s_crhac_numgql, s_crhac_acname, s_crhac_acecnt, &
         s_crhac_acwcnt, s_crhac_accnfp, s_crhac_acstfp, s_crhac_acinfp, s_crhac_rcacix, s_crhac_acf1fp, &
         s_crhac_acf2fp, s_crhac_acfcfp, s_crhac_acfgfp, s_crhac_acphfp, s_crhac_avdep, s_crhac_srovol, &
         s_crhac_erovol, s_crhac_sovol, s_crhac_eovol, s_crhac_tw, s_crhac_acparm, s_crhac_acconc, s_crhac_acstor, &
         s_crhac_acinfl, s_crhac_acflx1, s_crhac_acflx2, s_crhac_acflxc, s_crhac_acflxg, s_crhac_acflx3, &
         s_crhac_acph, s_crhac_acconv, s_crhac_vol, s_crhac_vols, s_crhac_con, s_crhac_datim

   EQUIVALENCE &
         (s_crhac_hydrfg, hspf_scratch_storage(1)), (s_crhac_adfg, hspf_scratch_storage(2)), &
         (s_crhac_consfg, hspf_scratch_storage(3)), (s_crhac_htfg, hspf_scratch_storage(4)), &
         (s_crhac_sedfg, hspf_scratch_storage(5)), (s_crhac_gqfg, hspf_scratch_storage(6)), &
         (s_crhac_oxfg, hspf_scratch_storage(7)), (s_crhac_nutfg, hspf_scratch_storage(8)), &
         (s_crhac_plkfg, hspf_scratch_storage(9)), (s_crhac_phfg, hspf_scratch_storage(10)), &
         (s_crhac_acidfg, hspf_scratch_storage(11)), (s_crhac_dumz, hspf_scratch_storage(12)), &
         (s_crhac_pflag, hspf_scratch_storage(14)), (s_crhac_bflag, hspf_scratch_storage(25)), &
         (s_crhac_dumy, hspf_scratch_storage(36)), (s_crhac_pivl, hspf_scratch_storage(37)), &
         (s_crhac_bivl, hspf_scratch_storage(38)), (s_crhac_pyrend, hspf_scratch_storage(39)), &
         (s_crhac_byrend, hspf_scratch_storage(40)), (s_crhac_rchpfg, hspf_scratch_storage(41)), &
         (s_crhac_rchbfg, hspf_scratch_storage(42)), (s_crhac_uunits, hspf_scratch_storage(43)), &
         (s_crhac_iunits, hspf_scratch_storage(44)), (s_crhac_ounits, hspf_scratch_storage(45)), &
         (s_crhac_punit, hspf_scratch_storage(46)), (s_crhac_bunit, hspf_scratch_storage(48)), &
         (s_crhac_messu, hspf_scratch_storage(50)), (s_crhac_msgfl, hspf_scratch_storage(51)), &
         (s_crhac_rchno, hspf_scratch_storage(52)), (s_crhac_rchid, hspf_scratch_storage(53)), &
         (s_crhac_delt, hspf_scratch_storage(58)), (s_crhac_delt60, hspf_scratch_storage(59)), &
         (s_crhac_delts, hspf_scratch_storage(60)), (s_crhac_nday, hspf_scratch_storage(61)), &
         (s_crhac_ndays, hspf_scratch_storage(73)), (s_crhac_lkfg, hspf_scratch_storage(74)), &
         (s_crhac_nexits, hspf_scratch_storage(75)), (s_crhac_hrfg, hspf_scratch_storage(76)), &
         (s_crhac_dayfg, hspf_scratch_storage(77)), (s_crhac_stfg, hspf_scratch_storage(78)), &
         (s_crhac_edayfg, hspf_scratch_storage(79)), (s_crhac_emonfg, hspf_scratch_storage(80)), &
         (s_crhac_epyrfg, hspf_scratch_storage(81)), (s_crhac_ebyrfg, hspf_scratch_storage(82)), &
         (s_crhac_yr, hspf_scratch_storage(83)), (s_crhac_mon, hspf_scratch_storage(84)), &
         (s_crhac_day, hspf_scratch_storage(85)), (s_crhac_hr, hspf_scratch_storage(86)), &
         (s_crhac_min, hspf_scratch_storage(87)), (s_crhac_ivl, hspf_scratch_storage(88)), &
         (s_crhac_ivl1, hspf_scratch_storage(89)), (s_crhac_pivlno, hspf_scratch_storage(90)), &
         (s_crhac_bivlno, hspf_scratch_storage(91)), (s_crhac_nxtmon, hspf_scratch_storage(92)), &
         (s_crhac_spafp, hspf_scratch_storage(93)), (s_crhac_spaknd, hspf_scratch_storage(94)), &
         (s_crhac_spivl, hspf_scratch_storage(95)), (s_crhac_spopno, hspf_scratch_storage(96)), &
         (s_crhac_spout, hspf_scratch_storage(97)), (s_crhac_spnund, hspf_scratch_storage(98)), &
         (s_crhac_dumgen, hspf_scratch_storage(99)), (s_crhac_dum1, hspf_scratch_storage(112)), &
         (s_crhac_vol, hspf_scratch_storage(3877)), (s_crhac_vols, hspf_scratch_storage(3879)), &
         (s_crhac_dum2, hspf_scratch_storage(3881)), (s_crhac_avdep, hspf_scratch_storage(4593)), &
         (s_crhac_dum3, hspf_scratch_storage(4594)), (s_crhac_volfp, hspf_scratch_storage(4704)), &
         (s_crhac_dum4, hspf_scratch_storage(4705)), (s_crhac_avdfp, hspf_scratch_storage(5307)), &
         (s_crhac_dum5, hspf_scratch_storage(5308)), (s_crhac_srovol, hspf_scratch_storage(13396)), &
         (s_crhac_erovol, hspf_scratch_storage(13397)), (s_crhac_sovol, hspf_scratch_storage(13398)&
         ), &
         (s_crhac_eovol, hspf_scratch_storage(13403)), (s_crhac_dum6, hspf_scratch_storage(13408)), &
         (s_crhac_ncons, hspf_scratch_storage(13498)), (s_crhac_dum7, hspf_scratch_storage(13499)), &
         (s_crhac_con, hspf_scratch_storage(13869)), (s_crhac_dum8, hspf_scratch_storage(13889)), &
         (s_crhac_cnfp, hspf_scratch_storage(13989)), (s_crhac_dum9, hspf_scratch_storage(13999)), &
         (s_crhac_cfpres, hspf_scratch_storage(14552)), (s_crhac_dum10, hspf_scratch_storage(14553)&
         ), &
         (s_crhac_tw, hspf_scratch_storage(14783)), (s_crhac_dum11, hspf_scratch_storage(14784)), &
         (s_crhac_twfp, hspf_scratch_storage(14785)), (s_crhac_dum12, hspf_scratch_storage(14786)), &
         (s_crhac_rsed, hspf_scratch_storage(14967)), (s_crhac_ssed, hspf_scratch_storage(14977)), &
         (s_crhac_dum13, hspf_scratch_storage(14981)), (s_crhac_ssedfp, hspf_scratch_storage(14995)&
         ), &
         (s_crhac_dum14, hspf_scratch_storage(14999)), (s_crhac_sdcf1, hspf_scratch_storage(15003))&
         , &
         (s_crhac_sdcf2, hspf_scratch_storage(15023)), (s_crhac_dum15, hspf_scratch_storage(15043))&
         , &
         (s_crhac_sdcf3, hspf_scratch_storage(15051)), (s_crhac_dum16, hspf_scratch_storage(15151))&
         , &
         (s_crhac_gqif1, hspf_scratch_storage(15171)), (s_crhac_gqif2, hspf_scratch_storage(15206))&
         , &
         (s_crhac_tiqal, hspf_scratch_storage(15346)), (s_crhac_phval, hspf_scratch_storage(15353))&
         , &
         (s_crhac_roc, hspf_scratch_storage(15354)), (s_crhac_bio, hspf_scratch_storage(15355)), &
         (s_crhac_gqif1x, hspf_scratch_storage(15362)), &
         (s_crhac_rcdqfp, hspf_scratch_storage(15369)), &
         (s_crhac_gqif2x, hspf_scratch_storage(15376)), &
         (s_crhac_rcsqfp, hspf_scratch_storage(15397)), &
         (s_crhac_tiqalx, hspf_scratch_storage(15425)), &
         (s_crhac_phvfp, hspf_scratch_storage(15432)), &
         (s_crhac_rocfp, hspf_scratch_storage(15433)), &
         (s_crhac_biofp, hspf_scratch_storage(15434)), &
         (s_crhac_gqaffp, hspf_scratch_storage(15441)), &
         (s_crhac_gqacfp, hspf_scratch_storage(15448)), &
         (s_crhac_ngqual, hspf_scratch_storage(15455)), &
         (s_crhac_tempfg, hspf_scratch_storage(15456)), &
         (s_crhac_phflag, hspf_scratch_storage(15457)), &
         (s_crhac_roxfg, hspf_scratch_storage(15458)), &
         (s_crhac_cldfg, hspf_scratch_storage(15459)), (s_crhac_sdfg, hspf_scratch_storage(15460)), &
         (s_crhac_phytfg, hspf_scratch_storage(15461)), (s_crhac_lat, hspf_scratch_storage(15462)), &
         (s_crhac_gqadfg, hspf_scratch_storage(15463)), &
         (s_crhac_gqpm2, hspf_scratch_storage(15477)), &
         (s_crhac_daugfg, hspf_scratch_storage(15526)), &
         (s_crhac_gdaufg, hspf_scratch_storage(15533)), &
         (s_crhac_qalfg, hspf_scratch_storage(15539)), &
         (s_crhac_qalgfg, hspf_scratch_storage(15588)), &
         (s_crhac_gqalfg, hspf_scratch_storage(15595)), &
         (s_crhac_ngq3, hspf_scratch_storage(15602)), &
         (s_crhac_gqid, hspf_scratch_storage(15603)), &
         (s_crhac_qtyid, hspf_scratch_storage(15638)), &
         (s_crhac_concid, hspf_scratch_storage(15652)), &
         (s_crhac_conv, hspf_scratch_storage(15659)), &
         (s_crhac_cinv, hspf_scratch_storage(15666)), &
         (s_crhac_gqafxm, hspf_scratch_storage(15673)), &
         (s_crhac_gqacnm, hspf_scratch_storage(15757)), &
         (s_crhac_tempm, hspf_scratch_storage(15841)), &
         (s_crhac_phvalm, hspf_scratch_storage(15853)), &
         (s_crhac_hydpm, hspf_scratch_storage(15865)), &
         (s_crhac_rocm, hspf_scratch_storage(15893)), &
         (s_crhac_roxpm, hspf_scratch_storage(15905)), &
         (s_crhac_sdcncm, hspf_scratch_storage(15919)), &
         (s_crhac_phym, hspf_scratch_storage(15931)), &
         (s_crhac_cldm, hspf_scratch_storage(15943)), (s_crhac_alph, hspf_scratch_storage(15955)), &
         (s_crhac_gamm, hspf_scratch_storage(15973)), (s_crhac_del, hspf_scratch_storage(15991)), &
         (s_crhac_lit, hspf_scratch_storage(16009)), (s_crhac_photpm, hspf_scratch_storage(16081)), &
         (s_crhac_fact1, hspf_scratch_storage(16221)), (s_crhac_kcld, hspf_scratch_storage(16222)), &
         (s_crhac_cfgas, hspf_scratch_storage(16240)), (s_crhac_biom, hspf_scratch_storage(16247)), &
         (s_crhac_biopm, hspf_scratch_storage(16331)), &
         (s_crhac_genpm, hspf_scratch_storage(16345)), &
         (s_crhac_c, hspf_scratch_storage(16359)), (s_crhac_adpm, hspf_scratch_storage(16653)), &
         (s_crhac_addcpm, hspf_scratch_storage(16779)), &
         (s_crhac_litfg, hspf_scratch_storage(16807)), &
         (s_crhac_lset, hspf_scratch_storage(16808)), &
         (s_crhac_gqecnt, hspf_scratch_storage(16809)), &
         (s_crhac_gqwcnt, hspf_scratch_storage(16817)), &
         (s_crhac_twat, hspf_scratch_storage(16824)), &
         (s_crhac_phy, hspf_scratch_storage(16825)), (s_crhac_sdcnc, hspf_scratch_storage(16826)), &
         (s_crhac_cld, hspf_scratch_storage(16827)), (s_crhac_dqal, hspf_scratch_storage(16828)), &
         (s_crhac_sqal, hspf_scratch_storage(16835)), (s_crhac_rdqal, hspf_scratch_storage(16877)), &
         (s_crhac_rsqal, hspf_scratch_storage(16884)), &
         (s_crhac_rrqal, hspf_scratch_storage(16968)), &
         (s_crhac_gqst, hspf_scratch_storage(16975)), (s_crhac_dqfp, hspf_scratch_storage(17045)), &
         (s_crhac_sqfp, hspf_scratch_storage(17052)), (s_crhac_rdfp, hspf_scratch_storage(17094)), &
         (s_crhac_rsfp, hspf_scratch_storage(17101)), (s_crhac_rrfp, hspf_scratch_storage(17185)), &
         (s_crhac_gqcf1, hspf_scratch_storage(17192)), &
         (s_crhac_gqcf2, hspf_scratch_storage(17227)), &
         (s_crhac_gqcf3, hspf_scratch_storage(17472)), &
         (s_crhac_gqcf4, hspf_scratch_storage(17507)), &
         (s_crhac_gqcf5, hspf_scratch_storage(17647)), &
         (s_crhac_troqal, hspf_scratch_storage(17787)), &
         (s_crhac_gqcf6, hspf_scratch_storage(17794)), &
         (s_crhac_gqcf7, hspf_scratch_storage(18039)), &
         (s_crhac_gqcf8, hspf_scratch_storage(18284)), &
         (s_crhac_gqcf9, hspf_scratch_storage(18459)), &
         (s_crhac_tosqal, hspf_scratch_storage(18984)), &
         (s_crhac_toqal, hspf_scratch_storage(19019)), &
         (s_crhac_gqcf10, hspf_scratch_storage(19054)), &
         (s_crhac_gqcf11, hspf_scratch_storage(19089)), &
         (s_crhac_gqadep, hspf_scratch_storage(19124)), &
         (s_crhac_pdfp, hspf_scratch_storage(19131)), &
         (s_crhac_ddfp, hspf_scratch_storage(19138)), (s_crhac_rodfp, hspf_scratch_storage(19187)), &
         (s_crhac_dsfp, hspf_scratch_storage(19194)), (s_crhac_rosfp, hspf_scratch_storage(19222)), &
         (s_crhac_troqfp, hspf_scratch_storage(19250)), &
         (s_crhac_sqdfp, hspf_scratch_storage(19257)), &
         (s_crhac_adfp, hspf_scratch_storage(19306)), (s_crhac_odfp, hspf_scratch_storage(19355)), &
         (s_crhac_osfp, hspf_scratch_storage(19390)), (s_crhac_tosfp, hspf_scratch_storage(19495)), &
         (s_crhac_toqfp, hspf_scratch_storage(19530)), (s_crhac_gqaddx, hspf_scratch_storage(19565)&
         ), &
         (s_crhac_gqadwx, hspf_scratch_storage(19572)), &
         (s_crhac_gqadpx, hspf_scratch_storage(19579)), &
         (s_crhac_dum17, hspf_scratch_storage(19586)), (s_crhac_acflag, hspf_scratch_storage(22031)&
         ), &
         (s_crhac_acparm, hspf_scratch_storage(22045)), &
         (s_crhac_numchm, hspf_scratch_storage(22052)), &
         (s_crhac_numcon, hspf_scratch_storage(22053)), &
         (s_crhac_numgql, hspf_scratch_storage(22054)), &
         (s_crhac_acname, hspf_scratch_storage(22055)), &
         (s_crhac_acecnt, hspf_scratch_storage(22076)), &
         (s_crhac_acwcnt, hspf_scratch_storage(22086)), &
         (s_crhac_acconc, hspf_scratch_storage(22091)), &
         (s_crhac_accnfp, hspf_scratch_storage(22098)), &
         (s_crhac_acstor, hspf_scratch_storage(22105)), &
         (s_crhac_acstfp, hspf_scratch_storage(22140)), &
         (s_crhac_acinfl, hspf_scratch_storage(22147)), &
         (s_crhac_acinfp, hspf_scratch_storage(22182)), &
         (s_crhac_rcacix, hspf_scratch_storage(22189)), &
         (s_crhac_acflx1, hspf_scratch_storage(22196)), &
         (s_crhac_acf1fp, hspf_scratch_storage(22231)), &
         (s_crhac_acflx2, hspf_scratch_storage(22238)), &
         (s_crhac_acf2fp, hspf_scratch_storage(22413)), &
         (s_crhac_acflxc, hspf_scratch_storage(22448)), &
         (s_crhac_acfcfp, hspf_scratch_storage(22498)), &
         (s_crhac_acflxg, hspf_scratch_storage(22508)), &
         (s_crhac_acfgfp, hspf_scratch_storage(22543)), &
         (s_crhac_acflx3, hspf_scratch_storage(22550)), &
         (s_crhac_acph, hspf_scratch_storage(22585)), &
         (s_crhac_acphfp, hspf_scratch_storage(22586)), &
         (s_crhac_acconv, hspf_scratch_storage(22587)), &
         (s_crhac_dumrch, hspf_scratch_storage(22594))
   EQUIVALENCE(s_crhac_asvec, s_crhac_hydrfg), (s_crhac_unit, s_crhac_uunits), (s_crhac_timfg, &
         s_crhac_hrfg), (s_crhac_datim, s_crhac_yr), (s_crhac_depscr, s_crhac_sdcf1(1, 1)), (&
         s_crhac_rosed, &
         s_crhac_sdcf2(1, 1)), (s_crhac_osed, s_crhac_sdcf3(1, 1, 1)), (s_crhac_idqal, &
         s_crhac_gqif1(1, 1)), &
         (s_crhac_isqal, s_crhac_gqif2(1, 1, 1)), (s_crhac_gqpm1, s_crhac_ngqual), (s_crhac_pdqal, &
         s_crhac_gqcf1(1, 1)), (s_crhac_ddqal, &
         s_crhac_gqcf2(1, 1, 1)), (s_crhac_rodqal, s_crhac_gqcf3(1, 1)), (s_crhac_dsqal, &
         s_crhac_gqcf4(1, 1, 1)), (s_crhac_rosqal, s_crhac_gqcf5(1, 1, 1)), (s_crhac_sqdec, &
         s_crhac_gqcf6(1, 1, 1)), (s_crhac_adqal, s_crhac_gqcf7(1, 1, 1)), (s_crhac_odqal, &
         s_crhac_gqcf8(1, 1, 1)), (s_crhac_osqal, s_crhac_gqcf9(1, 1, 1, 1)), (s_crhac_gqaddr, &
         s_crhac_gqcf10(1, 1)), (s_crhac_gqadwt, s_crhac_gqcf11(1, 1))

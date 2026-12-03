   ! CRHPL.INC
   INTEGER :: s_crhpl_hydrfg, s_crhpl_adfg, s_crhpl_consfg, s_crhpl_htfg, s_crhpl_sedfg, &
         s_crhpl_gqfg, s_crhpl_oxfg, s_crhpl_nutfg, s_crhpl_plkfg, s_crhpl_phfg, s_crhpl_acidfg, &
         s_crhpl_dumz(2), s_crhpl_pflag(11), s_crhpl_bflag(11), s_crhpl_dumy(1), s_crhpl_pivl, &
         s_crhpl_bivl, s_crhpl_pyrend, s_crhpl_byrend, s_crhpl_rchpfg, s_crhpl_rchbfg, &
         s_crhpl_uunits, s_crhpl_iunits, s_crhpl_ounits, s_crhpl_punit(2), s_crhpl_bunit(2), &
         s_crhpl_messu, s_crhpl_msgfl, s_crhpl_rchno, s_crhpl_rchid(5), s_crhpl_nday(12), &
         s_crhpl_ndays, s_crhpl_lkfg, s_crhpl_nexits, s_crhpl_hrfg, s_crhpl_dayfg, s_crhpl_stfg, &
         s_crhpl_edayfg, s_crhpl_emonfg, s_crhpl_epyrfg, s_crhpl_ebyrfg, s_crhpl_yr, s_crhpl_mon, &
         s_crhpl_day, s_crhpl_hr, s_crhpl_min, s_crhpl_ivl, s_crhpl_ivl1, s_crhpl_pivlno, &
         s_crhpl_bivlno, s_crhpl_nxtmon, s_crhpl_spafp, s_crhpl_spaknd, s_crhpl_spivl, &
         s_crhpl_spopno, s_crhpl_spout, s_crhpl_spnund, s_crhpl_dumgen(13), s_crhpl_precfp, &
         s_crhpl_volfp, s_crhpl_safp, s_crhpl_solfp, s_crhpl_twfp, s_crhpl_ssedfp(4), s_crhpl_tamfg&
         , &
         s_crhpl_no2fg, s_crhpl_po4fg, s_crhpl_adnhfg, s_crhpl_adpofg, s_crhpl_pkifx(5), &
         s_crhpl_rcpkfp(5), s_crhpl_rctpkx(5), s_crhpl_plaffp(3), s_crhpl_placfp(3), s_crhpl_pladfg&
         (6), &
         s_crhpl_phyfg, s_crhpl_zoofg, s_crhpl_balfg, s_crhpl_sdltfg, s_crhpl_amrfg, &
         s_crhpl_decfg, s_crhpl_nsfg, s_crhpl_zfood, s_crhpl_bnpfg, s_crhpl_phfxfg, s_crhpl_numbal, &
         s_crhpl_bfixfg(4), s_crhpl_binvfg, s_crhpl_binvfp, s_crhpl_pkecnt(4), s_crhpl_jdat, &
         s_crhpl_pkst3x(7), s_crhpl_pyfp, s_crhpl_zfp, s_crhpl_bafp(4), s_crhpl_pyclfp, &
         s_crhpl_baclfp(4), s_crhpl_tbalfp(2), s_crhpl_pkst4x(2), s_crhpl_pkcf1x(5), s_crhpl_tpkc1x&
         (5), &
         s_crhpl_pkcf2x(mxexit, 5), s_crhpl_tpkc2x(mxexit, 5), s_crhpl_pladdx(3), &
         s_crhpl_pladwx(3), s_crhpl_pladpx(3), s_crhpl_pkcf5x(5), s_crhpl_pkcf6x(3), s_crhpl_pkcf7x&
         (3, 4), &
         s_crhpl_tpkc7x(3), s_crhpl_pkcf8x(5), s_crhpl_pkcf9x(5)
   INTEGER :: s_crhpl_pkc10x(5)
   REAL :: s_crhpl_delt, s_crhpl_delt60, s_crhpl_delts, s_crhpl_prec, s_crhpl_stcor, &
         s_crhpl_sarea, s_crhpl_ro, s_crhpl_srovol, s_crhpl_erovol, s_crhpl_sovol(MXEXIT), &
         s_crhpl_eovol(MXEXIT), s_crhpl_solrad, s_crhpl_elev, s_crhpl_cfsaex, s_crhpl_tw, &
         s_crhpl_ssed(4), s_crhpl_phval, s_crhpl_depcor, s_crhpl_avdepe, s_crhpl_avvele, &
         s_crhpl_oxif(2, 5), s_crhpl_dox, s_crhpl_bod, s_crhpl_oxcf1(2, 5), &
         s_crhpl_oxcf2(MXEXIT, 2, 5), &
         s_crhpl_oxcf3(9, 5), s_crhpl_oxcf4(8, 5), s_crhpl_nuif1(4, 5), s_crhpl_nuif2(4, 2, 5), &
         s_crhpl_cvbn, &
         s_crhpl_cvbo, s_crhpl_cvbp, s_crhpl_cvbpc, s_crhpl_cvbpn, s_crhpl_bpcntc, &
         s_crhpl_anaer, s_crhpl_no3, s_crhpl_tam, s_crhpl_no2, s_crhpl_po4, s_crhpl_nh4, &
         s_crhpl_nh3, s_crhpl_rsnh4(12), s_crhpl_rspo4(12), s_crhpl_nucf1(4, 5), &
         s_crhpl_nucf2(4, 2, 5), &
         s_crhpl_tnucf1(4), s_crhpl_nucf4(7, 5), s_crhpl_nucf5(8, 5), s_crhpl_nucf6(1, 5), &
         s_crhpl_nucf7(6, 5), s_crhpl_nucf9(MXEXIT, 4, 5), s_crhpl_nucf10(MXEXIT, 4, 2, 5), &
         s_crhpl_tnucf2(MXEXIT, 4), s_crhpl_nuadep(3), s_crhpl_pkif(5, 5), s_crhpl_tpkif(5, 5), &
         s_crhpl_plafxm(12, 3), s_crhpl_placnm(12, 3), s_crhpl_cvbc, s_crhpl_cvbcl, s_crhpl_cvnrbo, &
         s_crhpl_cvpb, s_crhpl_ratclp, s_crhpl_nonref, s_crhpl_litsed, s_crhpl_alnpr, s_crhpl_extb, &
         s_crhpl_malgr, s_crhpl_paradf, s_crhpl_cmmlt, s_crhpl_cmmn, s_crhpl_cmmnp, s_crhpl_cmmp, &
         s_crhpl_talgrh, s_crhpl_talgrl, s_crhpl_talgrm, s_crhpl_alr20, s_crhpl_aldh, s_crhpl_aldl, &
         s_crhpl_oxald, s_crhpl_naldh, s_crhpl_paldh, s_crhpl_nmingr, s_crhpl_pmingr, &
         s_crhpl_cmingr, s_crhpl_lmingr, s_crhpl_nminc, s_crhpl_phmxfx, s_crhpl_phfxad, &
         s_crhpl_seed, s_crhpl_mxstay, s_crhpl_oref, s_crhpl_claldh, s_crhpl_physet, s_crhpl_refset&
         , &
         s_crhpl_mzoeat, s_crhpl_zfil20, s_crhpl_zres20, s_crhpl_zd, s_crhpl_oxzd, s_crhpl_tczfil, &
         s_crhpl_tczres, s_crhpl_zexdel, s_crhpl_zomass, s_crhpl_mbal, s_crhpl_cfbalr, &
         s_crhpl_cfbalg, s_crhpl_minbal, s_crhpl_campr, s_crhpl_fravl, s_crhpl_nmaxfx
   REAL :: s_crhpl_mbalgr(4), s_crhpl_tcbalg(4), s_crhpl_cmmnb(4), s_crhpl_cmmpb(4), &
         s_crhpl_cmmd1(4), s_crhpl_cmmd2(4), s_crhpl_cslit(4), s_crhpl_balr20(4), s_crhpl_tcbalr(4)&
         , &
         s_crhpl_cslof1(4), s_crhpl_cslof2(4), s_crhpl_grores(4), s_crhpl_cremvl, s_crhpl_cmmbi, &
         s_crhpl_binv, s_crhpl_tcgraz, s_crhpl_binvm(12), s_crhpl_ctrbq1, s_crhpl_ctrbq2, &
         s_crhpl_cktrb1, s_crhpl_cktrb2, s_crhpl_frrif, s_crhpl_cmmv, s_crhpl_rifcq1, &
         s_crhpl_rifcq2, s_crhpl_rifcq3, s_crhpl_rifvel(4), s_crhpl_rifdep(4), s_crhpl_baldep, &
         s_crhpl_balvel, s_crhpl_phyto, s_crhpl_phycla, s_crhpl_limphy, s_crhpl_benal(4), &
         s_crhpl_balcla(4), s_crhpl_limbal(4), s_crhpl_tbenal(2), s_crhpl_orn, s_crhpl_orp, &
         s_crhpl_orc, s_crhpl_torn, s_crhpl_torp, s_crhpl_torc, s_crhpl_potbod, s_crhpl_zoo, &
         s_crhpl_tn, s_crhpl_tp, s_crhpl_pkcf1(5, 5), s_crhpl_tpkcf1(5, 5), &
         s_crhpl_pkcf2(MXEXIT, 5, 5), &
         s_crhpl_tpkcf2(MXEXIT, 5, 5), s_crhpl_pkcf3(3, 5), s_crhpl_pkcf4(3, 5), &
         s_crhpl_pladep(3), s_crhpl_pkcf5(5, 5), s_crhpl_pkcf6(3, 5), s_crhpl_pkcf7(3, 4, 5), &
         s_crhpl_tpkcf7(3, 5), s_crhpl_pkcf8(5, 5), s_crhpl_pkcf9(5, 5), s_crhpl_pkcf10(5, 5), &
         s_crhpl_pyco2, s_crhpl_zoco2, s_crhpl_baco2, s_crhpl_tic, s_crhpl_co2, s_crhpl_phcf3(7, 5)
   REAL(KIND=REAL64) :: s_crhpl_vol, s_crhpl_vols
   INTEGER :: s_crhpl_dum1(505), s_crhpl_dum2(207), s_crhpl_dum3(3036), s_crhpl_dum4(14), &
         s_crhpl_dum5(715), s_crhpl_dum6(4), s_crhpl_dum7(102), s_crhpl_dum8(605), s_crhpl_dum9(&
         8085), &
         s_crhpl_dum10(1096), s_crhpl_dum11(7), s_crhpl_dum12(9), s_crhpl_dum13, &
         s_crhpl_dum14(258), s_crhpl_dum15, s_crhpl_dum16(191), s_crhpl_dum17(14), s_crhpl_dum18(&
         354), &
         s_crhpl_dum19(4238), s_crhpl_dum20(23), s_crhpl_dum21(14), s_crhpl_dum22(4), &
         s_crhpl_dum23(10), s_crhpl_dum24(17), s_crhpl_dum25(42), s_crhpl_dum26(2), s_crhpl_dum27(&
         72), &
         s_crhpl_dum28(7), s_crhpl_dum29(25), s_crhpl_dum30(12), s_crhpl_dum31(66), &
         s_crhpl_dum32(40), s_crhpl_dum33(40), s_crhpl_dum34(31), s_crhpl_dum35(143), s_crhpl_dum36&
         (21), &
         s_crhpl_dum37(78), s_crhpl_dumrch(31977)
   INTEGER :: s_crhpl_asvec(11), s_crhpl_unit(7), s_crhpl_timfg(6), s_crhpl_datim(5), &
         s_crhpl_nupm1(7), s_crhpl_ipyfp, s_crhpl_izfp, s_crhpl_ionfp, s_crhpl_iopfp, s_crhpl_iocfp&
         , &
         s_crhpl_pkfg(10), s_crhpl_onfp, s_crhpl_opfp, s_crhpl_ocfp, s_crhpl_tonfp, s_crhpl_topfp, &
         s_crhpl_tocfp, s_crhpl_podfp, s_crhpl_tnfp, s_crhpl_tpfp, s_crhpl_ropyfp, s_crhpl_rozfp, &
         s_crhpl_roonfp, s_crhpl_roopfp, s_crhpl_roocfp, s_crhpl_rotonx, s_crhpl_rotopx, &
         s_crhpl_rotocx, s_crhpl_rotnfp, s_crhpl_rotpfp, s_crhpl_opyfp(mxexit), s_crhpl_ozfp(mxexit&
         ), &
         s_crhpl_oonfp(mxexit), s_crhpl_oopfp(mxexit), s_crhpl_oocfp(mxexit), s_crhpl_otonx(mxexit)&
         , &
         s_crhpl_otopx(mxexit), s_crhpl_otocx(mxexit), s_crhpl_otnfp(mxexit), &
         s_crhpl_otpfp(mxexit)
   REAL :: s_crhpl_ibod, s_crhpl_oxst(2), s_crhpl_robod, s_crhpl_obod(mxexit), &
         s_crhpl_readox, s_crhpl_boddox, s_crhpl_bendox, s_crhpl_nitdox, s_crhpl_phydox, &
         s_crhpl_zoodox, s_crhpl_baldox, s_crhpl_totdox, s_crhpl_decbod, s_crhpl_bnrbod, &
         s_crhpl_snkbod, s_crhpl_denbod, s_crhpl_phybod, s_crhpl_zoobod, s_crhpl_balbod, &
         s_crhpl_totbod, s_crhpl_ino3, s_crhpl_itam, s_crhpl_ino2, s_crhpl_ipo4, s_crhpl_isnh4(4), &
         s_crhpl_ispo4(4), s_crhpl_dnust(6), s_crhpl_rono3, s_crhpl_rotam, s_crhpl_rono2, &
         s_crhpl_ropo4, s_crhpl_rosnh4(4), s_crhpl_rospo4(4), s_crhpl_nitno3, s_crhpl_denno3, &
         s_crhpl_bodno3, s_crhpl_phyno3, s_crhpl_zoono3, s_crhpl_balno3, s_crhpl_totno3, &
         s_crhpl_nittam, s_crhpl_volnh3, s_crhpl_bnrtam, s_crhpl_bodtam, s_crhpl_phytam, &
         s_crhpl_zootam, s_crhpl_baltam, s_crhpl_tottam, s_crhpl_bnrpo4, s_crhpl_bodpo4, &
         s_crhpl_phypo4, s_crhpl_zoopo4, s_crhpl_balpo4, s_crhpl_totpo4, s_crhpl_ono3(mxexit), &
         s_crhpl_otam(mxexit), s_crhpl_ono2(mxexit), s_crhpl_opo4(mxexit), s_crhpl_osnh4(mxexit, 4)&
         , &
         s_crhpl_ospo4(mxexit, 4), s_crhpl_iphyto, s_crhpl_izoo, s_crhpl_iorn, s_crhpl_iorp, &
         s_crhpl_iorc, s_crhpl_itorn, s_crhpl_itorp, s_crhpl_itorc, s_crhpl_itotn, s_crhpl_itotp, &
         s_crhpl_pkpm1(7), s_crhpl_pkpm2(7), s_crhpl_pkpm3(6), s_crhpl_pkpm12(7), s_crhpl_pkpm4(6), &
         s_crhpl_pkpm5(5), s_crhpl_pkpm6(4), s_crhpl_pkpm7(7), s_crhpl_pkpm8(4), s_crhpl_pkpm9(4), &
         s_crhpl_pkpm10(5), s_crhpl_pkpm11(8), s_crhpl_pkst1(3), s_crhpl_pkst2(4, 3), s_crhpl_pkst3&
         (7), &
         s_crhpl_pkst4(2), s_crhpl_rophyt, s_crhpl_rozoo, s_crhpl_roorn, s_crhpl_roorp, &
         s_crhpl_roorc, s_crhpl_rotorn, s_crhpl_rotorp, s_crhpl_rotorc, s_crhpl_rototn, &
         s_crhpl_rototp, s_crhpl_ophyt(mxexit), s_crhpl_ozoo(mxexit), s_crhpl_oorn(mxexit), &
         s_crhpl_oorp(mxexit), s_crhpl_oorc(mxexit), s_crhpl_otorn(mxexit), s_crhpl_otorp(mxexit)
   REAL :: s_crhpl_otorc(mxexit), s_crhpl_ototn(mxexit), s_crhpl_ototp(mxexit), &
         s_crhpl_pladdr(3), s_crhpl_pladwt(3), s_crhpl_snkphy, s_crhpl_zoophy, s_crhpl_dthphy, &
         s_crhpl_grophy, s_crhpl_totphy, s_crhpl_grozoo, s_crhpl_dthzoo, s_crhpl_totzoo, &
         s_crhpl_flxbal(3, 4), s_crhpl_grotba, s_crhpl_dthtba, s_crhpl_tottba, s_crhpl_snkorn, &
         s_crhpl_phyorn, s_crhpl_zooorn, s_crhpl_balorn, s_crhpl_totorn, s_crhpl_snkorp, &
         s_crhpl_phyorp, s_crhpl_zooorp, s_crhpl_balorp, s_crhpl_totorp, s_crhpl_snkorc, &
         s_crhpl_phyorc, s_crhpl_zooorc, s_crhpl_balorc, s_crhpl_totorc, s_crhpl_phst(3), &
         s_crhpl_bodco2, s_crhpl_phyco2, s_crhpl_zooco2, s_crhpl_balco2, s_crhpl_benco2, &
         s_crhpl_invco2, s_crhpl_totco2

   PUBLIC :: &
         s_crhpl_hydrfg, s_crhpl_htfg, s_crhpl_sedfg, s_crhpl_plkfg, s_crhpl_phfg, s_crhpl_pflag, s_crhpl_bflag, &
         s_crhpl_uunits, s_crhpl_messu, s_crhpl_msgfl, s_crhpl_rchno, s_crhpl_ndays, s_crhpl_nexits, s_crhpl_dayfg, &
         s_crhpl_mon, s_crhpl_day, s_crhpl_ivl1, s_crhpl_nxtmon, s_crhpl_precfp, s_crhpl_safp, s_crhpl_solfp, &
         s_crhpl_ssedfp, s_crhpl_tamfg, s_crhpl_no2fg, s_crhpl_po4fg, s_crhpl_adnhfg, s_crhpl_adpofg, &
         s_crhpl_rcpkfp, s_crhpl_rctpkx, s_crhpl_plaffp, s_crhpl_placfp, s_crhpl_pladfg, s_crhpl_phyfg, &
         s_crhpl_zoofg, s_crhpl_balfg, s_crhpl_sdltfg, s_crhpl_amrfg, s_crhpl_decfg, s_crhpl_nsfg, s_crhpl_zfood, &
         s_crhpl_bnpfg, s_crhpl_phfxfg, s_crhpl_numbal, s_crhpl_bfixfg, s_crhpl_binvfg, s_crhpl_binvfp, &
         s_crhpl_pkecnt, s_crhpl_pkst3x, s_crhpl_pyfp, s_crhpl_zfp, s_crhpl_bafp, s_crhpl_pyclfp, s_crhpl_baclfp, &
         s_crhpl_tbalfp, s_crhpl_pkst4x, s_crhpl_pkcf1x, s_crhpl_tpkc1x, s_crhpl_pkcf2x, s_crhpl_tpkc2x, &
         s_crhpl_pladdx, s_crhpl_pladwx, s_crhpl_pladpx, s_crhpl_pkcf5x, s_crhpl_pkcf6x, s_crhpl_pkcf7x, &
         s_crhpl_tpkc7x, s_crhpl_pkcf8x, s_crhpl_pkcf9x, s_crhpl_pkc10x, s_crhpl_delt, s_crhpl_delt60, &
         s_crhpl_delts, s_crhpl_prec, s_crhpl_stcor, s_crhpl_sarea, s_crhpl_ro, s_crhpl_srovol, s_crhpl_erovol, &
         s_crhpl_sovol, s_crhpl_eovol, s_crhpl_solrad, s_crhpl_cfsaex, s_crhpl_tw, s_crhpl_ssed, s_crhpl_phval, &
         s_crhpl_depcor, s_crhpl_avdepe, s_crhpl_avvele, s_crhpl_dox, s_crhpl_bod, s_crhpl_cvbn, s_crhpl_cvbo, &
         s_crhpl_cvbp, s_crhpl_cvbpc, s_crhpl_cvbpn, s_crhpl_bpcntc, s_crhpl_anaer, s_crhpl_no3, s_crhpl_tam, &
         s_crhpl_no2, s_crhpl_po4, s_crhpl_nh4, s_crhpl_nh3, s_crhpl_rsnh4, s_crhpl_rspo4, s_crhpl_nuadep, &
         s_crhpl_pkif, s_crhpl_tpkif, s_crhpl_plafxm, s_crhpl_placnm, s_crhpl_cvbc, s_crhpl_cvbcl, s_crhpl_cvnrbo, &
         s_crhpl_cvpb, s_crhpl_ratclp, s_crhpl_nonref, s_crhpl_litsed, s_crhpl_alnpr, s_crhpl_extb, s_crhpl_malgr, &
         s_crhpl_paradf, s_crhpl_cmmlt, s_crhpl_cmmn, s_crhpl_cmmnp, s_crhpl_cmmp, s_crhpl_talgrh, s_crhpl_talgrl, &
         s_crhpl_talgrm, s_crhpl_alr20, s_crhpl_aldh, s_crhpl_aldl, s_crhpl_oxald, s_crhpl_naldh, s_crhpl_paldh, &
         s_crhpl_nmingr, s_crhpl_pmingr, s_crhpl_cmingr, s_crhpl_lmingr, s_crhpl_nminc, s_crhpl_phmxfx, &
         s_crhpl_phfxad, s_crhpl_seed, s_crhpl_mxstay, s_crhpl_oref, s_crhpl_claldh, s_crhpl_physet, &
         s_crhpl_refset, s_crhpl_mzoeat, s_crhpl_zfil20, s_crhpl_zres20, s_crhpl_zd, s_crhpl_oxzd, s_crhpl_tczfil, &
         s_crhpl_tczres, s_crhpl_zexdel, s_crhpl_zomass, s_crhpl_mbal, s_crhpl_cfbalr, s_crhpl_cfbalg, &
         s_crhpl_minbal, s_crhpl_campr, s_crhpl_fravl, s_crhpl_nmaxfx, s_crhpl_mbalgr, s_crhpl_tcbalg, &
         s_crhpl_cmmnb, s_crhpl_cmmpb, s_crhpl_cmmd1, s_crhpl_cmmd2, s_crhpl_cslit, s_crhpl_balr20, s_crhpl_tcbalr, &
         s_crhpl_cslof1, s_crhpl_cslof2, s_crhpl_grores, s_crhpl_cremvl, s_crhpl_cmmbi, s_crhpl_binv, &
         s_crhpl_tcgraz, s_crhpl_binvm, s_crhpl_ctrbq1, s_crhpl_ctrbq2, s_crhpl_cktrb1, s_crhpl_cktrb2, &
         s_crhpl_frrif, s_crhpl_cmmv, s_crhpl_rifcq1, s_crhpl_rifcq2, s_crhpl_rifcq3, s_crhpl_rifvel, &
         s_crhpl_rifdep, s_crhpl_baldep, s_crhpl_balvel, s_crhpl_phyto, s_crhpl_phycla, s_crhpl_limphy, &
         s_crhpl_benal, s_crhpl_balcla, s_crhpl_limbal, s_crhpl_tbenal, s_crhpl_orn, s_crhpl_orp, s_crhpl_orc, &
         s_crhpl_torn, s_crhpl_torp, s_crhpl_torc, s_crhpl_potbod, s_crhpl_zoo, s_crhpl_tn, s_crhpl_tp, &
         s_crhpl_pkcf1, s_crhpl_tpkcf1, s_crhpl_pkcf2, s_crhpl_tpkcf2, s_crhpl_pkcf3, s_crhpl_pkcf4, &
         s_crhpl_pladep, s_crhpl_pkcf5, s_crhpl_pkcf6, s_crhpl_pkcf7, s_crhpl_tpkcf7, s_crhpl_pkcf8, s_crhpl_pkcf9, &
         s_crhpl_pkcf10, s_crhpl_pyco2, s_crhpl_zoco2, s_crhpl_baco2, s_crhpl_co2, s_crhpl_vol, s_crhpl_vols, &
         s_crhpl_datim, s_crhpl_ipyfp, s_crhpl_izfp, s_crhpl_ionfp, s_crhpl_iopfp, s_crhpl_iocfp, s_crhpl_pkfg, &
         s_crhpl_ibod, s_crhpl_robod, s_crhpl_obod, s_crhpl_readox, s_crhpl_boddox, s_crhpl_bendox, s_crhpl_nitdox, &
         s_crhpl_phydox, s_crhpl_zoodox, s_crhpl_baldox, s_crhpl_totdox, s_crhpl_decbod, s_crhpl_bnrbod, &
         s_crhpl_snkbod, s_crhpl_denbod, s_crhpl_phybod, s_crhpl_zoobod, s_crhpl_balbod, s_crhpl_totbod, &
         s_crhpl_ino3, s_crhpl_itam, s_crhpl_ino2, s_crhpl_ipo4, s_crhpl_isnh4, s_crhpl_ispo4, s_crhpl_rono3, &
         s_crhpl_rotam, s_crhpl_rono2, s_crhpl_ropo4, s_crhpl_rosnh4, s_crhpl_rospo4, s_crhpl_nitno3, &
         s_crhpl_denno3, s_crhpl_bodno3, s_crhpl_phyno3, s_crhpl_zoono3, s_crhpl_balno3, s_crhpl_totno3, &
         s_crhpl_nittam, s_crhpl_volnh3, s_crhpl_bnrtam, s_crhpl_bodtam, s_crhpl_phytam, s_crhpl_zootam, &
         s_crhpl_baltam, s_crhpl_tottam, s_crhpl_bnrpo4, s_crhpl_bodpo4, s_crhpl_phypo4, s_crhpl_zoopo4, &
         s_crhpl_balpo4, s_crhpl_totpo4, s_crhpl_ono3, s_crhpl_otam, s_crhpl_ono2, s_crhpl_opo4, s_crhpl_osnh4, &
         s_crhpl_ospo4, s_crhpl_iphyto, s_crhpl_izoo, s_crhpl_iorn, s_crhpl_iorp, s_crhpl_iorc, s_crhpl_itorn, &
         s_crhpl_itorp, s_crhpl_itorc, s_crhpl_itotn, s_crhpl_itotp, s_crhpl_pkpm1, s_crhpl_pkpm2, s_crhpl_pkpm3, &
         s_crhpl_pkpm12, s_crhpl_pkpm4, s_crhpl_pkpm5, s_crhpl_pkpm6, s_crhpl_pkpm7, s_crhpl_pkpm8, s_crhpl_pkpm9, &
         s_crhpl_pkpm10, s_crhpl_pkpm11, s_crhpl_pkst1, s_crhpl_pkst2, s_crhpl_pkst3, s_crhpl_pkst4, &
         s_crhpl_rophyt, s_crhpl_rozoo, s_crhpl_roorn, s_crhpl_roorp, s_crhpl_roorc, s_crhpl_rotorn, &
         s_crhpl_rotorp, s_crhpl_rotorc, s_crhpl_rototn, s_crhpl_rototp, s_crhpl_ophyt, s_crhpl_ozoo, s_crhpl_oorn, &
         s_crhpl_oorp, s_crhpl_oorc, s_crhpl_otorn, s_crhpl_otorp, s_crhpl_otorc, s_crhpl_ototn, s_crhpl_ototp, &
         s_crhpl_pladdr, s_crhpl_pladwt, s_crhpl_snkphy, s_crhpl_zoophy, s_crhpl_dthphy, s_crhpl_grophy, &
         s_crhpl_totphy, s_crhpl_grozoo, s_crhpl_dthzoo, s_crhpl_totzoo, s_crhpl_flxbal, s_crhpl_grotba, &
         s_crhpl_dthtba, s_crhpl_tottba, s_crhpl_snkorn, s_crhpl_phyorn, s_crhpl_zooorn, s_crhpl_balorn, &
         s_crhpl_totorn, s_crhpl_snkorp, s_crhpl_phyorp, s_crhpl_zooorp, s_crhpl_balorp, s_crhpl_totorp, &
         s_crhpl_snkorc, s_crhpl_phyorc, s_crhpl_zooorc, s_crhpl_balorc, s_crhpl_totorc

   EQUIVALENCE &
         (s_crhpl_hydrfg, hspf_scratch_storage(1)), (s_crhpl_adfg, hspf_scratch_storage(2)), &
         (s_crhpl_consfg, hspf_scratch_storage(3)), (s_crhpl_htfg, hspf_scratch_storage(4)), &
         (s_crhpl_sedfg, hspf_scratch_storage(5)), (s_crhpl_gqfg, hspf_scratch_storage(6)), &
         (s_crhpl_oxfg, hspf_scratch_storage(7)), (s_crhpl_nutfg, hspf_scratch_storage(8)), &
         (s_crhpl_plkfg, hspf_scratch_storage(9)), (s_crhpl_phfg, hspf_scratch_storage(10)), &
         (s_crhpl_acidfg, hspf_scratch_storage(11)), (s_crhpl_dumz, hspf_scratch_storage(12)), &
         (s_crhpl_pflag, hspf_scratch_storage(14)), (s_crhpl_bflag, hspf_scratch_storage(25)), &
         (s_crhpl_dumy, hspf_scratch_storage(36)), (s_crhpl_pivl, hspf_scratch_storage(37)), &
         (s_crhpl_bivl, hspf_scratch_storage(38)), (s_crhpl_pyrend, hspf_scratch_storage(39)), &
         (s_crhpl_byrend, hspf_scratch_storage(40)), (s_crhpl_rchpfg, hspf_scratch_storage(41)), &
         (s_crhpl_rchbfg, hspf_scratch_storage(42)), (s_crhpl_uunits, hspf_scratch_storage(43)), &
         (s_crhpl_iunits, hspf_scratch_storage(44)), (s_crhpl_ounits, hspf_scratch_storage(45)), &
         (s_crhpl_punit, hspf_scratch_storage(46)), (s_crhpl_bunit, hspf_scratch_storage(48)), &
         (s_crhpl_messu, hspf_scratch_storage(50)), (s_crhpl_msgfl, hspf_scratch_storage(51)), &
         (s_crhpl_rchno, hspf_scratch_storage(52)), (s_crhpl_rchid, hspf_scratch_storage(53)), &
         (s_crhpl_delt, hspf_scratch_storage(58)), (s_crhpl_delt60, hspf_scratch_storage(59)), &
         (s_crhpl_delts, hspf_scratch_storage(60)), (s_crhpl_nday, hspf_scratch_storage(61)), &
         (s_crhpl_ndays, hspf_scratch_storage(73)), (s_crhpl_lkfg, hspf_scratch_storage(74)), &
         (s_crhpl_nexits, hspf_scratch_storage(75)), (s_crhpl_hrfg, hspf_scratch_storage(76)), &
         (s_crhpl_dayfg, hspf_scratch_storage(77)), (s_crhpl_stfg, hspf_scratch_storage(78)), &
         (s_crhpl_edayfg, hspf_scratch_storage(79)), (s_crhpl_emonfg, hspf_scratch_storage(80)), &
         (s_crhpl_epyrfg, hspf_scratch_storage(81)), (s_crhpl_ebyrfg, hspf_scratch_storage(82)), &
         (s_crhpl_yr, hspf_scratch_storage(83)), (s_crhpl_mon, hspf_scratch_storage(84)), &
         (s_crhpl_day, hspf_scratch_storage(85)), (s_crhpl_hr, hspf_scratch_storage(86)), &
         (s_crhpl_min, hspf_scratch_storage(87)), (s_crhpl_ivl, hspf_scratch_storage(88)), &
         (s_crhpl_ivl1, hspf_scratch_storage(89)), (s_crhpl_pivlno, hspf_scratch_storage(90)), &
         (s_crhpl_bivlno, hspf_scratch_storage(91)), (s_crhpl_nxtmon, hspf_scratch_storage(92)), &
         (s_crhpl_spafp, hspf_scratch_storage(93)), (s_crhpl_spaknd, hspf_scratch_storage(94)), &
         (s_crhpl_spivl, hspf_scratch_storage(95)), (s_crhpl_spopno, hspf_scratch_storage(96)), &
         (s_crhpl_spout, hspf_scratch_storage(97)), (s_crhpl_spnund, hspf_scratch_storage(98)), &
         (s_crhpl_dumgen, hspf_scratch_storage(99)), (s_crhpl_dum1, hspf_scratch_storage(112)), &
         (s_crhpl_prec, hspf_scratch_storage(617)), (s_crhpl_dum2, hspf_scratch_storage(618)), &
         (s_crhpl_precfp, hspf_scratch_storage(825)), (s_crhpl_dum3, hspf_scratch_storage(826)), &
         (s_crhpl_stcor, hspf_scratch_storage(3862)), (s_crhpl_dum4, hspf_scratch_storage(3863)), &
         (s_crhpl_vol, hspf_scratch_storage(3877)), (s_crhpl_vols, hspf_scratch_storage(3879)), &
         (s_crhpl_dum5, hspf_scratch_storage(3881)), (s_crhpl_sarea, hspf_scratch_storage(4596)), &
         (s_crhpl_dum6, hspf_scratch_storage(4597)), (s_crhpl_ro, hspf_scratch_storage(4601)), &
         (s_crhpl_dum7, hspf_scratch_storage(4602)), (s_crhpl_volfp, hspf_scratch_storage(4704)), &
         (s_crhpl_dum8, hspf_scratch_storage(4705)), (s_crhpl_safp, hspf_scratch_storage(5310)), &
         (s_crhpl_dum9, hspf_scratch_storage(5311)), (s_crhpl_srovol, hspf_scratch_storage(13396)), &
         (s_crhpl_erovol, hspf_scratch_storage(13397)), (s_crhpl_sovol, hspf_scratch_storage(13398)&
         ), &
         (s_crhpl_eovol, hspf_scratch_storage(13403)), (s_crhpl_dum10, hspf_scratch_storage(13408))&
         , &
         (s_crhpl_solrad, hspf_scratch_storage(14504)), (s_crhpl_dum11, hspf_scratch_storage(14505)&
         ), &
         (s_crhpl_solfp, hspf_scratch_storage(14512)), (s_crhpl_dum12, hspf_scratch_storage(14513))&
         , &
         (s_crhpl_elev, hspf_scratch_storage(14522)), (s_crhpl_dum13, hspf_scratch_storage(14523)), &
         (s_crhpl_cfsaex, hspf_scratch_storage(14524)), (s_crhpl_dum14, hspf_scratch_storage(14525)&
         ), &
         (s_crhpl_tw, hspf_scratch_storage(14783)), (s_crhpl_dum15, hspf_scratch_storage(14784)), &
         (s_crhpl_twfp, hspf_scratch_storage(14785)), (s_crhpl_dum16, hspf_scratch_storage(14786)), &
         (s_crhpl_ssed, hspf_scratch_storage(14977)), (s_crhpl_dum17, hspf_scratch_storage(14981)), &
         (s_crhpl_ssedfp, hspf_scratch_storage(14995)), (s_crhpl_dum18, hspf_scratch_storage(14999)&
         ), &
         (s_crhpl_phval, hspf_scratch_storage(15353)), (s_crhpl_dum19, hspf_scratch_storage(15354))&
         , &
         (s_crhpl_depcor, hspf_scratch_storage(19592)), &
         (s_crhpl_avdepe, hspf_scratch_storage(19593)), &
         (s_crhpl_avvele, hspf_scratch_storage(19594)), (s_crhpl_oxif, hspf_scratch_storage(19595))&
         , &
         (s_crhpl_dum20, hspf_scratch_storage(19605)), (s_crhpl_dox, hspf_scratch_storage(19628)), &
         (s_crhpl_bod, hspf_scratch_storage(19629)), (s_crhpl_dum21, hspf_scratch_storage(19630)), &
         (s_crhpl_oxcf1, hspf_scratch_storage(19644)), (s_crhpl_dum22, hspf_scratch_storage(19654))&
         , &
         (s_crhpl_oxcf2, hspf_scratch_storage(19658)), (s_crhpl_dum23, hspf_scratch_storage(19708))&
         , &
         (s_crhpl_oxcf3, hspf_scratch_storage(19718)), (s_crhpl_oxcf4, hspf_scratch_storage(19763))&
         , &
         (s_crhpl_dum24, hspf_scratch_storage(19803)), (s_crhpl_nuif1, hspf_scratch_storage(19820))&
         , &
         (s_crhpl_nuif2, hspf_scratch_storage(19840)), (s_crhpl_dum25, hspf_scratch_storage(19880))&
         , &
         (s_crhpl_tamfg, hspf_scratch_storage(19922)), (s_crhpl_no2fg, hspf_scratch_storage(19923))&
         , &
         (s_crhpl_po4fg, hspf_scratch_storage(19924)), (s_crhpl_dum26, hspf_scratch_storage(19925))&
         , &
         (s_crhpl_adnhfg, hspf_scratch_storage(19927)), &
         (s_crhpl_adpofg, hspf_scratch_storage(19928)), &
         (s_crhpl_dum27, hspf_scratch_storage(19929)), (s_crhpl_cvbn, hspf_scratch_storage(20001)), &
         (s_crhpl_cvbo, hspf_scratch_storage(20002)), (s_crhpl_cvbp, hspf_scratch_storage(20003)), &
         (s_crhpl_cvbpc, hspf_scratch_storage(20004)), (s_crhpl_cvbpn, hspf_scratch_storage(20005))&
         , &
         (s_crhpl_bpcntc, hspf_scratch_storage(20006)), (s_crhpl_dum28, hspf_scratch_storage(20007)&
         ), &
         (s_crhpl_anaer, hspf_scratch_storage(20014)), (s_crhpl_dum29, hspf_scratch_storage(20015))&
         , &
         (s_crhpl_no3, hspf_scratch_storage(20040)), (s_crhpl_tam, hspf_scratch_storage(20041)), &
         (s_crhpl_no2, hspf_scratch_storage(20042)), (s_crhpl_po4, hspf_scratch_storage(20043)), &
         (s_crhpl_nh4, hspf_scratch_storage(20044)), (s_crhpl_nh3, hspf_scratch_storage(20045)), &
         (s_crhpl_dum30, hspf_scratch_storage(20046)), (s_crhpl_rsnh4, hspf_scratch_storage(20058))&
         , &
         (s_crhpl_rspo4, hspf_scratch_storage(20070)), (s_crhpl_dum31, hspf_scratch_storage(20082))&
         , &
         (s_crhpl_nucf1, hspf_scratch_storage(20148)), (s_crhpl_nucf2, hspf_scratch_storage(20168))&
         , &
         (s_crhpl_tnucf1, hspf_scratch_storage(20208)), (s_crhpl_dum32, hspf_scratch_storage(20212)&
         ), &
         (s_crhpl_nucf4, hspf_scratch_storage(20252)), (s_crhpl_nucf5, hspf_scratch_storage(20287))&
         , &
         (s_crhpl_nucf6, hspf_scratch_storage(20327)), (s_crhpl_nucf7, hspf_scratch_storage(20332))&
         , &
         (s_crhpl_dum33, hspf_scratch_storage(20362)), (s_crhpl_nucf9, hspf_scratch_storage(20402))&
         , &
         (s_crhpl_nucf10, hspf_scratch_storage(20502)), &
         (s_crhpl_tnucf2, hspf_scratch_storage(20702)), &
         (s_crhpl_dum34, hspf_scratch_storage(20722)), (s_crhpl_nuadep, hspf_scratch_storage(20753)&
         ), &
         (s_crhpl_dum35, hspf_scratch_storage(20756)), (s_crhpl_pkif, hspf_scratch_storage(20899)), &
         (s_crhpl_pkifx, hspf_scratch_storage(20924)), (s_crhpl_rcpkfp, hspf_scratch_storage(20929)&
         ), &
         (s_crhpl_tpkif, hspf_scratch_storage(20934)), (s_crhpl_rctpkx, hspf_scratch_storage(20959)&
         ), &
         (s_crhpl_plaffp, hspf_scratch_storage(20964)), &
         (s_crhpl_placfp, hspf_scratch_storage(20967)), &
         (s_crhpl_pladfg, hspf_scratch_storage(20970)), (s_crhpl_phyfg, hspf_scratch_storage(20976)&
         ), &
         (s_crhpl_zoofg, hspf_scratch_storage(20977)), (s_crhpl_balfg, hspf_scratch_storage(20978))&
         , &
         (s_crhpl_sdltfg, hspf_scratch_storage(20979)), (s_crhpl_amrfg, hspf_scratch_storage(20980)&
         ), &
         (s_crhpl_decfg, hspf_scratch_storage(20981)), (s_crhpl_nsfg, hspf_scratch_storage(20982)), &
         (s_crhpl_zfood, hspf_scratch_storage(20983)), (s_crhpl_bnpfg, hspf_scratch_storage(20984))&
         , &
         (s_crhpl_phfxfg, hspf_scratch_storage(20985)), &
         (s_crhpl_numbal, hspf_scratch_storage(20986)), &
         (s_crhpl_bfixfg, hspf_scratch_storage(20987)), &
         (s_crhpl_binvfg, hspf_scratch_storage(20991)), &
         (s_crhpl_plafxm, hspf_scratch_storage(20992)), &
         (s_crhpl_placnm, hspf_scratch_storage(21028)), &
         (s_crhpl_cvbc, hspf_scratch_storage(21064)), (s_crhpl_cvbcl, hspf_scratch_storage(21065)), &
         (s_crhpl_cvnrbo, hspf_scratch_storage(21066)), &
         (s_crhpl_cvpb, hspf_scratch_storage(21067)), &
         (s_crhpl_ratclp, hspf_scratch_storage(21068)), &
         (s_crhpl_nonref, hspf_scratch_storage(21069)), &
         (s_crhpl_litsed, hspf_scratch_storage(21070)), (s_crhpl_alnpr, hspf_scratch_storage(21071)&
         ), &
         (s_crhpl_extb, hspf_scratch_storage(21072)), (s_crhpl_malgr, hspf_scratch_storage(21073)), &
         (s_crhpl_paradf, hspf_scratch_storage(21074)), (s_crhpl_cmmlt, hspf_scratch_storage(21075)&
         ), &
         (s_crhpl_cmmn, hspf_scratch_storage(21076)), (s_crhpl_cmmnp, hspf_scratch_storage(21077)), &
         (s_crhpl_cmmp, hspf_scratch_storage(21078)), (s_crhpl_talgrh, hspf_scratch_storage(21079))&
         , &
         (s_crhpl_talgrl, hspf_scratch_storage(21080)), &
         (s_crhpl_talgrm, hspf_scratch_storage(21081)), &
         (s_crhpl_alr20, hspf_scratch_storage(21082)), (s_crhpl_aldh, hspf_scratch_storage(21083)), &
         (s_crhpl_aldl, hspf_scratch_storage(21084)), (s_crhpl_oxald, hspf_scratch_storage(21085)), &
         (s_crhpl_naldh, hspf_scratch_storage(21086)), (s_crhpl_paldh, hspf_scratch_storage(21087))&
         , &
         (s_crhpl_nmingr, hspf_scratch_storage(21088)), &
         (s_crhpl_pmingr, hspf_scratch_storage(21089)), &
         (s_crhpl_cmingr, hspf_scratch_storage(21090)), &
         (s_crhpl_lmingr, hspf_scratch_storage(21091)), &
         (s_crhpl_nminc, hspf_scratch_storage(21092)), (s_crhpl_phmxfx, hspf_scratch_storage(21093)&
         ), &
         (s_crhpl_phfxad, hspf_scratch_storage(21094)), (s_crhpl_seed, hspf_scratch_storage(21095))&
         , &
         (s_crhpl_mxstay, hspf_scratch_storage(21096)), (s_crhpl_oref, hspf_scratch_storage(21097))&
         , &
         (s_crhpl_claldh, hspf_scratch_storage(21098)), &
         (s_crhpl_physet, hspf_scratch_storage(21099)), &
         (s_crhpl_refset, hspf_scratch_storage(21100)), &
         (s_crhpl_mzoeat, hspf_scratch_storage(21101)), &
         (s_crhpl_zfil20, hspf_scratch_storage(21102)), &
         (s_crhpl_zres20, hspf_scratch_storage(21103)), &
         (s_crhpl_zd, hspf_scratch_storage(21104)), (s_crhpl_oxzd, hspf_scratch_storage(21105)), &
         (s_crhpl_tczfil, hspf_scratch_storage(21106)), &
         (s_crhpl_tczres, hspf_scratch_storage(21107)), &
         (s_crhpl_zexdel, hspf_scratch_storage(21108)), &
         (s_crhpl_zomass, hspf_scratch_storage(21109)), &
         (s_crhpl_mbal, hspf_scratch_storage(21110)), (s_crhpl_cfbalr, hspf_scratch_storage(21111))&
         , &
         (s_crhpl_cfbalg, hspf_scratch_storage(21112)), &
         (s_crhpl_minbal, hspf_scratch_storage(21113)), &
         (s_crhpl_campr, hspf_scratch_storage(21114)), (s_crhpl_fravl, hspf_scratch_storage(21115))&
         , &
         (s_crhpl_nmaxfx, hspf_scratch_storage(21116)), &
         (s_crhpl_mbalgr, hspf_scratch_storage(21117)), &
         (s_crhpl_tcbalg, hspf_scratch_storage(21121)), (s_crhpl_cmmnb, hspf_scratch_storage(21125)&
         ), &
         (s_crhpl_cmmpb, hspf_scratch_storage(21129)), (s_crhpl_cmmd1, hspf_scratch_storage(21133))&
         , &
         (s_crhpl_cmmd2, hspf_scratch_storage(21137)), (s_crhpl_cslit, hspf_scratch_storage(21141))&
         , &
         (s_crhpl_balr20, hspf_scratch_storage(21145)), &
         (s_crhpl_tcbalr, hspf_scratch_storage(21149)), &
         (s_crhpl_cslof1, hspf_scratch_storage(21153)), &
         (s_crhpl_cslof2, hspf_scratch_storage(21157)), &
         (s_crhpl_grores, hspf_scratch_storage(21161)), &
         (s_crhpl_cremvl, hspf_scratch_storage(21165)), &
         (s_crhpl_cmmbi, hspf_scratch_storage(21166)), (s_crhpl_binv, hspf_scratch_storage(21167)), &
         (s_crhpl_tcgraz, hspf_scratch_storage(21168)), &
         (s_crhpl_binvfp, hspf_scratch_storage(21169)), &
         (s_crhpl_binvm, hspf_scratch_storage(21170)), (s_crhpl_ctrbq1, hspf_scratch_storage(21182)&
         ), &
         (s_crhpl_ctrbq2, hspf_scratch_storage(21183)), &
         (s_crhpl_cktrb1, hspf_scratch_storage(21184)), &
         (s_crhpl_cktrb2, hspf_scratch_storage(21185)), (s_crhpl_frrif, hspf_scratch_storage(21186)&
         ), &
         (s_crhpl_cmmv, hspf_scratch_storage(21187)), (s_crhpl_rifcq1, hspf_scratch_storage(21188))&
         , &
         (s_crhpl_rifcq2, hspf_scratch_storage(21189)), &
         (s_crhpl_rifcq3, hspf_scratch_storage(21190)), &
         (s_crhpl_rifvel, hspf_scratch_storage(21191)), &
         (s_crhpl_rifdep, hspf_scratch_storage(21195)), &
         (s_crhpl_pkecnt, hspf_scratch_storage(21199)), (s_crhpl_jdat, hspf_scratch_storage(21203))&
         , &
         (s_crhpl_baldep, hspf_scratch_storage(21204)), &
         (s_crhpl_balvel, hspf_scratch_storage(21205)), &
         (s_crhpl_phyto, hspf_scratch_storage(21206)), (s_crhpl_phycla, hspf_scratch_storage(21207)&
         ), &
         (s_crhpl_limphy, hspf_scratch_storage(21208)), (s_crhpl_benal, hspf_scratch_storage(21209)&
         ), &
         (s_crhpl_balcla, hspf_scratch_storage(21213)), &
         (s_crhpl_limbal, hspf_scratch_storage(21217)), &
         (s_crhpl_tbenal, hspf_scratch_storage(21221)), (s_crhpl_orn, hspf_scratch_storage(21223)), &
         (s_crhpl_orp, hspf_scratch_storage(21224)), (s_crhpl_orc, hspf_scratch_storage(21225)), &
         (s_crhpl_torn, hspf_scratch_storage(21226)), (s_crhpl_torp, hspf_scratch_storage(21227)), &
         (s_crhpl_torc, hspf_scratch_storage(21228)), (s_crhpl_potbod, hspf_scratch_storage(21229))&
         , &
         (s_crhpl_zoo, hspf_scratch_storage(21230)), (s_crhpl_tn, hspf_scratch_storage(21231)), &
         (s_crhpl_tp, hspf_scratch_storage(21232)), (s_crhpl_pkst3x, hspf_scratch_storage(21233)), &
         (s_crhpl_pyfp, hspf_scratch_storage(21240)), (s_crhpl_zfp, hspf_scratch_storage(21241)), &
         (s_crhpl_bafp, hspf_scratch_storage(21242)), (s_crhpl_pyclfp, hspf_scratch_storage(21246))&
         , &
         (s_crhpl_baclfp, hspf_scratch_storage(21247)), &
         (s_crhpl_tbalfp, hspf_scratch_storage(21251)), &
         (s_crhpl_pkst4x, hspf_scratch_storage(21253)), (s_crhpl_pkcf1, hspf_scratch_storage(21255)&
         ), &
         (s_crhpl_tpkcf1, hspf_scratch_storage(21280)), (s_crhpl_pkcf2, hspf_scratch_storage(21305)&
         ), &
         (s_crhpl_tpkcf2, hspf_scratch_storage(21430)), (s_crhpl_pkcf3, hspf_scratch_storage(21555)&
         ), &
         (s_crhpl_pkcf4, hspf_scratch_storage(21570)), (s_crhpl_pladep, hspf_scratch_storage(21585)&
         ), &
         (s_crhpl_pkcf5, hspf_scratch_storage(21588)), (s_crhpl_pkcf6, hspf_scratch_storage(21613))&
         , &
         (s_crhpl_pkcf7, hspf_scratch_storage(21628)), (s_crhpl_tpkcf7, hspf_scratch_storage(21688)&
         ), &
         (s_crhpl_pkcf8, hspf_scratch_storage(21703)), (s_crhpl_pkcf9, hspf_scratch_storage(21728))&
         , &
         (s_crhpl_pkcf10, hspf_scratch_storage(21753)), (s_crhpl_pyco2, hspf_scratch_storage(21778)&
         ), &
         (s_crhpl_zoco2, hspf_scratch_storage(21779)), (s_crhpl_baco2, hspf_scratch_storage(21780))&
         , &
         (s_crhpl_pkcf1x, hspf_scratch_storage(21781)), &
         (s_crhpl_tpkc1x, hspf_scratch_storage(21786)), &
         (s_crhpl_pkcf2x, hspf_scratch_storage(21791)), &
         (s_crhpl_tpkc2x, hspf_scratch_storage(21816)), &
         (s_crhpl_pladdx, hspf_scratch_storage(21841)), &
         (s_crhpl_pladwx, hspf_scratch_storage(21844)), &
         (s_crhpl_pladpx, hspf_scratch_storage(21847)), &
         (s_crhpl_pkcf5x, hspf_scratch_storage(21850)), &
         (s_crhpl_pkcf6x, hspf_scratch_storage(21855)), &
         (s_crhpl_pkcf7x, hspf_scratch_storage(21858)), &
         (s_crhpl_tpkc7x, hspf_scratch_storage(21870)), &
         (s_crhpl_pkcf8x, hspf_scratch_storage(21873)), &
         (s_crhpl_pkcf9x, hspf_scratch_storage(21878)), &
         (s_crhpl_pkc10x, hspf_scratch_storage(21883)), &
         (s_crhpl_dum36, hspf_scratch_storage(21888)), (s_crhpl_tic, hspf_scratch_storage(21909)), &
         (s_crhpl_co2, hspf_scratch_storage(21910)), (s_crhpl_dum37, hspf_scratch_storage(21911)), &
         (s_crhpl_phcf3, hspf_scratch_storage(21989)), (s_crhpl_dumrch, hspf_scratch_storage(22024))
   EQUIVALENCE(s_crhpl_asvec, s_crhpl_hydrfg), (s_crhpl_unit, s_crhpl_uunits), (s_crhpl_timfg, &
         s_crhpl_hrfg), (s_crhpl_datim, s_crhpl_yr), (s_crhpl_ibod, s_crhpl_oxif(2, 1)), (&
         s_crhpl_oxst, &
         s_crhpl_dox), (s_crhpl_robod, s_crhpl_oxcf1(2, 1)), (s_crhpl_obod, &
         s_crhpl_oxcf2(1, 2, 1)), (s_crhpl_readox, s_crhpl_oxcf3(1, 1)), (s_crhpl_boddox, &
         s_crhpl_oxcf3(2, 1)), (s_crhpl_bendox, s_crhpl_oxcf3(3, 1)), (s_crhpl_nitdox, &
         s_crhpl_oxcf3(4, 1)), (s_crhpl_phydox, s_crhpl_oxcf3(5, 1)), (s_crhpl_zoodox, &
         s_crhpl_oxcf3(6, 1)), (s_crhpl_baldox, s_crhpl_oxcf3(7, 1)), (s_crhpl_totdox, &
         s_crhpl_oxcf3(8, 1)), (s_crhpl_decbod, s_crhpl_oxcf4(1, 1)), (s_crhpl_bnrbod, &
         s_crhpl_oxcf4(2, 1)), (s_crhpl_snkbod, s_crhpl_oxcf4(3, 1)), (s_crhpl_denbod, &
         s_crhpl_oxcf4(4, 1)), (s_crhpl_phybod, s_crhpl_oxcf4(5, 1)), (s_crhpl_zoobod, &
         s_crhpl_oxcf4(6, 1))
   EQUIVALENCE(s_crhpl_balbod, s_crhpl_oxcf4(7, 1)), (s_crhpl_totbod, s_crhpl_oxcf4(8, 1)), (&
         s_crhpl_ino3, &
         s_crhpl_nuif1(1, 1)), (s_crhpl_itam, s_crhpl_nuif1(2, 1)), (s_crhpl_ino2, &
         s_crhpl_nuif1(3, 1)), (s_crhpl_ipo4, s_crhpl_nuif1(4, 1)), &
         (s_crhpl_isnh4, s_crhpl_nuif2(1, 1, 1)), &
         (s_crhpl_ispo4, s_crhpl_nuif2(1, 2, 1)), (s_crhpl_nupm1, s_crhpl_tamfg), (s_crhpl_dnust, &
         s_crhpl_no3&
         ), (s_crhpl_rono3, s_crhpl_nucf1(1, 1)), (s_crhpl_rotam, &
         s_crhpl_nucf1(2, 1)), (s_crhpl_rono2, s_crhpl_nucf1(3, 1)), (s_crhpl_ropo4, s_crhpl_nucf1(&
         4, 1)), (&
         s_crhpl_rosnh4, s_crhpl_nucf2(1, 1, 1)), (s_crhpl_rospo4, s_crhpl_nucf2(1, 2, 1)), (&
         s_crhpl_nitno3, &
         s_crhpl_nucf4(1, 1)), (s_crhpl_denno3, s_crhpl_nucf4(2, 1)), (s_crhpl_bodno3, &
         s_crhpl_nucf4(3, 1)), &
         (s_crhpl_phyno3, s_crhpl_nucf4(4, 1)), (s_crhpl_zoono3, s_crhpl_nucf4(5, 1))
   EQUIVALENCE(s_crhpl_balno3, s_crhpl_nucf4(6, 1)), (s_crhpl_totno3, s_crhpl_nucf4(7, 1)), (&
         s_crhpl_nittam, &
         s_crhpl_nucf5(1, 1)), (s_crhpl_volnh3, s_crhpl_nucf5(2, 1)), (s_crhpl_bnrtam, &
         s_crhpl_nucf5(3, 1)), &
         (s_crhpl_bodtam, s_crhpl_nucf5(4, 1)), (s_crhpl_phytam, s_crhpl_nucf5(5, 1)), (&
         s_crhpl_zootam, &
         s_crhpl_nucf5(6, 1)), (s_crhpl_baltam, s_crhpl_nucf5(7, 1)), (s_crhpl_tottam, &
         s_crhpl_nucf5(8, 1)), &
         (s_crhpl_bnrpo4, s_crhpl_nucf7(1, 1)), (s_crhpl_bodpo4, s_crhpl_nucf7(2, 1)), (&
         s_crhpl_phypo4, &
         s_crhpl_nucf7(3, 1)), (s_crhpl_zoopo4, s_crhpl_nucf7(4, 1)), (s_crhpl_balpo4, &
         s_crhpl_nucf7(5, 1)), &
         (s_crhpl_totpo4, s_crhpl_nucf7(6, 1)), (s_crhpl_ono3, s_crhpl_nucf9(1, 1, 1)), (&
         s_crhpl_otam, &
         s_crhpl_nucf9(1, 2, 1)), (s_crhpl_ono2, &
         s_crhpl_nucf9(1, 3, 1)), (s_crhpl_opo4, s_crhpl_nucf9(1, 4, 1))
   EQUIVALENCE(s_crhpl_osnh4, s_crhpl_nucf10(1, 1, 1, 1)), (s_crhpl_ospo4, s_crhpl_nucf10(1, 1, 2, &
         1)), (s_crhpl_iphyto, s_crhpl_pkif(1, 1)), (s_crhpl_izoo, s_crhpl_pkif(2, 1)), (&
         s_crhpl_iorn, &
         s_crhpl_pkif(3, 1)), (s_crhpl_iorp, s_crhpl_pkif(4, 1)), (s_crhpl_iorc, &
         s_crhpl_pkif(5, 1)), (s_crhpl_ipyfp, s_crhpl_pkifx(1)), (s_crhpl_izfp, s_crhpl_pkifx(2)), &
         (s_crhpl_ionfp, s_crhpl_pkifx(3)), (s_crhpl_iopfp, s_crhpl_pkifx(4)), (s_crhpl_iocfp, &
         s_crhpl_pkifx(5)), (s_crhpl_itorn, s_crhpl_tpkif(1, 1)), (s_crhpl_itorp, s_crhpl_tpkif(2, &
         1)), (s_crhpl_itorc, s_crhpl_tpkif(3, 1)), (s_crhpl_itotn, s_crhpl_tpkif(4, 1)), (&
         s_crhpl_itotp, &
         s_crhpl_tpkif(5, 1)), (s_crhpl_pkfg, s_crhpl_phyfg), (s_crhpl_pkpm1, &
         s_crhpl_ratclp), (s_crhpl_pkpm2, s_crhpl_cmmlt), (s_crhpl_pkpm3, s_crhpl_alr20), (&
         s_crhpl_pkpm12, &
         s_crhpl_nmingr), (s_crhpl_pkpm4, s_crhpl_seed)
   EQUIVALENCE(s_crhpl_pkpm5, s_crhpl_mzoeat), (s_crhpl_pkpm6, s_crhpl_tczfil), (s_crhpl_pkpm7, &
         s_crhpl_mbal), (s_crhpl_pkpm8, s_crhpl_cremvl), (s_crhpl_pkpm9, s_crhpl_ctrbq1), (&
         s_crhpl_pkpm10, &
         s_crhpl_frrif), (s_crhpl_pkpm11, s_crhpl_rifvel), (s_crhpl_pkst1, &
         s_crhpl_phyto), (s_crhpl_pkst2, s_crhpl_benal), (s_crhpl_pkst3, s_crhpl_orn), (&
         s_crhpl_pkst4, &
         s_crhpl_tn), (s_crhpl_onfp, s_crhpl_pkst3x(1)), (s_crhpl_opfp, &
         s_crhpl_pkst3x(2)), (s_crhpl_ocfp, s_crhpl_pkst3x(3)), (s_crhpl_tonfp, s_crhpl_pkst3x(4)), &
         (s_crhpl_topfp, s_crhpl_pkst3x(5)), (s_crhpl_tocfp, s_crhpl_pkst3x(6)), (s_crhpl_podfp, &
         s_crhpl_pkst3x(7)), (s_crhpl_tnfp, s_crhpl_pkst4x(1)), (s_crhpl_tpfp, s_crhpl_pkst4x(2)), &
         (s_crhpl_rophyt, s_crhpl_pkcf1(1, 1)), (s_crhpl_rozoo, s_crhpl_pkcf1(2, 1)), (&
         s_crhpl_roorn, &
         s_crhpl_pkcf1(3, 1)), (s_crhpl_roorp, s_crhpl_pkcf1(4, 1))
   EQUIVALENCE(s_crhpl_roorc, s_crhpl_pkcf1(5, 1)), (s_crhpl_rotorn, s_crhpl_tpkcf1(1, 1)), (&
         s_crhpl_rotorp, &
         s_crhpl_tpkcf1(2, 1)), (s_crhpl_rotorc, s_crhpl_tpkcf1(3, 1)), (s_crhpl_rototn, &
         s_crhpl_tpkcf1(4, 1)&
         ), (s_crhpl_rototp, s_crhpl_tpkcf1(5, 1)), (s_crhpl_ophyt, s_crhpl_pkcf2(1, 1, 1)), (&
         s_crhpl_ozoo, &
         s_crhpl_pkcf2(1, 2, 1)), (s_crhpl_oorn, s_crhpl_pkcf2(1, 3, 1)), (s_crhpl_oorp, &
         s_crhpl_pkcf2(1, 4, &
         1)), (s_crhpl_oorc, s_crhpl_pkcf2(1, 5, 1)), (s_crhpl_otorn, s_crhpl_tpkcf2(1, 1, 1)), (&
         s_crhpl_otorp, s_crhpl_tpkcf2(1, 2, 1)), (s_crhpl_otorc, s_crhpl_tpkcf2(1, 3, 1)), (&
         s_crhpl_ototn, &
         s_crhpl_tpkcf2(1, 4, 1)), (s_crhpl_ototp, s_crhpl_tpkcf2(1, 5, 1)), (s_crhpl_pladdr, &
         s_crhpl_pkcf3(1, 1)), (s_crhpl_pladwt, s_crhpl_pkcf4(1, 1)), (s_crhpl_snkphy, &
         s_crhpl_pkcf5(1, 1)), (s_crhpl_zoophy, s_crhpl_pkcf5(2, 1))
   EQUIVALENCE(s_crhpl_dthphy, s_crhpl_pkcf5(3, 1)), (s_crhpl_grophy, s_crhpl_pkcf5(4, 1)), (&
         s_crhpl_totphy, &
         s_crhpl_pkcf5(5, 1)), (s_crhpl_grozoo, s_crhpl_pkcf6(1, 1)), (s_crhpl_dthzoo, &
         s_crhpl_pkcf6(2, 1)), &
         (s_crhpl_totzoo, s_crhpl_pkcf6(3, 1)), (s_crhpl_flxbal, s_crhpl_pkcf7(1, 1, 1)), (&
         s_crhpl_grotba, &
         s_crhpl_tpkcf7(1, 1)), (s_crhpl_dthtba, s_crhpl_tpkcf7(2, 1)), (s_crhpl_tottba, &
         s_crhpl_tpkcf7(3, 1)&
         ), (s_crhpl_snkorn, s_crhpl_pkcf8(1, 1)), (s_crhpl_phyorn, s_crhpl_pkcf8(2, 1)), (&
         s_crhpl_zooorn, &
         s_crhpl_pkcf8(3, 1)), (s_crhpl_balorn, s_crhpl_pkcf8(4, 1)), (s_crhpl_totorn, &
         s_crhpl_pkcf8(5, 1)), &
         (s_crhpl_snkorp, s_crhpl_pkcf9(1, 1)), (s_crhpl_phyorp, s_crhpl_pkcf9(2, 1)), (&
         s_crhpl_zooorp, &
         s_crhpl_pkcf9(3, 1)), (s_crhpl_balorp, s_crhpl_pkcf9(4, 1)), (s_crhpl_totorp, &
         s_crhpl_pkcf9(5, 1))
   EQUIVALENCE(s_crhpl_snkorc, s_crhpl_pkcf10(1, 1)), (s_crhpl_phyorc, s_crhpl_pkcf10(2, 1)), (&
         s_crhpl_zooorc&
         , s_crhpl_pkcf10(3, 1)), (s_crhpl_balorc, s_crhpl_pkcf10(4, 1)), (s_crhpl_totorc, &
         s_crhpl_pkcf10(5, &
         1)), (s_crhpl_ropyfp, s_crhpl_pkcf1x(1)), (s_crhpl_rozfp, s_crhpl_pkcf1x(2)), (&
         s_crhpl_roonfp, &
         s_crhpl_pkcf1x(3)), (s_crhpl_roopfp, s_crhpl_pkcf1x(4)), &
         (s_crhpl_roocfp, s_crhpl_pkcf1x(5)), (&
         s_crhpl_rotonx, s_crhpl_tpkc1x(1)), (s_crhpl_rotopx, s_crhpl_tpkc1x(2)), (s_crhpl_rotocx, &
         s_crhpl_tpkc1x(3)), (s_crhpl_rotnfp, &
         s_crhpl_tpkc1x(4)), (s_crhpl_rotpfp, s_crhpl_tpkc1x(5)), (s_crhpl_opyfp, s_crhpl_pkcf2x(1, &
         1)), (s_crhpl_ozfp, s_crhpl_pkcf2x(1, 2)), (s_crhpl_oonfp, s_crhpl_pkcf2x(1, 3)), (&
         s_crhpl_oopfp, &
         s_crhpl_pkcf2x(1, 4)), (s_crhpl_oocfp, s_crhpl_pkcf2x(1, 5))
   EQUIVALENCE(s_crhpl_oTOnx, s_crhpl_tpkc2x(1, 1)), (s_crhpl_otopx, s_crhpl_tpkc2x(1, 2)), (&
         s_crhpl_otocx, &
         s_crhpl_tpkc2x(1, 3)), (s_crhpl_otnfp, s_crhpl_tpkc2x(1, 4)), (s_crhpl_otpfp, &
         s_crhpl_tpkc2x(1, 5)), &
         (s_crhpl_phst, s_crhpl_tic), (s_crhpl_bodco2, &
         s_crhpl_phcf3(1, 1)), (s_crhpl_phyco2, s_crhpl_phcf3(2, 1)), (s_crhpl_zooco2, &
         s_crhpl_phcf3(3, 1)), (s_crhpl_balco2, s_crhpl_phcf3(4, 1)), (s_crhpl_benco2, &
         s_crhpl_phcf3(5, 1)), (s_crhpl_invco2, s_crhpl_phcf3(6, 1)), (s_crhpl_totco2, &
         s_crhpl_phcf3(7, 1))

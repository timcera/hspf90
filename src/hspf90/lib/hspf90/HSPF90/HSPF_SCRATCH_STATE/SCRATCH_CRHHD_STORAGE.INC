   ! CRHHD.INC
   INTEGER :: s_crhhd_hydrfg, s_crhhd_adfg, s_crhhd_consfg, s_crhhd_htfg, s_crhhd_sedfg, &
         s_crhhd_gqfg, s_crhhd_oxfg, s_crhhd_nutfg, s_crhhd_plkfg, s_crhhd_phfg, s_crhhd_acidfg, &
         s_crhhd_dumz(2), s_crhhd_pflag(11), s_crhhd_bflag(11), s_crhhd_dumy(1), s_crhhd_pivl, &
         s_crhhd_bivl, s_crhhd_pyrend, s_crhhd_byrend, s_crhhd_rchpfg, s_crhhd_rchbfg, &
         s_crhhd_uunits, s_crhhd_iunits, s_crhhd_ounits, s_crhhd_punit(2), s_crhhd_bunit(2), &
         s_crhhd_messu, s_crhhd_msgfl, s_crhhd_rchno, s_crhhd_rchid(5), s_crhhd_nday(12), &
         s_crhhd_ndays, s_crhhd_lkfg, s_crhhd_nexits, s_crhhd_hrfg, s_crhhd_dayfg, s_crhhd_stfg, &
         s_crhhd_edayfg, s_crhhd_emonfg, s_crhhd_epyrfg, s_crhhd_ebyrfg, s_crhhd_yr, s_crhhd_mon, &
         s_crhhd_day, s_crhhd_hr, s_crhhd_min, s_crhhd_ivl, s_crhhd_ivl1, s_crhhd_pivlno, &
         s_crhhd_bivlno, s_crhhd_nxtmon, s_crhhd_spafp, s_crhhd_spaknd, s_crhhd_spivl, &
         s_crhhd_spopno, s_crhhd_spout, s_crhhd_spnund, s_crhhd_dumgen(13), s_crhhd_ivolfp, &
         s_crhhd_rcvfp, s_crhhd_civlfp(mxcat), s_crhhd_rccvfp(mxcat), s_crhhd_precfp, &
         s_crhhd_pevfp, &
         s_crhhd_colifp(mxexit), s_crhhd_odgtfp(mxexit), s_crhhd_codgtx(mxexit, mxcat), &
         s_crhhd_ncats, s_crhhd_vconfg, s_crhhd_aux1fg, s_crhhd_aux2fg, s_crhhd_aux3fg, &
         s_crhhd_odfvfg(mxexit), s_crhhd_odgtfg(mxexit), s_crhhd_funct(mxexit), s_crhhd_vzerpt, &
         s_crhhd_nrows, s_crhhd_ncols, s_crhhd_nodfv, s_crhhd_nodgt, s_crhhd_irexit, s_crhhd_cprec, &
         s_crhhd_cevap, s_crhhd_cfvol(mxexit), s_crhhd_ncogt, s_crhhd_cprecc(mxcusr), &
         s_crhhd_cevapc(mxcusr), s_crhhd_cevapp(mxcusr), s_crhhd_cfvolc(mxcusr, mxexit), &
         s_crhhd_cfvolp(mxcusr, mxexit), s_crhhd_cogtc(mxcusr), s_crhhd_cogte(mxcusr), &
         s_crhhd_dumirr, s_crhhd_rowpt, s_crhhd_hywcnt(2), s_crhhd_hyecnt(6), s_crhhd_dwhead, &
         s_crhhd_volfp, s_crhhd_cvolfp(mxcat)
   INTEGER :: s_crhhd_cdfvfp(mxexit, mxcat), s_crhhd_depfp, s_crhhd_stagfp, s_crhhd_avdfp, &
         s_crhhd_twidfp, s_crhhd_hradfp, s_crhhd_safp, s_crhhd_avvfp, s_crhhd_avsfp, s_crhhd_ustfp, &
         s_crhhd_taufp, s_crhhd_rofp, s_crhhd_crofp(mxcat), s_crhhd_ofp(mxexit), s_crhhd_cofp(&
         mxexit, mxcat), &
         s_crhhd_prsfp, s_crhhd_vevfp, s_crhhd_rovfp, s_crhhd_crovfp(mxcat), &
         s_crhhd_ovfp(mxexit), s_crhhd_covfp(mxexit, mxcat), s_crhhd_rirdmx, s_crhhd_rirshx, &
         s_crhhd_dwunit, s_crhhd_dts, s_crhhd_nnode, s_crhhd_ncond, s_crhhd_nweir, s_crhhd_norif, &
         s_crhhd_idwfp(100), s_crhhd_idwqfp(100), s_crhhd_rowqfp, s_crhhd_cnode1(100), &
         s_crhhd_cnode2(100), s_crhhd_cshape(100), s_crhhd_wnode1(10), s_crhhd_wnode2(10), &
         s_crhhd_wtype(10), s_crhhd_wflap(10), s_crhhd_wec(10), s_crhhd_wshape(10), &
         s_crhhd_dumdww(20), &
         s_crhhd_onode1(10), s_crhhd_onode2(10), s_crhhd_otype(10), s_crhhd_oflap(10), &
         s_crhhd_oshape(10), s_crhhd_dumdwo(20), s_crhhd_dumdwq, s_crhhd_dwwqfg
   REAL :: s_crhhd_delt, s_crhhd_delt60, s_crhhd_delts, s_crhhd_hyif(5), s_crhhd_hyifc(&
         mxcat, 5), &
         s_crhhd_prec, s_crhhd_potev(5), s_crhhd_colind(mxexit), s_crhhd_outdgt(mxexit), &
         s_crhhd_cotdgt(mxexit, mxcat), s_crhhd_corel(mxexit, mxcat), s_crhhd_cprecf(mxcusr), &
         s_crhhd_cfvolf(mxcusr, mxexit), s_crhhd_cevapf(mxcusr), s_crhhd_cogtp(mxcusr), s_crhhd_ks, &
         s_crhhd_coks, s_crhhd_facta1, s_crhhd_convfm(12), s_crhhd_delth, s_crhhd_db50, &
         s_crhhd_akappa, s_crhhd_gam, s_crhhd_grav, s_crhhd_rchtab(1000), s_crhhd_len, &
         s_crhhd_stcor, s_crhhd_slope, s_crhhd_cdfvol(mxexit, mxcat), s_crhhd_dep, s_crhhd_stage, &
         s_crhhd_avdep, s_crhhd_twid, s_crhhd_hrad, s_crhhd_sarea, s_crhhd_avvel, s_crhhd_avsect, &
         s_crhhd_ustar, s_crhhd_tau, s_crhhd_ro, s_crhhd_ros, s_crhhd_cro(mxcat), s_crhhd_convf, &
         s_crhhd_o(mxexit), s_crhhd_os(mxexit), s_crhhd_co(mxexit, mxcat), s_crhhd_hycf1(3, 5), &
         s_crhhd_hycf1c(mxcat, 5), s_crhhd_hycf2(mxexit, 5), s_crhhd_hycf2c(mxexit, mxcat, 5), &
         s_crhhd_hyircf(2, 5), s_crhhd_nodex(100), s_crhhd_nelev(100), s_crhhd_ndmax(100), &
         s_crhhd_ndinit(100), s_crhhd_ndsurc(100), s_crhhd_nponda(100), s_crhhd_nlocin(100), &
         s_crhhd_nqin(100), s_crhhd_ivoldw(100), s_crhhd_previn(100), s_crhhd_previ2(100), &
         s_crhhd_idwwq(100), s_crhhd_prevwq(100), s_crhhd_prevw2(100), s_crhhd_rodwwq, &
         s_crhhd_clenth(100), s_crhhd_cmann(100), s_crhhd_coff1(100), s_crhhd_coff2(100), &
         s_crhhd_cq0(100), s_crhhd_cgeom1(100), s_crhhd_cgeom2(100), s_crhhd_cgeom3(100), &
         s_crhhd_cgeom4(100), s_crhhd_cqic(100)
   REAL :: s_crhhd_woff(10), s_crhhd_wcd(10), s_crhhd_wcd2(10), s_crhhd_wgeom1(10), &
         s_crhhd_wgeom2(10), s_crhhd_wgeom3(10), s_crhhd_wgeom4(10), s_crhhd_ooff(10), &
         s_crhhd_ocd(10), &
         s_crhhd_orat(10), s_crhhd_ogeom1(10), s_crhhd_ogeom2(10), s_crhhd_ogeom3(10), &
         s_crhhd_ogeom4(10), s_crhhd_dwwqnm(2), s_crhhd_dwwqun, s_crhhd_dwdeca, s_crhhd_ndwqin(100)
   REAL(KIND=REAL64) :: s_crhhd_irminv, s_crhhd_vol, s_crhhd_vols, s_crhhd_prevol(4), &
         s_crhhd_rirwdl, s_crhhd_cvol(mxcat)
   INTEGER :: s_crhhd_dumrch(40606)
   INTEGER :: s_crhhd_asvec(11), s_crhhd_unit(7), s_crhhd_timfg(6), s_crhhd_datim(5), &
         s_crhhd_hypm1(19), s_crhhd_categ(8), s_crhhd_hystx(5), s_crhhd_hycf1x(3)
   REAL :: s_crhhd_ivol, s_crhhd_civol(mxcat), s_crhhd_hyst(5), s_crhhd_roflo(2), &
         s_crhhd_oflo(mxexit, 2), s_crhhd_prsupy, s_crhhd_volev, s_crhhd_rovol, s_crhhd_crovol(&
         mxcat), &
         s_crhhd_ovol(mxexit), s_crhhd_covol(mxexit, mxcat), s_crhhd_rirdem, s_crhhd_rirsht
   REAL(KIND=REAL64) :: s_crhhd_volume(2)

   PUBLIC :: &
         s_crhhd_hydrfg, s_crhhd_pflag, s_crhhd_bflag, s_crhhd_uunits, s_crhhd_bunit, s_crhhd_messu, s_crhhd_msgfl, &
         s_crhhd_rchno, s_crhhd_ndays, s_crhhd_lkfg, s_crhhd_nexits, s_crhhd_dayfg, s_crhhd_mon, s_crhhd_day, &
         s_crhhd_ivl1, s_crhhd_nxtmon, s_crhhd_ivolfp, s_crhhd_rcvfp, s_crhhd_civlfp, s_crhhd_rccvfp, &
         s_crhhd_precfp, s_crhhd_pevfp, s_crhhd_colifp, s_crhhd_odgtfp, s_crhhd_codgtx, s_crhhd_ncats, &
         s_crhhd_vconfg, s_crhhd_aux1fg, s_crhhd_aux2fg, s_crhhd_aux3fg, s_crhhd_odfvfg, s_crhhd_odgtfg, &
         s_crhhd_funct, s_crhhd_vzerpt, s_crhhd_nrows, s_crhhd_ncols, s_crhhd_nodfv, s_crhhd_nodgt, s_crhhd_irexit, &
         s_crhhd_cprec, s_crhhd_cevap, s_crhhd_cfvol, s_crhhd_ncogt, s_crhhd_cprecc, s_crhhd_cevapc, &
         s_crhhd_cevapp, s_crhhd_cfvolc, s_crhhd_cfvolp, s_crhhd_cogtc, s_crhhd_cogte, s_crhhd_rowpt, &
         s_crhhd_hywcnt, s_crhhd_hyecnt, s_crhhd_dwhead, s_crhhd_volfp, s_crhhd_cvolfp, s_crhhd_cdfvfp, &
         s_crhhd_safp, s_crhhd_avvfp, s_crhhd_avsfp, s_crhhd_ustfp, s_crhhd_taufp, s_crhhd_rofp, s_crhhd_crofp, &
         s_crhhd_ofp, s_crhhd_cofp, s_crhhd_crovfp, s_crhhd_ovfp, s_crhhd_covfp, s_crhhd_rirdmx, s_crhhd_rirshx, &
         s_crhhd_dwunit, s_crhhd_dts, s_crhhd_nnode, s_crhhd_ncond, s_crhhd_nweir, s_crhhd_norif, s_crhhd_idwfp, &
         s_crhhd_idwqfp, s_crhhd_rowqfp, s_crhhd_cnode1, s_crhhd_cnode2, s_crhhd_cshape, s_crhhd_wnode1, &
         s_crhhd_wnode2, s_crhhd_wtype, s_crhhd_wflap, s_crhhd_wec, s_crhhd_wshape, s_crhhd_onode1, s_crhhd_onode2, &
         s_crhhd_otype, s_crhhd_oflap, s_crhhd_oshape, s_crhhd_dwwqfg, s_crhhd_delts, s_crhhd_hyif, s_crhhd_hyifc, &
         s_crhhd_prec, s_crhhd_potev, s_crhhd_colind, s_crhhd_outdgt, s_crhhd_cotdgt, s_crhhd_corel, &
         s_crhhd_cprecf, s_crhhd_cfvolf, s_crhhd_cevapf, s_crhhd_cogtp, s_crhhd_ks, s_crhhd_coks, s_crhhd_facta1, &
         s_crhhd_convfm, s_crhhd_delth, s_crhhd_db50, s_crhhd_akappa, s_crhhd_gam, s_crhhd_grav, s_crhhd_rchtab, &
         s_crhhd_len, s_crhhd_stcor, s_crhhd_slope, s_crhhd_cdfvol, s_crhhd_dep, s_crhhd_stage, s_crhhd_avdep, &
         s_crhhd_twid, s_crhhd_hrad, s_crhhd_sarea, s_crhhd_avvel, s_crhhd_avsect, s_crhhd_ustar, s_crhhd_tau, &
         s_crhhd_ro, s_crhhd_ros, s_crhhd_cro, s_crhhd_convf, s_crhhd_o, s_crhhd_os, s_crhhd_co, s_crhhd_hycf1, &
         s_crhhd_hycf1c, s_crhhd_hycf2, s_crhhd_hycf2c, s_crhhd_hyircf, s_crhhd_nodex, s_crhhd_nelev, &
         s_crhhd_ndmax, s_crhhd_ndinit, s_crhhd_ndsurc, s_crhhd_nponda, s_crhhd_nlocin, s_crhhd_nqin, &
         s_crhhd_ivoldw, s_crhhd_previn, s_crhhd_previ2, s_crhhd_idwwq, s_crhhd_prevwq, s_crhhd_prevw2, &
         s_crhhd_rodwwq, s_crhhd_clenth, s_crhhd_cmann, s_crhhd_coff1, s_crhhd_coff2, s_crhhd_cq0, s_crhhd_cgeom1, &
         s_crhhd_cgeom2, s_crhhd_cgeom3, s_crhhd_cgeom4, s_crhhd_cqic, s_crhhd_woff, s_crhhd_wcd, s_crhhd_wcd2, &
         s_crhhd_wgeom1, s_crhhd_wgeom2, s_crhhd_wgeom3, s_crhhd_wgeom4, s_crhhd_ooff, s_crhhd_ocd, s_crhhd_orat, &
         s_crhhd_ogeom1, s_crhhd_ogeom2, s_crhhd_ogeom3, s_crhhd_ogeom4, s_crhhd_dwwqnm, s_crhhd_dwwqun, &
         s_crhhd_dwdeca, s_crhhd_ndwqin, s_crhhd_irminv, s_crhhd_vol, s_crhhd_vols, s_crhhd_prevol, s_crhhd_rirwdl, &
         s_crhhd_cvol, s_crhhd_datim, s_crhhd_hypm1, s_crhhd_categ, s_crhhd_hystx, s_crhhd_hycf1x, s_crhhd_ivol, &
         s_crhhd_civol, s_crhhd_hyst, s_crhhd_prsupy, s_crhhd_volev, s_crhhd_rovol, s_crhhd_crovol, s_crhhd_ovol, &
         s_crhhd_covol, s_crhhd_rirdem, s_crhhd_rirsht, s_crhhd_volume

   EQUIVALENCE &
         (s_crhhd_hydrfg, hspf_scratch_storage(1)), (s_crhhd_adfg, hspf_scratch_storage(2)), &
         (s_crhhd_consfg, hspf_scratch_storage(3)), (s_crhhd_htfg, hspf_scratch_storage(4)), &
         (s_crhhd_sedfg, hspf_scratch_storage(5)), (s_crhhd_gqfg, hspf_scratch_storage(6)), &
         (s_crhhd_oxfg, hspf_scratch_storage(7)), (s_crhhd_nutfg, hspf_scratch_storage(8)), &
         (s_crhhd_plkfg, hspf_scratch_storage(9)), (s_crhhd_phfg, hspf_scratch_storage(10)), &
         (s_crhhd_acidfg, hspf_scratch_storage(11)), (s_crhhd_dumz, hspf_scratch_storage(12)), &
         (s_crhhd_pflag, hspf_scratch_storage(14)), (s_crhhd_bflag, hspf_scratch_storage(25)), &
         (s_crhhd_dumy, hspf_scratch_storage(36)), (s_crhhd_pivl, hspf_scratch_storage(37)), &
         (s_crhhd_bivl, hspf_scratch_storage(38)), (s_crhhd_pyrend, hspf_scratch_storage(39)), &
         (s_crhhd_byrend, hspf_scratch_storage(40)), (s_crhhd_rchpfg, hspf_scratch_storage(41)), &
         (s_crhhd_rchbfg, hspf_scratch_storage(42)), (s_crhhd_uunits, hspf_scratch_storage(43)), &
         (s_crhhd_iunits, hspf_scratch_storage(44)), (s_crhhd_ounits, hspf_scratch_storage(45)), &
         (s_crhhd_punit, hspf_scratch_storage(46)), (s_crhhd_bunit, hspf_scratch_storage(48)), &
         (s_crhhd_messu, hspf_scratch_storage(50)), (s_crhhd_msgfl, hspf_scratch_storage(51)), &
         (s_crhhd_rchno, hspf_scratch_storage(52)), (s_crhhd_rchid, hspf_scratch_storage(53)), &
         (s_crhhd_delt, hspf_scratch_storage(58)), (s_crhhd_delt60, hspf_scratch_storage(59)), &
         (s_crhhd_delts, hspf_scratch_storage(60)), (s_crhhd_nday, hspf_scratch_storage(61)), &
         (s_crhhd_ndays, hspf_scratch_storage(73)), (s_crhhd_lkfg, hspf_scratch_storage(74)), &
         (s_crhhd_nexits, hspf_scratch_storage(75)), (s_crhhd_hrfg, hspf_scratch_storage(76)), &
         (s_crhhd_dayfg, hspf_scratch_storage(77)), (s_crhhd_stfg, hspf_scratch_storage(78)), &
         (s_crhhd_edayfg, hspf_scratch_storage(79)), (s_crhhd_emonfg, hspf_scratch_storage(80)), &
         (s_crhhd_epyrfg, hspf_scratch_storage(81)), (s_crhhd_ebyrfg, hspf_scratch_storage(82)), &
         (s_crhhd_yr, hspf_scratch_storage(83)), (s_crhhd_mon, hspf_scratch_storage(84)), &
         (s_crhhd_day, hspf_scratch_storage(85)), (s_crhhd_hr, hspf_scratch_storage(86)), &
         (s_crhhd_min, hspf_scratch_storage(87)), (s_crhhd_ivl, hspf_scratch_storage(88)), &
         (s_crhhd_ivl1, hspf_scratch_storage(89)), (s_crhhd_pivlno, hspf_scratch_storage(90)), &
         (s_crhhd_bivlno, hspf_scratch_storage(91)), (s_crhhd_nxtmon, hspf_scratch_storage(92)), &
         (s_crhhd_spafp, hspf_scratch_storage(93)), (s_crhhd_spaknd, hspf_scratch_storage(94)), &
         (s_crhhd_spivl, hspf_scratch_storage(95)), (s_crhhd_spopno, hspf_scratch_storage(96)), &
         (s_crhhd_spout, hspf_scratch_storage(97)), (s_crhhd_spnund, hspf_scratch_storage(98)), &
         (s_crhhd_dumgen, hspf_scratch_storage(99)), (s_crhhd_hyif, hspf_scratch_storage(112)), &
         (s_crhhd_hyifc, hspf_scratch_storage(117)), (s_crhhd_prec, hspf_scratch_storage(617)), &
         (s_crhhd_potev, hspf_scratch_storage(618)), (s_crhhd_ivolfp, hspf_scratch_storage(623)), &
         (s_crhhd_rcvfp, hspf_scratch_storage(624)), (s_crhhd_civlfp, hspf_scratch_storage(625)), &
         (s_crhhd_rccvfp, hspf_scratch_storage(725)), (s_crhhd_precfp, hspf_scratch_storage(825)), &
         (s_crhhd_pevfp, hspf_scratch_storage(826)), (s_crhhd_colind, hspf_scratch_storage(827)), &
         (s_crhhd_outdgt, hspf_scratch_storage(832)), (s_crhhd_cotdgt, hspf_scratch_storage(837)), &
         (s_crhhd_corel, hspf_scratch_storage(1337)), (s_crhhd_colifp, hspf_scratch_storage(1837)), &
         (s_crhhd_odgtfp, hspf_scratch_storage(1842)), (s_crhhd_codgtx, hspf_scratch_storage(1847))&
         , &
         (s_crhhd_ncats, hspf_scratch_storage(2347)), (s_crhhd_vconfg, hspf_scratch_storage(2348)), &
         (s_crhhd_aux1fg, hspf_scratch_storage(2349)), (s_crhhd_aux2fg, hspf_scratch_storage(2350))&
         , &
         (s_crhhd_aux3fg, hspf_scratch_storage(2351)), (s_crhhd_odfvfg, hspf_scratch_storage(2352))&
         , &
         (s_crhhd_odgtfg, hspf_scratch_storage(2357)), (s_crhhd_funct, hspf_scratch_storage(2362)), &
         (s_crhhd_vzerpt, hspf_scratch_storage(2367)), (s_crhhd_nrows, hspf_scratch_storage(2368)), &
         (s_crhhd_ncols, hspf_scratch_storage(2369)), (s_crhhd_nodfv, hspf_scratch_storage(2370)), &
         (s_crhhd_nodgt, hspf_scratch_storage(2371)), (s_crhhd_irexit, hspf_scratch_storage(2372)), &
         (s_crhhd_cprec, hspf_scratch_storage(2373)), (s_crhhd_cevap, hspf_scratch_storage(2374)), &
         (s_crhhd_cfvol, hspf_scratch_storage(2375)), (s_crhhd_ncogt, hspf_scratch_storage(2380)), &
         (s_crhhd_cprecc, hspf_scratch_storage(2381)), (s_crhhd_cevapc, hspf_scratch_storage(2401))&
         , &
         (s_crhhd_cevapp, hspf_scratch_storage(2421)), (s_crhhd_cfvolc, hspf_scratch_storage(2441))&
         , &
         (s_crhhd_cfvolp, hspf_scratch_storage(2541)), (s_crhhd_cogtc, hspf_scratch_storage(2641)), &
         (s_crhhd_cogte, hspf_scratch_storage(2661)), (s_crhhd_cprecf, hspf_scratch_storage(2681)), &
         (s_crhhd_cfvolf, hspf_scratch_storage(2701)), (s_crhhd_cevapf, hspf_scratch_storage(2801))&
         , &
         (s_crhhd_cogtp, hspf_scratch_storage(2821)), (s_crhhd_ks, hspf_scratch_storage(2841)), &
         (s_crhhd_coks, hspf_scratch_storage(2842)), (s_crhhd_facta1, hspf_scratch_storage(2843)), &
         (s_crhhd_convfm, hspf_scratch_storage(2844)), (s_crhhd_delth, hspf_scratch_storage(2856)), &
         (s_crhhd_db50, hspf_scratch_storage(2857)), (s_crhhd_akappa, hspf_scratch_storage(2858)), &
         (s_crhhd_gam, hspf_scratch_storage(2859)), (s_crhhd_grav, hspf_scratch_storage(2860)), &
         (s_crhhd_rchtab, hspf_scratch_storage(2861)), (s_crhhd_len, hspf_scratch_storage(3861)), &
         (s_crhhd_stcor, hspf_scratch_storage(3862)), (s_crhhd_slope, hspf_scratch_storage(3863)), &
         (s_crhhd_dumirr, hspf_scratch_storage(3864)), (s_crhhd_irminv, hspf_scratch_storage(3865))&
         , &
         (s_crhhd_rowpt, hspf_scratch_storage(3867)), (s_crhhd_hywcnt, hspf_scratch_storage(3868)), &
         (s_crhhd_hyecnt, hspf_scratch_storage(3870)), (s_crhhd_dwhead, hspf_scratch_storage(3876))&
         , &
         (s_crhhd_vol, hspf_scratch_storage(3877)), (s_crhhd_vols, hspf_scratch_storage(3879)), &
         (s_crhhd_prevol, hspf_scratch_storage(3881)), (s_crhhd_rirwdl, hspf_scratch_storage(3889))&
         , &
         (s_crhhd_cvol, hspf_scratch_storage(3891)), (s_crhhd_cdfvol, hspf_scratch_storage(4091)), &
         (s_crhhd_dep, hspf_scratch_storage(4591)), (s_crhhd_stage, hspf_scratch_storage(4592)), &
         (s_crhhd_avdep, hspf_scratch_storage(4593)), (s_crhhd_twid, hspf_scratch_storage(4594)), &
         (s_crhhd_hrad, hspf_scratch_storage(4595)), (s_crhhd_sarea, hspf_scratch_storage(4596)), &
         (s_crhhd_avvel, hspf_scratch_storage(4597)), (s_crhhd_avsect, hspf_scratch_storage(4598)), &
         (s_crhhd_ustar, hspf_scratch_storage(4599)), (s_crhhd_tau, hspf_scratch_storage(4600)), &
         (s_crhhd_ro, hspf_scratch_storage(4601)), (s_crhhd_ros, hspf_scratch_storage(4602)), &
         (s_crhhd_cro, hspf_scratch_storage(4603)), (s_crhhd_convf, hspf_scratch_storage(4703)), &
         (s_crhhd_volfp, hspf_scratch_storage(4704)), (s_crhhd_cvolfp, hspf_scratch_storage(4705)), &
         (s_crhhd_cdfvfp, hspf_scratch_storage(4805)), (s_crhhd_depfp, hspf_scratch_storage(5305)), &
         (s_crhhd_stagfp, hspf_scratch_storage(5306)), (s_crhhd_avdfp, hspf_scratch_storage(5307)), &
         (s_crhhd_twidfp, hspf_scratch_storage(5308)), (s_crhhd_hradfp, hspf_scratch_storage(5309))&
         , &
         (s_crhhd_safp, hspf_scratch_storage(5310)), (s_crhhd_avvfp, hspf_scratch_storage(5311)), &
         (s_crhhd_avsfp, hspf_scratch_storage(5312)), (s_crhhd_ustfp, hspf_scratch_storage(5313)), &
         (s_crhhd_taufp, hspf_scratch_storage(5314)), (s_crhhd_rofp, hspf_scratch_storage(5315)), &
         (s_crhhd_crofp, hspf_scratch_storage(5316)), (s_crhhd_o, hspf_scratch_storage(5416)), &
         (s_crhhd_os, hspf_scratch_storage(5421)), (s_crhhd_co, hspf_scratch_storage(5426)), &
         (s_crhhd_ofp, hspf_scratch_storage(5926)), (s_crhhd_cofp, hspf_scratch_storage(5931)), &
         (s_crhhd_hycf1, hspf_scratch_storage(6431)), (s_crhhd_hycf1c, hspf_scratch_storage(6446)), &
         (s_crhhd_prsfp, hspf_scratch_storage(6946)), (s_crhhd_vevfp, hspf_scratch_storage(6947)), &
         (s_crhhd_rovfp, hspf_scratch_storage(6948)), (s_crhhd_crovfp, hspf_scratch_storage(6949)), &
         (s_crhhd_hycf2, hspf_scratch_storage(7049)), (s_crhhd_hycf2c, hspf_scratch_storage(7074)), &
         (s_crhhd_ovfp, hspf_scratch_storage(9574)), (s_crhhd_covfp, hspf_scratch_storage(9579)), &
         (s_crhhd_hyircf, hspf_scratch_storage(10079)), &
         (s_crhhd_rirdmx, hspf_scratch_storage(10089)), &
         (s_crhhd_rirshx, hspf_scratch_storage(10090)), &
         (s_crhhd_dwunit, hspf_scratch_storage(10091)), &
         (s_crhhd_dts, hspf_scratch_storage(10092)), (s_crhhd_nnode, hspf_scratch_storage(10093)), &
         (s_crhhd_ncond, hspf_scratch_storage(10094)), (s_crhhd_nweir, hspf_scratch_storage(10095))&
         , &
         (s_crhhd_norif, hspf_scratch_storage(10096)), (s_crhhd_nodex, hspf_scratch_storage(10097))&
         , &
         (s_crhhd_nelev, hspf_scratch_storage(10197)), (s_crhhd_ndmax, hspf_scratch_storage(10297))&
         , &
         (s_crhhd_ndinit, hspf_scratch_storage(10397)), &
         (s_crhhd_ndsurc, hspf_scratch_storage(10497)), &
         (s_crhhd_nponda, hspf_scratch_storage(10597)), &
         (s_crhhd_nlocin, hspf_scratch_storage(10697)), &
         (s_crhhd_nqin, hspf_scratch_storage(10797)), (s_crhhd_ivoldw, hspf_scratch_storage(10897))&
         , &
         (s_crhhd_previn, hspf_scratch_storage(10997)), &
         (s_crhhd_previ2, hspf_scratch_storage(11097)), &
         (s_crhhd_idwfp, hspf_scratch_storage(11197)), (s_crhhd_idwwq, hspf_scratch_storage(11297))&
         , &
         (s_crhhd_prevwq, hspf_scratch_storage(11397)), &
         (s_crhhd_prevw2, hspf_scratch_storage(11497)), &
         (s_crhhd_idwqfp, hspf_scratch_storage(11597)), &
         (s_crhhd_rodwwq, hspf_scratch_storage(11697)), &
         (s_crhhd_rowqfp, hspf_scratch_storage(11698)), &
         (s_crhhd_cnode1, hspf_scratch_storage(11699)), &
         (s_crhhd_cnode2, hspf_scratch_storage(11799)), &
         (s_crhhd_clenth, hspf_scratch_storage(11899)), &
         (s_crhhd_cmann, hspf_scratch_storage(11999)), &
         (s_crhhd_coff1, hspf_scratch_storage(12099)), &
         (s_crhhd_coff2, hspf_scratch_storage(12199)), &
         (s_crhhd_cq0, hspf_scratch_storage(12299)), &
         (s_crhhd_cshape, hspf_scratch_storage(12399)), &
         (s_crhhd_cgeom1, hspf_scratch_storage(12499)), &
         (s_crhhd_cgeom2, hspf_scratch_storage(12599)), &
         (s_crhhd_cgeom3, hspf_scratch_storage(12699)), &
         (s_crhhd_cgeom4, hspf_scratch_storage(12799)), (s_crhhd_cqic, hspf_scratch_storage(12899))&
         , &
         (s_crhhd_wnode1, hspf_scratch_storage(12999)), &
         (s_crhhd_wnode2, hspf_scratch_storage(13009)), &
         (s_crhhd_wtype, hspf_scratch_storage(13019)), (s_crhhd_woff, hspf_scratch_storage(13029)), &
         (s_crhhd_wcd, hspf_scratch_storage(13039)), (s_crhhd_wflap, hspf_scratch_storage(13049)), &
         (s_crhhd_wec, hspf_scratch_storage(13059)), (s_crhhd_wcd2, hspf_scratch_storage(13069)), &
         (s_crhhd_wshape, hspf_scratch_storage(13079)), &
         (s_crhhd_wgeom1, hspf_scratch_storage(13089)), &
         (s_crhhd_wgeom2, hspf_scratch_storage(13099)), &
         (s_crhhd_wgeom3, hspf_scratch_storage(13109)), &
         (s_crhhd_wgeom4, hspf_scratch_storage(13119)), &
         (s_crhhd_dumdww, hspf_scratch_storage(13129)), &
         (s_crhhd_onode1, hspf_scratch_storage(13149)), &
         (s_crhhd_onode2, hspf_scratch_storage(13159)), &
         (s_crhhd_otype, hspf_scratch_storage(13169)), (s_crhhd_ooff, hspf_scratch_storage(13179)), &
         (s_crhhd_ocd, hspf_scratch_storage(13189)), (s_crhhd_oflap, hspf_scratch_storage(13199)), &
         (s_crhhd_orat, hspf_scratch_storage(13209)), (s_crhhd_oshape, hspf_scratch_storage(13219))&
         , &
         (s_crhhd_ogeom1, hspf_scratch_storage(13229)), &
         (s_crhhd_ogeom2, hspf_scratch_storage(13239)), &
         (s_crhhd_ogeom3, hspf_scratch_storage(13249)), &
         (s_crhhd_ogeom4, hspf_scratch_storage(13259)), &
         (s_crhhd_dumdwo, hspf_scratch_storage(13269)), &
         (s_crhhd_dumdwq, hspf_scratch_storage(13289)), &
         (s_crhhd_dwwqfg, hspf_scratch_storage(13290)), &
         (s_crhhd_dwwqnm, hspf_scratch_storage(13291)), &
         (s_crhhd_dwwqun, hspf_scratch_storage(13293)), &
         (s_crhhd_dwdeca, hspf_scratch_storage(13294)), &
         (s_crhhd_ndwqin, hspf_scratch_storage(13295)), &
         (s_crhhd_dumrch, hspf_scratch_storage(13395))
   EQUIVALENCE(s_crhhd_asvec, s_crhhd_hydrfg), (s_crhhd_unit, s_crhhd_uunits), (s_crhhd_timfg, &
         s_crhhd_hrfg), (s_crhhd_datim, s_crhhd_yr), (s_crhhd_ivol, s_crhhd_hyif(1)), (&
         s_crhhd_civol, &
         s_crhhd_hyifc(1, 1)), (s_crhhd_hypm1, s_crhhd_vconfg), (s_crhhd_categ, &
         s_crhhd_cprec), (s_crhhd_volume, s_crhhd_vol), (s_crhhd_hyst, s_crhhd_dep), (s_crhhd_roflo&
         , &
         s_crhhd_ro), (s_crhhd_hystx, s_crhhd_depfp), (s_crhhd_oflo, s_crhhd_o(1)), (s_crhhd_prsupy&
         , &
         s_crhhd_hycf1(1, 1)), (s_crhhd_volev, s_crhhd_hycf1(2, 1)), (s_crhhd_rovol, s_crhhd_hycf1(&
         3, 1)), (&
         s_crhhd_crovol, s_crhhd_hycf1c(1, 1)), (s_crhhd_hycf1x, &
         s_crhhd_prsfp), (s_crhhd_ovol, s_crhhd_hycf2(1, 1)), (s_crhhd_covol, s_crhhd_hycf2c(1, 1, &
         1)), (s_crhhd_rirdem, s_crhhd_hyircf(1, 1)), (s_crhhd_rirsht, s_crhhd_hyircf(2, 1))

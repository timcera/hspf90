   ! CPLPE.INC
   INTEGER :: s_cplpe_airtfg, s_cplpe_snowfg, s_cplpe_pwatfg, s_cplpe_sedfg, s_cplpe_pstfg, &
         s_cplpe_pwgfg, s_cplpe_pqalfg, s_cplpe_mstlfg, s_cplpe_pestfg, s_cplpe_nitrfg, &
         s_cplpe_phosfg, s_cplpe_tracfg, s_cplpe_agfg, s_cplpe_pflag(12), s_cplpe_bflag(12), &
         s_cplpe_pivl, s_cplpe_bivl, s_cplpe_pyrend, s_cplpe_byrend, s_cplpe_perpfg, &
         s_cplpe_perbfg, s_cplpe_uunits, s_cplpe_iunits, s_cplpe_ounits, s_cplpe_punit(2), &
         s_cplpe_bunit(2), s_cplpe_messu, s_cplpe_msgfl, s_cplpe_lsno, s_cplpe_lsid(5), &
         s_cplpe_nday(12), s_cplpe_ndays, s_cplpe_dumw(2), s_cplpe_hrfg, s_cplpe_dayfg, &
         s_cplpe_stfg, s_cplpe_edayfg, s_cplpe_emonfg, s_cplpe_epyrfg, s_cplpe_ebyrfg, &
         s_cplpe_yr, s_cplpe_mon, s_cplpe_day, s_cplpe_hr, s_cplpe_min, s_cplpe_ivl, &
         s_cplpe_ivl1, s_cplpe_pivlno, s_cplpe_bivlno, s_cplpe_nxtmon, s_cplpe_spafp, &
         s_cplpe_spaknd, s_cplpe_spivl, s_cplpe_spopno, s_cplpe_spout, s_cplpe_spnund, &
         s_cplpe_dumgen(13), s_cplpe_precfp, s_cplpe_sosdfp, s_cplpe_sltfp, s_cplpe_ultfp, &
         s_cplpe_lgtfp, s_cplpe_mstfp(5), s_cplpe_fracfp(8), s_cplpe_lipssx(5, 3), &
         s_cplpe_lisdpx(2, 3), s_cplpe_peaffp(3, 3), s_cplpe_peacfp(3, 3), s_cplpe_npst, &
         s_cplpe_itmxps(3), s_cplpe_adopfg(3), s_cplpe_peadfg(18), s_cplpe_aggtfg, &
         s_cplpe_pswcnt(6), s_cplpe_psecnt(1), s_cplpe_scvfg(3), s_cplpe_ucvfg(3), &
         s_cplpe_lcvfg(3), s_cplpe_acvfg(3), s_cplpe_spsfp(3, 3), s_cplpe_upsfp(3, 3), &
         s_cplpe_ipsfp(3), s_cplpe_lpsfp(3, 3), s_cplpe_apsfp(3, 3), s_cplpe_tpsfp(3, 3), &
         s_cplpe_tpesfp(5, 3), s_cplpe_tpstfp(3), s_cplpe_sdpsfp(2, 3), s_cplpe_tspssx(5, 3), &
         s_cplpe_sspssx(3, 3), s_cplpe_sdegfp(3), s_cplpe_udegfp(3), s_cplpe_ldegfp(3), &
         s_cplpe_adegfp(3), s_cplpe_tdegfp(3), s_cplpe_osdpsx(3), s_cplpe_sopsfp(3), &
         s_cplpe_popsfp(3), s_cplpe_topsfp(3), s_cplpe_peaddx(3, 3), s_cplpe_peadwx(3, 3), &
         s_cplpe_peadpx(3, 3)
   REAL :: s_cplpe_delt, s_cplpe_delt60, s_cplpe_delt5, s_cplpe_snif(5), s_cplpe_soild(4), &
         s_cplpe_slme, s_cplpe_slsm, s_cplpe_ulsm, s_cplpe_llsm, s_cplpe_alsm, s_cplpe_sosed, &
         s_cplpe_sltmp, s_cplpe_ultmp, s_cplpe_lgtmp, s_cplpe_mst(5), s_cplpe_frac(8), &
         s_cplpe_pssif(5, 3, 5), s_cplpe_sdpsif(2, 3, 5), s_cplpe_peafxm(12, 3, 3), &
         s_cplpe_peacnm(12, 3, 3), s_cplpe_gpspm(8, 3), s_cplpe_spspm(8, 3), s_cplpe_upspm(8, 3), &
         s_cplpe_lpspm(8, 3), s_cplpe_apspm(8, 3), s_cplpe_sps(3, 3), s_cplpe_ups(3, 3), &
         s_cplpe_ips(3), s_cplpe_lps(3, 3), s_cplpe_aps(3, 3), s_cplpe_tps(3, 3), &
         s_cplpe_tpst(5, 3), s_cplpe_totps(3, 5), s_cplpe_sxjct(3), s_cplpe_uxjct(3), &
         s_cplpe_lxjct(3), s_cplpe_axjct(3), s_cplpe_sxst(3), s_cplpe_uxst(3), s_cplpe_lxst(3), &
         s_cplpe_axst(3), s_cplpe_pscfx1(2, 3, 5), s_cplpe_pscfx2(5, 3, 5), &
         s_cplpe_pscfx3(3, 3, 5), s_cplpe_pscfx4(5, 3, 5), s_cplpe_sosdps(3), s_cplpe_sopest(3), &
         s_cplpe_popst(3), s_cplpe_topst(3), s_cplpe_pscfx5(3, 3, 5), s_cplpe_pscfx6(3, 3, 5), &
         s_cplpe_peadep(3, 3)
   INTEGER :: s_cplpe_dum1(3), s_cplpe_dum2(28), s_cplpe_dum3(662), s_cplpe_dum4(520), &
         s_cplpe_dum5(12), s_cplpe_dum6(79), s_cplpe_dum7(8), s_cplpe_dum8(2186), &
         s_cplpe_dumper(13228)
   INTEGER :: s_cplpe_asvec(12), s_cplpe_unit(7), s_cplpe_timfg(6), s_cplpe_datim(5), &
         s_cplpe_psflag(7)
   REAL :: s_cplpe_prec, s_cplpe_soilm(5), s_cplpe_lipss(5, 3), s_cplpe_lisdps(2, 3), &
         s_cplpe_totpst(3), s_cplpe_sdps(2, 3), s_cplpe_tspss(5, 3), s_cplpe_sspss(3, 3), &
         s_cplpe_degps(5, 3), s_cplpe_peaddr(3, 3), s_cplpe_peadwt(3, 3)

   PUBLIC :: &
         s_cplpe_sedfg, s_cplpe_pstfg, s_cplpe_mstlfg, s_cplpe_pflag, s_cplpe_bflag, s_cplpe_uunits, s_cplpe_messu, &
         s_cplpe_msgfl, s_cplpe_lsno, s_cplpe_ndays, s_cplpe_dayfg, s_cplpe_mon, s_cplpe_day, s_cplpe_ivl1, &
         s_cplpe_nxtmon, s_cplpe_precfp, s_cplpe_sosdfp, s_cplpe_sltfp, s_cplpe_ultfp, s_cplpe_lgtfp, &
         s_cplpe_mstfp, s_cplpe_fracfp, s_cplpe_lipssx, s_cplpe_lisdpx, s_cplpe_peaffp, s_cplpe_peacfp, &
         s_cplpe_npst, s_cplpe_itmxps, s_cplpe_adopfg, s_cplpe_peadfg, s_cplpe_pswcnt, s_cplpe_psecnt, &
         s_cplpe_scvfg, s_cplpe_ucvfg, s_cplpe_lcvfg, s_cplpe_acvfg, s_cplpe_spsfp, s_cplpe_upsfp, s_cplpe_ipsfp, &
         s_cplpe_lpsfp, s_cplpe_apsfp, s_cplpe_tpsfp, s_cplpe_tpesfp, s_cplpe_tpstfp, s_cplpe_sdpsfp, &
         s_cplpe_tspssx, s_cplpe_sspssx, s_cplpe_sdegfp, s_cplpe_udegfp, s_cplpe_ldegfp, s_cplpe_adegfp, &
         s_cplpe_tdegfp, s_cplpe_osdpsx, s_cplpe_sopsfp, s_cplpe_popsfp, s_cplpe_topsfp, s_cplpe_peaddx, &
         s_cplpe_peadwx, s_cplpe_peadpx, s_cplpe_delt60, s_cplpe_slme, s_cplpe_slsm, s_cplpe_ulsm, s_cplpe_llsm, &
         s_cplpe_alsm, s_cplpe_sosed, s_cplpe_sltmp, s_cplpe_ultmp, s_cplpe_lgtmp, s_cplpe_mst, s_cplpe_frac, &
         s_cplpe_pssif, s_cplpe_sdpsif, s_cplpe_peafxm, s_cplpe_peacnm, s_cplpe_gpspm, s_cplpe_spspm, &
         s_cplpe_upspm, s_cplpe_lpspm, s_cplpe_apspm, s_cplpe_sps, s_cplpe_ups, s_cplpe_ips, s_cplpe_lps, &
         s_cplpe_aps, s_cplpe_tps, s_cplpe_tpst, s_cplpe_totps, s_cplpe_sxjct, s_cplpe_uxjct, s_cplpe_lxjct, &
         s_cplpe_axjct, s_cplpe_sxst, s_cplpe_uxst, s_cplpe_lxst, s_cplpe_axst, s_cplpe_pscfx1, s_cplpe_pscfx2, &
         s_cplpe_pscfx3, s_cplpe_pscfx4, s_cplpe_sosdps, s_cplpe_sopest, s_cplpe_popst, s_cplpe_topst, &
         s_cplpe_pscfx5, s_cplpe_pscfx6, s_cplpe_peadep, s_cplpe_datim, s_cplpe_psflag, s_cplpe_prec, &
         s_cplpe_soilm, s_cplpe_lipss, s_cplpe_lisdps, s_cplpe_totpst, s_cplpe_sdps, s_cplpe_tspss, s_cplpe_sspss, &
         s_cplpe_degps, s_cplpe_peaddr, s_cplpe_peadwt

   EQUIVALENCE &
         (s_cplpe_airtfg, hspf_scratch_storage(1)), (s_cplpe_snowfg, hspf_scratch_storage(2)), &
         (s_cplpe_pwatfg, hspf_scratch_storage(3)), (s_cplpe_sedfg, hspf_scratch_storage(4)), &
         (s_cplpe_pstfg, hspf_scratch_storage(5)), (s_cplpe_pwgfg, hspf_scratch_storage(6)), &
         (s_cplpe_pqalfg, hspf_scratch_storage(7)), (s_cplpe_mstlfg, hspf_scratch_storage(8)), &
         (s_cplpe_pestfg, hspf_scratch_storage(9)), (s_cplpe_nitrfg, hspf_scratch_storage(10)), &
         (s_cplpe_phosfg, hspf_scratch_storage(11)), (s_cplpe_tracfg, hspf_scratch_storage(12)), &
         (s_cplpe_agfg, hspf_scratch_storage(13)), (s_cplpe_pflag, hspf_scratch_storage(14)), &
         (s_cplpe_bflag, hspf_scratch_storage(26)), (s_cplpe_pivl, hspf_scratch_storage(38)), &
         (s_cplpe_bivl, hspf_scratch_storage(39)), (s_cplpe_pyrend, hspf_scratch_storage(40)), &
         (s_cplpe_byrend, hspf_scratch_storage(41)), (s_cplpe_perpfg, hspf_scratch_storage(42)), &
         (s_cplpe_perbfg, hspf_scratch_storage(43)), (s_cplpe_uunits, hspf_scratch_storage(44)), &
         (s_cplpe_iunits, hspf_scratch_storage(45)), (s_cplpe_ounits, hspf_scratch_storage(46)), &
         (s_cplpe_punit, hspf_scratch_storage(47)), (s_cplpe_bunit, hspf_scratch_storage(49)), &
         (s_cplpe_messu, hspf_scratch_storage(51)), (s_cplpe_msgfl, hspf_scratch_storage(52)), &
         (s_cplpe_lsno, hspf_scratch_storage(53)), (s_cplpe_lsid, hspf_scratch_storage(54)), &
         (s_cplpe_delt, hspf_scratch_storage(59)), (s_cplpe_delt60, hspf_scratch_storage(60)), &
         (s_cplpe_delt5, hspf_scratch_storage(61)), (s_cplpe_nday, hspf_scratch_storage(62)), &
         (s_cplpe_ndays, hspf_scratch_storage(74)), (s_cplpe_dumw, hspf_scratch_storage(75)), &
         (s_cplpe_hrfg, hspf_scratch_storage(77)), (s_cplpe_dayfg, hspf_scratch_storage(78)), &
         (s_cplpe_stfg, hspf_scratch_storage(79)), (s_cplpe_edayfg, hspf_scratch_storage(80)), &
         (s_cplpe_emonfg, hspf_scratch_storage(81)), (s_cplpe_epyrfg, hspf_scratch_storage(82)), &
         (s_cplpe_ebyrfg, hspf_scratch_storage(83)), (s_cplpe_yr, hspf_scratch_storage(84)), &
         (s_cplpe_mon, hspf_scratch_storage(85)), (s_cplpe_day, hspf_scratch_storage(86)), &
         (s_cplpe_hr, hspf_scratch_storage(87)), (s_cplpe_min, hspf_scratch_storage(88)), &
         (s_cplpe_ivl, hspf_scratch_storage(89)), (s_cplpe_ivl1, hspf_scratch_storage(90)), &
         (s_cplpe_pivlno, hspf_scratch_storage(91)), (s_cplpe_bivlno, hspf_scratch_storage(92)), &
         (s_cplpe_nxtmon, hspf_scratch_storage(93)), (s_cplpe_spafp, hspf_scratch_storage(94)), &
         (s_cplpe_spaknd, hspf_scratch_storage(95)), (s_cplpe_spivl, hspf_scratch_storage(96)), &
         (s_cplpe_spopno, hspf_scratch_storage(97)), (s_cplpe_spout, hspf_scratch_storage(98)), &
         (s_cplpe_spnund, hspf_scratch_storage(99)), (s_cplpe_dumgen, hspf_scratch_storage(100)), &
         (s_cplpe_dum1, hspf_scratch_storage(113)), (s_cplpe_precfp, hspf_scratch_storage(116)), &
         (s_cplpe_dum2, hspf_scratch_storage(117)), (s_cplpe_snif, hspf_scratch_storage(145)), &
         (s_cplpe_dum3, hspf_scratch_storage(150)), (s_cplpe_soild, hspf_scratch_storage(812)), &
         (s_cplpe_slme, hspf_scratch_storage(816)), (s_cplpe_slsm, hspf_scratch_storage(817)), &
         (s_cplpe_ulsm, hspf_scratch_storage(818)), (s_cplpe_llsm, hspf_scratch_storage(819)), &
         (s_cplpe_alsm, hspf_scratch_storage(820)), (s_cplpe_dum4, hspf_scratch_storage(821)), &
         (s_cplpe_sosed, hspf_scratch_storage(1341)), (s_cplpe_dum5, hspf_scratch_storage(1342)), &
         (s_cplpe_sosdfp, hspf_scratch_storage(1354)), (s_cplpe_dum6, hspf_scratch_storage(1355)), &
         (s_cplpe_sltmp, hspf_scratch_storage(1434)), (s_cplpe_ultmp, hspf_scratch_storage(1435)), &
         (s_cplpe_lgtmp, hspf_scratch_storage(1436)), (s_cplpe_dum7, hspf_scratch_storage(1437)), &
         (s_cplpe_sltfp, hspf_scratch_storage(1445)), (s_cplpe_ultfp, hspf_scratch_storage(1446)), &
         (s_cplpe_lgtfp, hspf_scratch_storage(1447)), (s_cplpe_dum8, hspf_scratch_storage(1448)), &
         (s_cplpe_mst, hspf_scratch_storage(3634)), (s_cplpe_frac, hspf_scratch_storage(3639)), &
         (s_cplpe_mstfp, hspf_scratch_storage(3647)), (s_cplpe_fracfp, hspf_scratch_storage(3652)), &
         (s_cplpe_pssif, hspf_scratch_storage(3660)), (s_cplpe_sdpsif, hspf_scratch_storage(3735)), &
         (s_cplpe_lipssx, hspf_scratch_storage(3765)), (s_cplpe_lisdpx, hspf_scratch_storage(3780))&
         , &
         (s_cplpe_peaffp, hspf_scratch_storage(3786)), (s_cplpe_peacfp, hspf_scratch_storage(3795))&
         , &
         (s_cplpe_npst, hspf_scratch_storage(3804)), (s_cplpe_itmxps, hspf_scratch_storage(3805)), &
         (s_cplpe_adopfg, hspf_scratch_storage(3808)), (s_cplpe_peadfg, hspf_scratch_storage(3811))&
         , &
         (s_cplpe_peafxm, hspf_scratch_storage(3829)), (s_cplpe_peacnm, hspf_scratch_storage(3937))&
         , &
         (s_cplpe_gpspm, hspf_scratch_storage(4045)), (s_cplpe_spspm, hspf_scratch_storage(4069)), &
         (s_cplpe_upspm, hspf_scratch_storage(4093)), (s_cplpe_lpspm, hspf_scratch_storage(4117)), &
         (s_cplpe_apspm, hspf_scratch_storage(4141)), (s_cplpe_aggtfg, hspf_scratch_storage(4165)), &
         (s_cplpe_pswcnt, hspf_scratch_storage(4166)), (s_cplpe_psecnt, hspf_scratch_storage(4172))&
         , &
         (s_cplpe_scvfg, hspf_scratch_storage(4173)), (s_cplpe_ucvfg, hspf_scratch_storage(4176)), &
         (s_cplpe_lcvfg, hspf_scratch_storage(4179)), (s_cplpe_acvfg, hspf_scratch_storage(4182)), &
         (s_cplpe_sps, hspf_scratch_storage(4185)), (s_cplpe_ups, hspf_scratch_storage(4194)), &
         (s_cplpe_ips, hspf_scratch_storage(4203)), (s_cplpe_lps, hspf_scratch_storage(4206)), &
         (s_cplpe_aps, hspf_scratch_storage(4215)), (s_cplpe_tps, hspf_scratch_storage(4224)), &
         (s_cplpe_tpst, hspf_scratch_storage(4233)), (s_cplpe_totps, hspf_scratch_storage(4248)), &
         (s_cplpe_sxjct, hspf_scratch_storage(4263)), (s_cplpe_uxjct, hspf_scratch_storage(4266)), &
         (s_cplpe_lxjct, hspf_scratch_storage(4269)), (s_cplpe_axjct, hspf_scratch_storage(4272)), &
         (s_cplpe_sxst, hspf_scratch_storage(4275)), (s_cplpe_uxst, hspf_scratch_storage(4278)), &
         (s_cplpe_lxst, hspf_scratch_storage(4281)), (s_cplpe_axst, hspf_scratch_storage(4284)), &
         (s_cplpe_spsfp, hspf_scratch_storage(4287)), (s_cplpe_upsfp, hspf_scratch_storage(4296)), &
         (s_cplpe_ipsfp, hspf_scratch_storage(4305)), (s_cplpe_lpsfp, hspf_scratch_storage(4308)), &
         (s_cplpe_apsfp, hspf_scratch_storage(4317)), (s_cplpe_tpsfp, hspf_scratch_storage(4326)), &
         (s_cplpe_tpesfp, hspf_scratch_storage(4335)), (s_cplpe_tpstfp, hspf_scratch_storage(4350))&
         , &
         (s_cplpe_pscfx1, hspf_scratch_storage(4353)), (s_cplpe_pscfx2, hspf_scratch_storage(4383))&
         , &
         (s_cplpe_pscfx3, hspf_scratch_storage(4458)), (s_cplpe_pscfx4, hspf_scratch_storage(4503))&
         , &
         (s_cplpe_sosdps, hspf_scratch_storage(4578)), (s_cplpe_sopest, hspf_scratch_storage(4581))&
         , &
         (s_cplpe_popst, hspf_scratch_storage(4584)), (s_cplpe_topst, hspf_scratch_storage(4587)), &
         (s_cplpe_pscfx5, hspf_scratch_storage(4590)), (s_cplpe_pscfx6, hspf_scratch_storage(4635))&
         , &
         (s_cplpe_peadep, hspf_scratch_storage(4680)), (s_cplpe_sdpsfp, hspf_scratch_storage(4689))&
         , &
         (s_cplpe_tspssx, hspf_scratch_storage(4695)), (s_cplpe_sspssx, hspf_scratch_storage(4710))&
         , &
         (s_cplpe_sdegfp, hspf_scratch_storage(4719)), (s_cplpe_udegfp, hspf_scratch_storage(4722))&
         , &
         (s_cplpe_ldegfp, hspf_scratch_storage(4725)), (s_cplpe_adegfp, hspf_scratch_storage(4728))&
         , &
         (s_cplpe_tdegfp, hspf_scratch_storage(4731)), (s_cplpe_osdpsx, hspf_scratch_storage(4734))&
         , &
         (s_cplpe_sopsfp, hspf_scratch_storage(4737)), (s_cplpe_popsfp, hspf_scratch_storage(4740))&
         , &
         (s_cplpe_topsfp, hspf_scratch_storage(4743)), (s_cplpe_peaddx, hspf_scratch_storage(4746))&
         , &
         (s_cplpe_peadwx, hspf_scratch_storage(4755)), (s_cplpe_peadpx, hspf_scratch_storage(4764))&
         , &
         (s_cplpe_dumper, hspf_scratch_storage(4773))
   EQUIVALENCE(s_cplpe_asvec, s_cplpe_airtfg), (s_cplpe_unit, s_cplpe_uunits), (s_cplpe_timfg, &
         s_cplpe_hrfg), (s_cplpe_datim, s_cplpe_yr), (s_cplpe_prec, s_cplpe_snif), (s_cplpe_soilm, &
         s_cplpe_slme), (s_cplpe_lipss, s_cplpe_pssif(1, 1, 1)), (s_cplpe_lisdps, s_cplpe_sdpsif(1, &
         1, 1)), (s_cplpe_psflag, s_cplpe_npst), (s_cplpe_totpst, s_cplpe_totps(1, 1)), (&
         s_cplpe_sdps, &
         s_cplpe_pscfx1(1, 1, 1)), (s_cplpe_tspss, s_cplpe_pscfx2(1, 1, 1)), (s_cplpe_sspss, &
         s_cplpe_pscfx3(1, 1, 1)), (s_cplpe_degps, s_cplpe_pscfx4(1, 1, 1)), (s_cplpe_peaddr, &
         s_cplpe_pscfx5(1, 1, 1)), (s_cplpe_peadwt, s_cplpe_pscfx6(1, 1, 1))

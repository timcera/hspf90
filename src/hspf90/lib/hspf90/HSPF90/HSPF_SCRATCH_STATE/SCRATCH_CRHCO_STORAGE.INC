   ! CRHCO.INC
   INTEGER :: s_crhco_mxcons, s_crhco_mxcon2
   PARAMETER(s_crhco_mxcons=10)
   PARAMETER(s_crhco_mxcon2=20)
   INTEGER :: s_crhco_hydrfg, s_crhco_adfg, s_crhco_consfg, s_crhco_htfg, s_crhco_sedfg, &
         s_crhco_gqfg, s_crhco_oxfg, s_crhco_nutfg, s_crhco_plkfg, s_crhco_phfg, s_crhco_acidfg, &
         s_crhco_dumz(2), s_crhco_pflag(11), s_crhco_bflag(11), s_crhco_dumy(1), s_crhco_pivl, &
         s_crhco_bivl, s_crhco_pyrend, s_crhco_byrend, s_crhco_rchpfg, s_crhco_rchbfg, &
         s_crhco_uunits, s_crhco_iunits, s_crhco_ounits, s_crhco_punit(2), s_crhco_bunit(2), &
         s_crhco_messu, s_crhco_msgfl, s_crhco_rchno, s_crhco_rchid(5), s_crhco_nday(12), &
         s_crhco_ndays, s_crhco_lkfg, s_crhco_nexits, s_crhco_hrfg, s_crhco_dayfg, s_crhco_stfg, &
         s_crhco_edayfg, s_crhco_emonfg, s_crhco_epyrfg, s_crhco_ebyrfg, s_crhco_yr, s_crhco_mon, &
         s_crhco_day, s_crhco_hr, s_crhco_min, s_crhco_ivl, s_crhco_ivl1, s_crhco_pivlno, &
         s_crhco_bivlno, s_crhco_nxtmon, s_crhco_spafp, s_crhco_spaknd, s_crhco_spivl, &
         s_crhco_spopno, s_crhco_spout, s_crhco_spnund, s_crhco_dumgen(13), s_crhco_precfp, &
         s_crhco_volfp, s_crhco_safp, s_crhco_icnfp(s_crhco_mxcons), &
         s_crhco_rccnfp(s_crhco_mxcons), &
         s_crhco_coaffp(s_crhco_mxcons), s_crhco_coacfp(s_crhco_mxcons), s_crhco_ncons, &
         s_crhco_coadfg(s_crhco_mxcon2), s_crhco_cnwcnt(s_crhco_mxcons), &
         s_crhco_cnfp(s_crhco_mxcons), &
         s_crhco_rocnfp(s_crhco_mxcons), s_crhco_ocnfp(mxexit, s_crhco_mxcons), &
         s_crhco_coaddx(s_crhco_mxcons), s_crhco_coadwx(s_crhco_mxcons), &
         s_crhco_coadpx(s_crhco_mxcons)
   REAL :: s_crhco_delt, s_crhco_delt60, s_crhco_delts, s_crhco_prec, s_crhco_sarea, &
         s_crhco_srovol, s_crhco_erovol, s_crhco_sovol(mxexit), s_crhco_eovol(mxexit), &
         s_crhco_cnif(s_crhco_mxcons, 5), s_crhco_conid(5, s_crhco_mxcons), &
         s_crhco_cqtyid(2, s_crhco_mxcons), &
         s_crhco_cconcd(2, s_crhco_mxcons), s_crhco_cconv(s_crhco_mxcons), s_crhco_coafxm(12, &
         s_crhco_mxcons), s_crhco_coacnm(12, s_crhco_mxcons), s_crhco_cncf1(s_crhco_mxcons, 5), &
         s_crhco_cncf2(mxexit, s_crhco_mxcons, 5), s_crhco_cncf3(s_crhco_mxcons, 5), s_crhco_cncf4(&
         s_crhco_mxcons, 5), s_crhco_coadep(s_crhco_mxcons)
   REAL(KIND=REAL64) :: s_crhco_vol, s_crhco_vols, s_crhco_con(s_crhco_mxcons), &
         s_crhco_cnst(s_crhco_mxcons, 5)
   INTEGER :: s_crhco_dum1(505), s_crhco_dum2(207), s_crhco_dum3(3051), s_crhco_dum4(715), &
         s_crhco_dum5(107), s_crhco_dum6(605), s_crhco_dum7(8085), s_crhco_dumrch(39502)
   INTEGER :: s_crhco_asvec(11), s_crhco_unit(7), s_crhco_timfg(6), s_crhco_datim(5)
   REAL :: s_crhco_icon(s_crhco_mxcons), s_crhco_rocon(s_crhco_mxcons), &
         s_crhco_ocon(mxexit, s_crhco_mxcons), s_crhco_coaddr(s_crhco_mxcons), &
         s_crhco_coadwt(s_crhco_mxcons)
   REAL(KIND=REAL64) :: s_crhco_rcon(s_crhco_mxcons)

   PUBLIC :: &
         s_crhco_mxcons, s_crhco_mxcon2, s_crhco_hydrfg, s_crhco_pflag, s_crhco_bflag, s_crhco_uunits, &
         s_crhco_messu, s_crhco_msgfl, s_crhco_rchno, s_crhco_ndays, s_crhco_nexits, s_crhco_mon, s_crhco_day, &
         s_crhco_ivl1, s_crhco_nxtmon, s_crhco_precfp, s_crhco_safp, s_crhco_icnfp, s_crhco_rccnfp, s_crhco_coaffp, &
         s_crhco_coacfp, s_crhco_ncons, s_crhco_coadfg, s_crhco_cnwcnt, s_crhco_cnfp, s_crhco_rocnfp, &
         s_crhco_ocnfp, s_crhco_coaddx, s_crhco_coadwx, s_crhco_coadpx, s_crhco_delt60, s_crhco_prec, &
         s_crhco_sarea, s_crhco_srovol, s_crhco_erovol, s_crhco_sovol, s_crhco_eovol, s_crhco_cnif, s_crhco_conid, &
         s_crhco_cqtyid, s_crhco_cconcd, s_crhco_cconv, s_crhco_coafxm, s_crhco_coacnm, s_crhco_cncf1, &
         s_crhco_cncf2, s_crhco_cncf3, s_crhco_cncf4, s_crhco_coadep, s_crhco_vol, s_crhco_vols, s_crhco_con, &
         s_crhco_cnst, s_crhco_datim, s_crhco_icon, s_crhco_rocon, s_crhco_ocon, s_crhco_coaddr, s_crhco_coadwt, &
         s_crhco_rcon

   EQUIVALENCE &
         (s_crhco_hydrfg, hspf_scratch_storage(1)), (s_crhco_adfg, hspf_scratch_storage(2)), &
         (s_crhco_consfg, hspf_scratch_storage(3)), (s_crhco_htfg, hspf_scratch_storage(4)), &
         (s_crhco_sedfg, hspf_scratch_storage(5)), (s_crhco_gqfg, hspf_scratch_storage(6)), &
         (s_crhco_oxfg, hspf_scratch_storage(7)), (s_crhco_nutfg, hspf_scratch_storage(8)), &
         (s_crhco_plkfg, hspf_scratch_storage(9)), (s_crhco_phfg, hspf_scratch_storage(10)), &
         (s_crhco_acidfg, hspf_scratch_storage(11)), (s_crhco_dumz, hspf_scratch_storage(12)), &
         (s_crhco_pflag, hspf_scratch_storage(14)), (s_crhco_bflag, hspf_scratch_storage(25)), &
         (s_crhco_dumy, hspf_scratch_storage(36)), (s_crhco_pivl, hspf_scratch_storage(37)), &
         (s_crhco_bivl, hspf_scratch_storage(38)), (s_crhco_pyrend, hspf_scratch_storage(39)), &
         (s_crhco_byrend, hspf_scratch_storage(40)), (s_crhco_rchpfg, hspf_scratch_storage(41)), &
         (s_crhco_rchbfg, hspf_scratch_storage(42)), (s_crhco_uunits, hspf_scratch_storage(43)), &
         (s_crhco_iunits, hspf_scratch_storage(44)), (s_crhco_ounits, hspf_scratch_storage(45)), &
         (s_crhco_punit, hspf_scratch_storage(46)), (s_crhco_bunit, hspf_scratch_storage(48)), &
         (s_crhco_messu, hspf_scratch_storage(50)), (s_crhco_msgfl, hspf_scratch_storage(51)), &
         (s_crhco_rchno, hspf_scratch_storage(52)), (s_crhco_rchid, hspf_scratch_storage(53)), &
         (s_crhco_delt, hspf_scratch_storage(58)), (s_crhco_delt60, hspf_scratch_storage(59)), &
         (s_crhco_delts, hspf_scratch_storage(60)), (s_crhco_nday, hspf_scratch_storage(61)), &
         (s_crhco_ndays, hspf_scratch_storage(73)), (s_crhco_lkfg, hspf_scratch_storage(74)), &
         (s_crhco_nexits, hspf_scratch_storage(75)), (s_crhco_hrfg, hspf_scratch_storage(76)), &
         (s_crhco_dayfg, hspf_scratch_storage(77)), (s_crhco_stfg, hspf_scratch_storage(78)), &
         (s_crhco_edayfg, hspf_scratch_storage(79)), (s_crhco_emonfg, hspf_scratch_storage(80)), &
         (s_crhco_epyrfg, hspf_scratch_storage(81)), (s_crhco_ebyrfg, hspf_scratch_storage(82)), &
         (s_crhco_yr, hspf_scratch_storage(83)), (s_crhco_mon, hspf_scratch_storage(84)), &
         (s_crhco_day, hspf_scratch_storage(85)), (s_crhco_hr, hspf_scratch_storage(86)), &
         (s_crhco_min, hspf_scratch_storage(87)), (s_crhco_ivl, hspf_scratch_storage(88)), &
         (s_crhco_ivl1, hspf_scratch_storage(89)), (s_crhco_pivlno, hspf_scratch_storage(90)), &
         (s_crhco_bivlno, hspf_scratch_storage(91)), (s_crhco_nxtmon, hspf_scratch_storage(92)), &
         (s_crhco_spafp, hspf_scratch_storage(93)), (s_crhco_spaknd, hspf_scratch_storage(94)), &
         (s_crhco_spivl, hspf_scratch_storage(95)), (s_crhco_spopno, hspf_scratch_storage(96)), &
         (s_crhco_spout, hspf_scratch_storage(97)), (s_crhco_spnund, hspf_scratch_storage(98)), &
         (s_crhco_dumgen, hspf_scratch_storage(99)), (s_crhco_dum1, hspf_scratch_storage(112)), &
         (s_crhco_prec, hspf_scratch_storage(617)), (s_crhco_dum2, hspf_scratch_storage(618)), &
         (s_crhco_precfp, hspf_scratch_storage(825)), (s_crhco_dum3, hspf_scratch_storage(826)), &
         (s_crhco_vol, hspf_scratch_storage(3877)), (s_crhco_vols, hspf_scratch_storage(3879)), &
         (s_crhco_dum4, hspf_scratch_storage(3881)), (s_crhco_sarea, hspf_scratch_storage(4596)), &
         (s_crhco_dum5, hspf_scratch_storage(4597)), (s_crhco_volfp, hspf_scratch_storage(4704)), &
         (s_crhco_dum6, hspf_scratch_storage(4705)), (s_crhco_safp, hspf_scratch_storage(5310)), &
         (s_crhco_dum7, hspf_scratch_storage(5311)), (s_crhco_srovol, hspf_scratch_storage(13396)), &
         (s_crhco_erovol, hspf_scratch_storage(13397)), (s_crhco_sovol, hspf_scratch_storage(13398)&
         ), &
         (s_crhco_eovol, hspf_scratch_storage(13403)), (s_crhco_cnif, hspf_scratch_storage(13408)), &
         (s_crhco_icnfp, hspf_scratch_storage(13458)), (s_crhco_rccnfp, hspf_scratch_storage(13468)&
         ), &
         (s_crhco_coaffp, hspf_scratch_storage(13478)), &
         (s_crhco_coacfp, hspf_scratch_storage(13488)), &
         (s_crhco_ncons, hspf_scratch_storage(13498)), (s_crhco_coadfg, hspf_scratch_storage(13499)&
         ), &
         (s_crhco_conid, hspf_scratch_storage(13519)), (s_crhco_cqtyid, hspf_scratch_storage(13569)&
         ), &
         (s_crhco_cconcd, hspf_scratch_storage(13589)), (s_crhco_cconv, hspf_scratch_storage(13609)&
         ), &
         (s_crhco_coafxm, hspf_scratch_storage(13619)), &
         (s_crhco_coacnm, hspf_scratch_storage(13739)), &
         (s_crhco_cnwcnt, hspf_scratch_storage(13859)), (s_crhco_con, hspf_scratch_storage(13869)), &
         (s_crhco_cnst, hspf_scratch_storage(13889)), (s_crhco_cnfp, hspf_scratch_storage(13989)), &
         (s_crhco_cncf1, hspf_scratch_storage(13999)), (s_crhco_rocnfp, hspf_scratch_storage(14049)&
         ), &
         (s_crhco_cncf2, hspf_scratch_storage(14059)), (s_crhco_ocnfp, hspf_scratch_storage(14309))&
         , &
         (s_crhco_cncf3, hspf_scratch_storage(14359)), (s_crhco_cncf4, hspf_scratch_storage(14409))&
         , &
         (s_crhco_coadep, hspf_scratch_storage(14459)), &
         (s_crhco_coaddx, hspf_scratch_storage(14469)), &
         (s_crhco_coadwx, hspf_scratch_storage(14479)), &
         (s_crhco_coadpx, hspf_scratch_storage(14489)), &
         (s_crhco_dumrch, hspf_scratch_storage(14499))
   EQUIVALENCE(s_crhco_asvec, s_crhco_hydrfg), (s_crhco_unit, s_crhco_uunits), (s_crhco_timfg, &
         s_crhco_hrfg), (s_crhco_datim, s_crhco_yr), (s_crhco_icon, s_crhco_cnif(1, 1)), (&
         s_crhco_rcon, &
         s_crhco_cnst(1, 1)), (s_crhco_rocon, s_crhco_cncf1(1, 1)), (s_crhco_ocon, &
         s_crhco_cncf2(1, 1, 1)), (s_crhco_coaddr, s_crhco_cncf3(1, 1)), (s_crhco_coadwt, &
         s_crhco_cncf4(1, 1))

   ! CPLPQ.INC
   INTEGER :: s_cplpq_mxqual, s_cplpq_mxqal2
   PARAMETER(s_cplpq_mxqual=10)
   PARAMETER(s_cplpq_mxqal2=20)
   INTEGER :: s_cplpq_airtfg, s_cplpq_snowfg, s_cplpq_pwatfg, s_cplpq_sedfg, s_cplpq_pstfg, &
         s_cplpq_pwgfg, s_cplpq_pqalfg, s_cplpq_mstlfg, s_cplpq_pestfg, s_cplpq_nitrfg, &
         s_cplpq_phosfg, s_cplpq_tracfg, s_cplpq_agfg, s_cplpq_pflag(12), s_cplpq_bflag(12), &
         s_cplpq_pivl, s_cplpq_bivl, s_cplpq_pyrend, s_cplpq_byrend, s_cplpq_perpfg, &
         s_cplpq_perbfg, s_cplpq_uunits, s_cplpq_iunits, s_cplpq_ounits, s_cplpq_punit(2), &
         s_cplpq_bunit(2), s_cplpq_messu, s_cplpq_msgfl, s_cplpq_lsno, s_cplpq_lsid(5), &
         s_cplpq_nday(12), s_cplpq_ndays, s_cplpq_dumw(2), s_cplpq_hrfg, s_cplpq_dayfg, &
         s_cplpq_stfg, s_cplpq_edayfg, s_cplpq_emonfg, s_cplpq_epyrfg, s_cplpq_ebyrfg, s_cplpq_yr, &
         s_cplpq_mon, s_cplpq_day, s_cplpq_hr, s_cplpq_min, s_cplpq_ivl, s_cplpq_ivl1, &
         s_cplpq_pivlno, s_cplpq_bivlno, s_cplpq_nxtmon, s_cplpq_spafp, s_cplpq_spaknd, &
         s_cplpq_spivl, s_cplpq_spopno, s_cplpq_spout, s_cplpq_spnund, s_cplpq_dumgen(13), &
         s_cplpq_precfp, s_cplpq_slifp, s_cplpq_ilifp, s_cplpq_alifp, s_cplpq_sofp, s_cplpq_iofp, &
         s_cplpq_aofp, s_cplpq_pofp, s_cplpq_slsdfp, s_cplpq_wsdfp, s_cplpq_csdfp, &
         s_cplpq_sliqox(s_cplpq_mxqual), s_cplpq_sliqsx(s_cplpq_mxqual), &
         s_cplpq_iliqcx(s_cplpq_mxqual), s_cplpq_aliqcx(s_cplpq_mxqual), &
         s_cplpq_pqaffp(s_cplpq_mxqual), s_cplpq_pqacfp(s_cplpq_mxqual), &
         s_cplpq_nqual, s_cplpq_nqsd, s_cplpq_nqof, s_cplpq_nqif, s_cplpq_nqgw, &
         s_cplpq_pqadfg(s_cplpq_mxqal2), s_cplpq_qsdfg(s_cplpq_mxqual), &
         s_cplpq_qsdfp(s_cplpq_mxqual), s_cplpq_vpfwfg(s_cplpq_mxqual), &
         s_cplpq_vpfsfg(s_cplpq_mxqual), s_cplpq_qsofg(s_cplpq_mxqual), &
         s_cplpq_qsofp(s_cplpq_mxqual), s_cplpq_vqofg(s_cplpq_mxqual), &
         s_cplpq_qifwfg(s_cplpq_mxqual), s_cplpq_qifwfp(s_cplpq_mxqual), &
         s_cplpq_viqcfg(s_cplpq_mxqual), s_cplpq_qagwfg(s_cplpq_mxqual), &
         s_cplpq_qagwfp(s_cplpq_mxqual), s_cplpq_vaqcfg(s_cplpq_mxqual), &
         s_cplpq_qualid(3, s_cplpq_mxqual), s_cplpq_qtyid(1, s_cplpq_mxqual), &
         s_cplpq_sqofp(s_cplpq_mxqual), s_cplpq_soqspx(s_cplpq_mxqual)
   INTEGER :: s_cplpq_ioqcfp(s_cplpq_mxqual), s_cplpq_aoqcfp(s_cplpq_mxqual), &
         s_cplpq_wsqsfp(s_cplpq_mxqual), s_cplpq_scqsfp(s_cplpq_mxqual), &
         s_cplpq_soqsfp(s_cplpq_mxqual), s_cplpq_soqofp(s_cplpq_mxqual), &
         s_cplpq_soqocx(s_cplpq_mxqual), s_cplpq_soqfp(s_cplpq_mxqual), &
         s_cplpq_soqcfp(s_cplpq_mxqual), s_cplpq_ioqfp(s_cplpq_mxqual), &
         s_cplpq_aoqfp(s_cplpq_mxqual), s_cplpq_poqfp(s_cplpq_mxqual), &
         s_cplpq_poqcfp(s_cplpq_mxqual), s_cplpq_pqaddx(s_cplpq_mxqual), &
         s_cplpq_pqadwx(s_cplpq_mxqual), s_cplpq_pqadpx(s_cplpq_mxqual), &
         s_cplpq_isqofp(s_cplpq_mxqual)
   REAL :: s_cplpq_delt, s_cplpq_delt60, s_cplpq_delt5, s_cplpq_snif(5), &
         s_cplpq_pwif(5, 5), s_cplpq_pwcf1(6, 5), s_cplpq_sdif(5), s_cplpq_sdcf1(2, 5), &
         s_cplpq_lifac(4), s_cplpq_pqif(s_cplpq_mxqual, 5), s_cplpq_sliqsp(s_cplpq_mxqual), &
         s_cplpq_iliqc(s_cplpq_mxqual), s_cplpq_aliqc(s_cplpq_mxqual), &
         s_cplpq_pqafxm(12, s_cplpq_mxqual), s_cplpq_pqacnm(12, s_cplpq_mxqual), &
         s_cplpq_potfwm(12, s_cplpq_mxqual), s_cplpq_potfsm(12, s_cplpq_mxqual), &
         s_cplpq_acqopm(12, s_cplpq_mxqual), s_cplpq_remqom(12, s_cplpq_mxqual), &
         s_cplpq_wsfac(s_cplpq_mxqual), s_cplpq_ioqcm(12, s_cplpq_mxqual), &
         s_cplpq_aoqcm(12, s_cplpq_mxqual), s_cplpq_sqo(s_cplpq_mxqual), &
         s_cplpq_potfw(s_cplpq_mxqual), s_cplpq_potfs(s_cplpq_mxqual), &
         s_cplpq_acqop(s_cplpq_mxqual), s_cplpq_remqop(s_cplpq_mxqual), &
         s_cplpq_ioqc(s_cplpq_mxqual), s_cplpq_aoqc(s_cplpq_mxqual), &
         s_cplpq_soqsp(s_cplpq_mxqual), s_cplpq_ioqce(s_cplpq_mxqual), &
         s_cplpq_aoqce(s_cplpq_mxqual), s_cplpq_pqcf1(s_cplpq_mxqual, 5), &
         s_cplpq_pqcf2(s_cplpq_mxqual, 5), s_cplpq_soqs(s_cplpq_mxqual), &
         s_cplpq_pqcf3(s_cplpq_mxqual, 5), s_cplpq_soqoc(s_cplpq_mxqual), &
         s_cplpq_soqual(s_cplpq_mxqual), s_cplpq_soqc(s_cplpq_mxqual), &
         s_cplpq_pqcf4(s_cplpq_mxqual, 5), s_cplpq_pqcf5(s_cplpq_mxqual, 5), &
         s_cplpq_poqual(s_cplpq_mxqual), s_cplpq_poqc(s_cplpq_mxqual), &
         s_cplpq_pqcf6(s_cplpq_mxqual, 5), s_cplpq_pqcf7(s_cplpq_mxqual, 5), &
         s_cplpq_pqadep(s_cplpq_mxqual), s_cplpq_isqo(s_cplpq_mxqual)
   INTEGER :: s_cplpq_dum1(3), s_cplpq_dum2(28), s_cplpq_dum3(170), s_cplpq_dum4, &
         s_cplpq_dum5, s_cplpq_dum6, s_cplpq_dum7(641), s_cplpq_dum8(162), s_cplpq_dum9(38), &
         s_cplpq_dum10(99), s_cplpq_dum11(11), s_cplpq_dum12(165), s_cplpq_dum13(82), &
         s_cplpq_dumper(14371)
   INTEGER :: s_cplpq_asvec(12), s_cplpq_unit(7), s_cplpq_timfg(6), s_cplpq_datim(5)
   REAL :: s_cplpq_prec, s_cplpq_surli, s_cplpq_ifwli, s_cplpq_agwli, s_cplpq_suro, &
         s_cplpq_ifwo, s_cplpq_agwo, s_cplpq_pero, s_cplpq_slsed, s_cplpq_wssd, s_cplpq_scrsd, &
         s_cplpq_sliqo(s_cplpq_mxqual), s_cplpq_washqs(s_cplpq_mxqual), &
         s_cplpq_scrqs(s_cplpq_mxqual), s_cplpq_soqo(s_cplpq_mxqual), &
         s_cplpq_ioqual(s_cplpq_mxqual), s_cplpq_aoqual(s_cplpq_mxqual), &
         s_cplpq_pqaddr(s_cplpq_mxqual), s_cplpq_pqadwt(s_cplpq_mxqual)

   PUBLIC :: &
         s_cplpq_mxqual, s_cplpq_mxqal2, s_cplpq_pwatfg, s_cplpq_sedfg, s_cplpq_pwgfg, s_cplpq_pflag, &
         s_cplpq_bflag, s_cplpq_uunits, s_cplpq_messu, s_cplpq_msgfl, s_cplpq_lsno, s_cplpq_ndays, s_cplpq_dayfg, &
         s_cplpq_mon, s_cplpq_day, s_cplpq_ivl1, s_cplpq_nxtmon, s_cplpq_precfp, s_cplpq_ilifp, s_cplpq_alifp, &
         s_cplpq_sofp, s_cplpq_iofp, s_cplpq_aofp, s_cplpq_pofp, s_cplpq_slsdfp, s_cplpq_wsdfp, s_cplpq_csdfp, &
         s_cplpq_sliqox, s_cplpq_sliqsx, s_cplpq_iliqcx, s_cplpq_aliqcx, s_cplpq_pqaffp, s_cplpq_pqacfp, &
         s_cplpq_nqual, s_cplpq_nqsd, s_cplpq_nqof, s_cplpq_nqif, s_cplpq_nqgw, s_cplpq_pqadfg, s_cplpq_qsdfg, &
         s_cplpq_qsdfp, s_cplpq_vpfwfg, s_cplpq_vpfsfg, s_cplpq_qsofg, s_cplpq_qsofp, s_cplpq_vqofg, &
         s_cplpq_qifwfg, s_cplpq_qifwfp, s_cplpq_viqcfg, s_cplpq_qagwfg, s_cplpq_qagwfp, s_cplpq_vaqcfg, &
         s_cplpq_qualid, s_cplpq_qtyid, s_cplpq_sqofp, s_cplpq_soqspx, s_cplpq_ioqcfp, s_cplpq_aoqcfp, &
         s_cplpq_wsqsfp, s_cplpq_scqsfp, s_cplpq_soqsfp, s_cplpq_soqofp, s_cplpq_soqocx, s_cplpq_soqfp, &
         s_cplpq_soqcfp, s_cplpq_ioqfp, s_cplpq_aoqfp, s_cplpq_poqfp, s_cplpq_poqcfp, s_cplpq_pqaddx, &
         s_cplpq_pqadwx, s_cplpq_pqadpx, s_cplpq_isqofp, s_cplpq_delt60, s_cplpq_lifac, s_cplpq_pqif, &
         s_cplpq_sliqsp, s_cplpq_iliqc, s_cplpq_aliqc, s_cplpq_pqafxm, s_cplpq_pqacnm, s_cplpq_potfwm, &
         s_cplpq_potfsm, s_cplpq_acqopm, s_cplpq_remqom, s_cplpq_wsfac, s_cplpq_ioqcm, s_cplpq_aoqcm, s_cplpq_sqo, &
         s_cplpq_potfw, s_cplpq_potfs, s_cplpq_acqop, s_cplpq_remqop, s_cplpq_ioqc, s_cplpq_aoqc, s_cplpq_soqsp, &
         s_cplpq_ioqce, s_cplpq_aoqce, s_cplpq_pqcf1, s_cplpq_pqcf2, s_cplpq_soqs, s_cplpq_pqcf3, s_cplpq_soqoc, &
         s_cplpq_soqual, s_cplpq_soqc, s_cplpq_pqcf4, s_cplpq_pqcf5, s_cplpq_poqual, s_cplpq_poqc, s_cplpq_pqcf6, &
         s_cplpq_pqcf7, s_cplpq_pqadep, s_cplpq_isqo, s_cplpq_datim, s_cplpq_prec, s_cplpq_ifwli, s_cplpq_agwli, &
         s_cplpq_suro, s_cplpq_ifwo, s_cplpq_agwo, s_cplpq_pero, s_cplpq_slsed, s_cplpq_wssd, s_cplpq_scrsd, &
         s_cplpq_sliqo, s_cplpq_washqs, s_cplpq_scrqs, s_cplpq_soqo, s_cplpq_ioqual, s_cplpq_aoqual, &
         s_cplpq_pqaddr, s_cplpq_pqadwt

   EQUIVALENCE &
         (s_cplpq_airtfg, hspf_scratch_storage(1)), (s_cplpq_snowfg, hspf_scratch_storage(2)), &
         (s_cplpq_pwatfg, hspf_scratch_storage(3)), (s_cplpq_sedfg, hspf_scratch_storage(4)), &
         (s_cplpq_pstfg, hspf_scratch_storage(5)), (s_cplpq_pwgfg, hspf_scratch_storage(6)), &
         (s_cplpq_pqalfg, hspf_scratch_storage(7)), (s_cplpq_mstlfg, hspf_scratch_storage(8)), &
         (s_cplpq_pestfg, hspf_scratch_storage(9)), (s_cplpq_nitrfg, hspf_scratch_storage(10)), &
         (s_cplpq_phosfg, hspf_scratch_storage(11)), (s_cplpq_tracfg, hspf_scratch_storage(12)), &
         (s_cplpq_agfg, hspf_scratch_storage(13)), (s_cplpq_pflag, hspf_scratch_storage(14)), &
         (s_cplpq_bflag, hspf_scratch_storage(26)), (s_cplpq_pivl, hspf_scratch_storage(38)), &
         (s_cplpq_bivl, hspf_scratch_storage(39)), (s_cplpq_pyrend, hspf_scratch_storage(40)), &
         (s_cplpq_byrend, hspf_scratch_storage(41)), (s_cplpq_perpfg, hspf_scratch_storage(42)), &
         (s_cplpq_perbfg, hspf_scratch_storage(43)), (s_cplpq_uunits, hspf_scratch_storage(44)), &
         (s_cplpq_iunits, hspf_scratch_storage(45)), (s_cplpq_ounits, hspf_scratch_storage(46)), &
         (s_cplpq_punit, hspf_scratch_storage(47)), (s_cplpq_bunit, hspf_scratch_storage(49)), &
         (s_cplpq_messu, hspf_scratch_storage(51)), (s_cplpq_msgfl, hspf_scratch_storage(52)), &
         (s_cplpq_lsno, hspf_scratch_storage(53)), (s_cplpq_lsid, hspf_scratch_storage(54)), &
         (s_cplpq_delt, hspf_scratch_storage(59)), (s_cplpq_delt60, hspf_scratch_storage(60)), &
         (s_cplpq_delt5, hspf_scratch_storage(61)), (s_cplpq_nday, hspf_scratch_storage(62)), &
         (s_cplpq_ndays, hspf_scratch_storage(74)), (s_cplpq_dumw, hspf_scratch_storage(75)), &
         (s_cplpq_hrfg, hspf_scratch_storage(77)), (s_cplpq_dayfg, hspf_scratch_storage(78)), &
         (s_cplpq_stfg, hspf_scratch_storage(79)), (s_cplpq_edayfg, hspf_scratch_storage(80)), &
         (s_cplpq_emonfg, hspf_scratch_storage(81)), (s_cplpq_epyrfg, hspf_scratch_storage(82)), &
         (s_cplpq_ebyrfg, hspf_scratch_storage(83)), (s_cplpq_yr, hspf_scratch_storage(84)), &
         (s_cplpq_mon, hspf_scratch_storage(85)), (s_cplpq_day, hspf_scratch_storage(86)), &
         (s_cplpq_hr, hspf_scratch_storage(87)), (s_cplpq_min, hspf_scratch_storage(88)), &
         (s_cplpq_ivl, hspf_scratch_storage(89)), (s_cplpq_ivl1, hspf_scratch_storage(90)), &
         (s_cplpq_pivlno, hspf_scratch_storage(91)), (s_cplpq_bivlno, hspf_scratch_storage(92)), &
         (s_cplpq_nxtmon, hspf_scratch_storage(93)), (s_cplpq_spafp, hspf_scratch_storage(94)), &
         (s_cplpq_spaknd, hspf_scratch_storage(95)), (s_cplpq_spivl, hspf_scratch_storage(96)), &
         (s_cplpq_spopno, hspf_scratch_storage(97)), (s_cplpq_spout, hspf_scratch_storage(98)), &
         (s_cplpq_spnund, hspf_scratch_storage(99)), (s_cplpq_dumgen, hspf_scratch_storage(100)), &
         (s_cplpq_dum1, hspf_scratch_storage(113)), (s_cplpq_precfp, hspf_scratch_storage(116)), &
         (s_cplpq_dum2, hspf_scratch_storage(117)), (s_cplpq_snif, hspf_scratch_storage(145)), &
         (s_cplpq_dum3, hspf_scratch_storage(150)), (s_cplpq_pwif, hspf_scratch_storage(320)), &
         (s_cplpq_dum4, hspf_scratch_storage(345)), (s_cplpq_slifp, hspf_scratch_storage(346)), &
         (s_cplpq_dum5, hspf_scratch_storage(347)), (s_cplpq_ilifp, hspf_scratch_storage(348)), &
         (s_cplpq_dum6, hspf_scratch_storage(349)), (s_cplpq_alifp, hspf_scratch_storage(350)), &
         (s_cplpq_dum7, hspf_scratch_storage(351)), (s_cplpq_pwcf1, hspf_scratch_storage(992)), &
         (s_cplpq_dum8, hspf_scratch_storage(1022)), (s_cplpq_sofp, hspf_scratch_storage(1184)), &
         (s_cplpq_iofp, hspf_scratch_storage(1185)), (s_cplpq_aofp, hspf_scratch_storage(1186)), &
         (s_cplpq_pofp, hspf_scratch_storage(1187)), (s_cplpq_dum9, hspf_scratch_storage(1188)), &
         (s_cplpq_sdif, hspf_scratch_storage(1226)), (s_cplpq_slsdfp, hspf_scratch_storage(1231)), &
         (s_cplpq_dum10, hspf_scratch_storage(1232)), (s_cplpq_sdcf1, hspf_scratch_storage(1331)), &
         (s_cplpq_dum11, hspf_scratch_storage(1341)), (s_cplpq_wsdfp, hspf_scratch_storage(1352)), &
         (s_cplpq_csdfp, hspf_scratch_storage(1353)), (s_cplpq_dum12, hspf_scratch_storage(1354)), &
         (s_cplpq_lifac, hspf_scratch_storage(1519)), (s_cplpq_dum13, hspf_scratch_storage(1523)), &
         (s_cplpq_pqif, hspf_scratch_storage(1605)), (s_cplpq_sliqsp, hspf_scratch_storage(1655)), &
         (s_cplpq_iliqc, hspf_scratch_storage(1665)), (s_cplpq_aliqc, hspf_scratch_storage(1675)), &
         (s_cplpq_sliqox, hspf_scratch_storage(1685)), (s_cplpq_sliqsx, hspf_scratch_storage(1695))&
         , &
         (s_cplpq_iliqcx, hspf_scratch_storage(1705)), (s_cplpq_aliqcx, hspf_scratch_storage(1715))&
         , &
         (s_cplpq_pqaffp, hspf_scratch_storage(1725)), (s_cplpq_pqacfp, hspf_scratch_storage(1735))&
         , &
         (s_cplpq_nqual, hspf_scratch_storage(1745)), (s_cplpq_nqsd, hspf_scratch_storage(1746)), &
         (s_cplpq_nqof, hspf_scratch_storage(1747)), (s_cplpq_nqif, hspf_scratch_storage(1748)), &
         (s_cplpq_nqgw, hspf_scratch_storage(1749)), (s_cplpq_pqadfg, hspf_scratch_storage(1750)), &
         (s_cplpq_qsdfg, hspf_scratch_storage(1770)), (s_cplpq_qsdfp, hspf_scratch_storage(1780)), &
         (s_cplpq_vpfwfg, hspf_scratch_storage(1790)), (s_cplpq_vpfsfg, hspf_scratch_storage(1800))&
         , &
         (s_cplpq_qsofg, hspf_scratch_storage(1810)), (s_cplpq_qsofp, hspf_scratch_storage(1820)), &
         (s_cplpq_vqofg, hspf_scratch_storage(1830)), (s_cplpq_qifwfg, hspf_scratch_storage(1840)), &
         (s_cplpq_qifwfp, hspf_scratch_storage(1850)), (s_cplpq_viqcfg, hspf_scratch_storage(1860))&
         , &
         (s_cplpq_qagwfg, hspf_scratch_storage(1870)), (s_cplpq_qagwfp, hspf_scratch_storage(1880))&
         , &
         (s_cplpq_vaqcfg, hspf_scratch_storage(1890)), (s_cplpq_qualid, hspf_scratch_storage(1900))&
         , &
         (s_cplpq_qtyid, hspf_scratch_storage(1930)), (s_cplpq_pqafxm, hspf_scratch_storage(1940)), &
         (s_cplpq_pqacnm, hspf_scratch_storage(2060)), (s_cplpq_potfwm, hspf_scratch_storage(2180))&
         , &
         (s_cplpq_potfsm, hspf_scratch_storage(2300)), (s_cplpq_acqopm, hspf_scratch_storage(2420))&
         , &
         (s_cplpq_remqom, hspf_scratch_storage(2540)), (s_cplpq_wsfac, hspf_scratch_storage(2660)), &
         (s_cplpq_ioqcm, hspf_scratch_storage(2670)), (s_cplpq_aoqcm, hspf_scratch_storage(2790)), &
         (s_cplpq_sqo, hspf_scratch_storage(2910)), (s_cplpq_potfw, hspf_scratch_storage(2920)), &
         (s_cplpq_potfs, hspf_scratch_storage(2930)), (s_cplpq_acqop, hspf_scratch_storage(2940)), &
         (s_cplpq_remqop, hspf_scratch_storage(2950)), (s_cplpq_ioqc, hspf_scratch_storage(2960)), &
         (s_cplpq_aoqc, hspf_scratch_storage(2970)), (s_cplpq_soqsp, hspf_scratch_storage(2980)), &
         (s_cplpq_ioqce, hspf_scratch_storage(2990)), (s_cplpq_aoqce, hspf_scratch_storage(3000)), &
         (s_cplpq_sqofp, hspf_scratch_storage(3010)), (s_cplpq_soqspx, hspf_scratch_storage(3020)), &
         (s_cplpq_ioqcfp, hspf_scratch_storage(3030)), (s_cplpq_aoqcfp, hspf_scratch_storage(3040))&
         , &
         (s_cplpq_pqcf1, hspf_scratch_storage(3050)), (s_cplpq_pqcf2, hspf_scratch_storage(3100)), &
         (s_cplpq_soqs, hspf_scratch_storage(3150)), (s_cplpq_pqcf3, hspf_scratch_storage(3160)), &
         (s_cplpq_soqoc, hspf_scratch_storage(3210)), (s_cplpq_soqual, hspf_scratch_storage(3220)), &
         (s_cplpq_soqc, hspf_scratch_storage(3230)), (s_cplpq_pqcf4, hspf_scratch_storage(3240)), &
         (s_cplpq_pqcf5, hspf_scratch_storage(3290)), (s_cplpq_poqual, hspf_scratch_storage(3340)), &
         (s_cplpq_poqc, hspf_scratch_storage(3350)), (s_cplpq_pqcf6, hspf_scratch_storage(3360)), &
         (s_cplpq_pqcf7, hspf_scratch_storage(3410)), (s_cplpq_pqadep, hspf_scratch_storage(3460)), &
         (s_cplpq_isqo, hspf_scratch_storage(3470)), (s_cplpq_wsqsfp, hspf_scratch_storage(3480)), &
         (s_cplpq_scqsfp, hspf_scratch_storage(3490)), (s_cplpq_soqsfp, hspf_scratch_storage(3500))&
         , &
         (s_cplpq_soqofp, hspf_scratch_storage(3510)), (s_cplpq_soqocx, hspf_scratch_storage(3520))&
         , &
         (s_cplpq_soqfp, hspf_scratch_storage(3530)), (s_cplpq_soqcfp, hspf_scratch_storage(3540)), &
         (s_cplpq_ioqfp, hspf_scratch_storage(3550)), (s_cplpq_aoqfp, hspf_scratch_storage(3560)), &
         (s_cplpq_poqfp, hspf_scratch_storage(3570)), (s_cplpq_poqcfp, hspf_scratch_storage(3580)), &
         (s_cplpq_pqaddx, hspf_scratch_storage(3590)), (s_cplpq_pqadwx, hspf_scratch_storage(3600))&
         , &
         (s_cplpq_pqadpx, hspf_scratch_storage(3610)), (s_cplpq_isqofp, hspf_scratch_storage(3620))&
         , &
         (s_cplpq_dumper, hspf_scratch_storage(3630))
   EQUIVALENCE(s_cplpq_asvec, s_cplpq_airtfg), (s_cplpq_unit, s_cplpq_uunits), (s_cplpq_timfg, &
         s_cplpq_hrfg), (s_cplpq_datim, s_cplpq_yr), (s_cplpq_prec, s_cplpq_snif), (s_cplpq_surli, &
         s_cplpq_pwif(1, 1)), (s_cplpq_ifwli, s_cplpq_pwif(3, 1)), (s_cplpq_agwli, s_cplpq_pwif(5, &
         1)), (s_cplpq_suro, s_cplpq_pwcf1(2, 1)), (s_cplpq_ifwo, s_cplpq_pwcf1(3, 1)), (&
         s_cplpq_agwo, &
         s_cplpq_pwcf1(4, 1)), (s_cplpq_pero, s_cplpq_pwcf1(5, 1)), (s_cplpq_slsed, &
         s_cplpq_sdif), (s_cplpq_wssd, s_cplpq_sdcf1(1, 1)), (s_cplpq_scrsd, s_cplpq_sdcf1(2, 1)), &
         (s_cplpq_sliqo, s_cplpq_pqif(1, 1)), (s_cplpq_washqs, s_cplpq_pqcf1(1, 1)), (s_cplpq_scrqs&
         , &
         s_cplpq_pqcf2(1, 1)), (s_cplpq_soqo, s_cplpq_pqcf3(1, 1)), (s_cplpq_ioqual, &
         s_cplpq_pqcf4(1, 1)), (s_cplpq_aoqual, s_cplpq_pqcf5(1, 1)), (s_cplpq_pqaddr, &
         s_cplpq_pqcf6(1, 1)), (s_cplpq_pqadwt, s_cplpq_pqcf7(1, 1))

   ! CPLPS.INC
   INTEGER :: s_cplps_airtfg, s_cplps_snowfg, s_cplps_pwatfg, s_cplps_sedfg, s_cplps_pstfg, &
         s_cplps_pwgfg, s_cplps_pqalfg, s_cplps_mstlfg, s_cplps_pestfg, s_cplps_nitrfg, &
         s_cplps_phosfg, s_cplps_tracfg, s_cplps_agfg, s_cplps_pflag(12), s_cplps_bflag(12), &
         s_cplps_pivl, s_cplps_bivl, s_cplps_pyrend, s_cplps_byrend, s_cplps_perpfg, &
         s_cplps_perbfg, s_cplps_uunits, s_cplps_iunits, s_cplps_ounits, s_cplps_punit(2), &
         s_cplps_bunit(2), s_cplps_messu, s_cplps_msgfl, s_cplps_lsno, s_cplps_lsid(5), &
         s_cplps_nday(12), s_cplps_ndays, s_cplps_dumw(2), s_cplps_hrfg, s_cplps_dayfg, &
         s_cplps_stfg, s_cplps_edayfg, s_cplps_emonfg, s_cplps_epyrfg, s_cplps_ebyrfg, s_cplps_yr, &
         s_cplps_mon, s_cplps_day, s_cplps_hr, s_cplps_min, s_cplps_ivl, s_cplps_ivl1, &
         s_cplps_pivlno, s_cplps_bivlno, s_cplps_nxtmon, s_cplps_spafp, s_cplps_spaknd, &
         s_cplps_spivl, s_cplps_spopno, s_cplps_spout, s_cplps_spnund, s_cplps_dumgen(13), &
         s_cplps_wyfp, s_cplps_slifp, s_cplps_ilifp, s_cplps_alifp, s_cplps_csnofg, s_cplps_sofp, &
         s_cplps_iofp, s_cplps_aofp, s_cplps_sltfp, s_cplps_ultfp, s_cplps_lgtfp, s_cplps_slitfp, &
         s_cplps_ilitfp, s_cplps_alitfp, s_cplps_sldofp, s_cplps_ildofp, s_cplps_aldofp, &
         s_cplps_slcofp, s_cplps_ilcofp, s_cplps_alcofp, s_cplps_idvfg, s_cplps_icvfg, &
         s_cplps_gdvfg, s_cplps_gcvfg, s_cplps_sotfp, s_cplps_iotfp, s_cplps_aotfp, &
         s_cplps_sodofp, s_cplps_socdfp, s_cplps_iodofp, s_cplps_iocdfp, s_cplps_aodofp, &
         s_cplps_aocdfp, s_cplps_sohtfp, s_cplps_iohtfp, s_cplps_aohtfp, s_cplps_pohtfp, &
         s_cplps_sodomx, s_cplps_socdmx, s_cplps_iodomx, s_cplps_iocdmx, s_cplps_aodomx, &
         s_cplps_aocdmx, s_cplps_podomx, s_cplps_pocdmx
   REAL :: s_cplps_delt, s_cplps_delt60, s_cplps_delt5, s_cplps_sncf1(5, 5), &
         s_cplps_pwif(5, 5), &
         s_cplps_pwcf1(6, 5), s_cplps_sltmp, s_cplps_ultmp, s_cplps_lgtmp, s_cplps_slitmp, &
         s_cplps_ilitmp, s_cplps_alitmp, s_cplps_slidox, s_cplps_ilidox, s_cplps_alidox, &
         s_cplps_slico2, s_cplps_ilico2, s_cplps_alico2, s_cplps_elevgc, s_cplps_idoxpm(12), &
         s_cplps_ico2pm(12), s_cplps_adoxpm(12), s_cplps_aco2pm(12), s_cplps_lifac(4), &
         s_cplps_sotmp, s_cplps_iotmp, s_cplps_aotmp, s_cplps_sodox, s_cplps_soco2, s_cplps_iodox, &
         s_cplps_ioco2, s_cplps_aodox, s_cplps_aoco2, s_cplps_idoxp, s_cplps_ico2p, s_cplps_adoxp, &
         s_cplps_aco2p, s_cplps_pgcf1(3, 5), s_cplps_poht, s_cplps_pgcf2(6, 5), s_cplps_podoxm, &
         s_cplps_poco2m
   INTEGER :: s_cplps_dum1(165), s_cplps_dum2(14), s_cplps_dum3(2), s_cplps_dum4, &
         s_cplps_dum5, s_cplps_dum6, s_cplps_dum7(17), s_cplps_dum8(623), s_cplps_dum9(162), &
         s_cplps_dum10(247), s_cplps_dum11(8), s_cplps_dumper(16396)
   INTEGER :: s_cplps_asvec(12), s_cplps_unit(7), s_cplps_timfg(6), s_cplps_datim(5), &
         s_cplps_pgpm1(4), s_cplps_pgst1x(3), s_cplps_pgst2x(6), s_cplps_pgcf1x(3), &
         s_cplps_pgcf2x(6)
   REAL :: s_cplps_wyield, s_cplps_surli, s_cplps_ifwli, s_cplps_agwli, s_cplps_suro, &
         s_cplps_ifwo, s_cplps_agwo, s_cplps_pgst1(3), s_cplps_pgst2(6), s_cplps_soht, &
         s_cplps_ioht, s_cplps_aoht, s_cplps_sodoxm, s_cplps_soco2m, s_cplps_iodoxm, &
         s_cplps_ioco2m, s_cplps_aodoxm, s_cplps_aoco2m

   PUBLIC :: &
         s_cplps_snowfg, s_cplps_pwatfg, s_cplps_sedfg, s_cplps_pstfg, s_cplps_pflag, s_cplps_bflag, &
         s_cplps_uunits, s_cplps_messu, s_cplps_msgfl, s_cplps_lsno, s_cplps_ndays, s_cplps_dayfg, s_cplps_mon, &
         s_cplps_day, s_cplps_ivl1, s_cplps_nxtmon, s_cplps_wyfp, s_cplps_slifp, s_cplps_ilifp, s_cplps_alifp, &
         s_cplps_csnofg, s_cplps_sofp, s_cplps_iofp, s_cplps_aofp, s_cplps_sltfp, s_cplps_ultfp, s_cplps_lgtfp, &
         s_cplps_slitfp, s_cplps_ilitfp, s_cplps_alitfp, s_cplps_sldofp, s_cplps_ildofp, s_cplps_aldofp, &
         s_cplps_slcofp, s_cplps_ilcofp, s_cplps_alcofp, s_cplps_idvfg, s_cplps_icvfg, s_cplps_gdvfg, &
         s_cplps_gcvfg, s_cplps_sotfp, s_cplps_iotfp, s_cplps_aotfp, s_cplps_sodofp, s_cplps_socdfp, &
         s_cplps_iodofp, s_cplps_iocdfp, s_cplps_aodofp, s_cplps_aocdfp, s_cplps_sohtfp, s_cplps_iohtfp, &
         s_cplps_aohtfp, s_cplps_pohtfp, s_cplps_sodomx, s_cplps_socdmx, s_cplps_iodomx, s_cplps_iocdmx, &
         s_cplps_aodomx, s_cplps_aocdmx, s_cplps_podomx, s_cplps_pocdmx, s_cplps_sltmp, s_cplps_ultmp, &
         s_cplps_lgtmp, s_cplps_slitmp, s_cplps_ilitmp, s_cplps_alitmp, s_cplps_slidox, s_cplps_ilidox, &
         s_cplps_alidox, s_cplps_slico2, s_cplps_ilico2, s_cplps_alico2, s_cplps_elevgc, s_cplps_idoxpm, &
         s_cplps_ico2pm, s_cplps_adoxpm, s_cplps_aco2pm, s_cplps_lifac, s_cplps_sotmp, s_cplps_iotmp, &
         s_cplps_aotmp, s_cplps_sodox, s_cplps_soco2, s_cplps_iodox, s_cplps_ioco2, s_cplps_aodox, s_cplps_aoco2, &
         s_cplps_idoxp, s_cplps_ico2p, s_cplps_adoxp, s_cplps_aco2p, s_cplps_pgcf1, s_cplps_poht, s_cplps_pgcf2, &
         s_cplps_podoxm, s_cplps_poco2m, s_cplps_datim, s_cplps_pgpm1, s_cplps_wyield, s_cplps_surli, &
         s_cplps_ifwli, s_cplps_agwli, s_cplps_suro, s_cplps_ifwo, s_cplps_agwo, s_cplps_pgst1, s_cplps_pgst2, &
         s_cplps_soht, s_cplps_ioht, s_cplps_aoht, s_cplps_sodoxm, s_cplps_soco2m, s_cplps_iodoxm, s_cplps_ioco2m, &
         s_cplps_aodoxm, s_cplps_aoco2m

   EQUIVALENCE &
         (s_cplps_airtfg, hspf_scratch_storage(1)), (s_cplps_snowfg, hspf_scratch_storage(2)), &
         (s_cplps_pwatfg, hspf_scratch_storage(3)), (s_cplps_sedfg, hspf_scratch_storage(4)), &
         (s_cplps_pstfg, hspf_scratch_storage(5)), (s_cplps_pwgfg, hspf_scratch_storage(6)), &
         (s_cplps_pqalfg, hspf_scratch_storage(7)), (s_cplps_mstlfg, hspf_scratch_storage(8)), &
         (s_cplps_pestfg, hspf_scratch_storage(9)), (s_cplps_nitrfg, hspf_scratch_storage(10)), &
         (s_cplps_phosfg, hspf_scratch_storage(11)), (s_cplps_tracfg, hspf_scratch_storage(12)), &
         (s_cplps_agfg, hspf_scratch_storage(13)), (s_cplps_pflag, hspf_scratch_storage(14)), &
         (s_cplps_bflag, hspf_scratch_storage(26)), (s_cplps_pivl, hspf_scratch_storage(38)), &
         (s_cplps_bivl, hspf_scratch_storage(39)), (s_cplps_pyrend, hspf_scratch_storage(40)), &
         (s_cplps_byrend, hspf_scratch_storage(41)), (s_cplps_perpfg, hspf_scratch_storage(42)), &
         (s_cplps_perbfg, hspf_scratch_storage(43)), (s_cplps_uunits, hspf_scratch_storage(44)), &
         (s_cplps_iunits, hspf_scratch_storage(45)), (s_cplps_ounits, hspf_scratch_storage(46)), &
         (s_cplps_punit, hspf_scratch_storage(47)), (s_cplps_bunit, hspf_scratch_storage(49)), &
         (s_cplps_messu, hspf_scratch_storage(51)), (s_cplps_msgfl, hspf_scratch_storage(52)), &
         (s_cplps_lsno, hspf_scratch_storage(53)), (s_cplps_lsid, hspf_scratch_storage(54)), &
         (s_cplps_delt, hspf_scratch_storage(59)), (s_cplps_delt60, hspf_scratch_storage(60)), &
         (s_cplps_delt5, hspf_scratch_storage(61)), (s_cplps_nday, hspf_scratch_storage(62)), &
         (s_cplps_ndays, hspf_scratch_storage(74)), (s_cplps_dumw, hspf_scratch_storage(75)), &
         (s_cplps_hrfg, hspf_scratch_storage(77)), (s_cplps_dayfg, hspf_scratch_storage(78)), &
         (s_cplps_stfg, hspf_scratch_storage(79)), (s_cplps_edayfg, hspf_scratch_storage(80)), &
         (s_cplps_emonfg, hspf_scratch_storage(81)), (s_cplps_epyrfg, hspf_scratch_storage(82)), &
         (s_cplps_ebyrfg, hspf_scratch_storage(83)), (s_cplps_yr, hspf_scratch_storage(84)), &
         (s_cplps_mon, hspf_scratch_storage(85)), (s_cplps_day, hspf_scratch_storage(86)), &
         (s_cplps_hr, hspf_scratch_storage(87)), (s_cplps_min, hspf_scratch_storage(88)), &
         (s_cplps_ivl, hspf_scratch_storage(89)), (s_cplps_ivl1, hspf_scratch_storage(90)), &
         (s_cplps_pivlno, hspf_scratch_storage(91)), (s_cplps_bivlno, hspf_scratch_storage(92)), &
         (s_cplps_nxtmon, hspf_scratch_storage(93)), (s_cplps_spafp, hspf_scratch_storage(94)), &
         (s_cplps_spaknd, hspf_scratch_storage(95)), (s_cplps_spivl, hspf_scratch_storage(96)), &
         (s_cplps_spopno, hspf_scratch_storage(97)), (s_cplps_spout, hspf_scratch_storage(98)), &
         (s_cplps_spnund, hspf_scratch_storage(99)), (s_cplps_dumgen, hspf_scratch_storage(100)), &
         (s_cplps_dum1, hspf_scratch_storage(113)), (s_cplps_sncf1, hspf_scratch_storage(278)), &
         (s_cplps_dum2, hspf_scratch_storage(303)), (s_cplps_wyfp, hspf_scratch_storage(317)), &
         (s_cplps_dum3, hspf_scratch_storage(318)), (s_cplps_pwif, hspf_scratch_storage(320)), &
         (s_cplps_dum4, hspf_scratch_storage(345)), (s_cplps_slifp, hspf_scratch_storage(346)), &
         (s_cplps_dum5, hspf_scratch_storage(347)), (s_cplps_ilifp, hspf_scratch_storage(348)), &
         (s_cplps_dum6, hspf_scratch_storage(349)), (s_cplps_alifp, hspf_scratch_storage(350)), &
         (s_cplps_dum7, hspf_scratch_storage(351)), (s_cplps_csnofg, hspf_scratch_storage(368)), &
         (s_cplps_dum8, hspf_scratch_storage(369)), (s_cplps_pwcf1, hspf_scratch_storage(992)), &
         (s_cplps_dum9, hspf_scratch_storage(1022)), (s_cplps_sofp, hspf_scratch_storage(1184)), &
         (s_cplps_iofp, hspf_scratch_storage(1185)), (s_cplps_aofp, hspf_scratch_storage(1186)), &
         (s_cplps_dum10, hspf_scratch_storage(1187)), (s_cplps_sltmp, hspf_scratch_storage(1434)), &
         (s_cplps_ultmp, hspf_scratch_storage(1435)), (s_cplps_lgtmp, hspf_scratch_storage(1436)), &
         (s_cplps_dum11, hspf_scratch_storage(1437)), (s_cplps_sltfp, hspf_scratch_storage(1445)), &
         (s_cplps_ultfp, hspf_scratch_storage(1446)), (s_cplps_lgtfp, hspf_scratch_storage(1447)), &
         (s_cplps_slitmp, hspf_scratch_storage(1448)), (s_cplps_ilitmp, hspf_scratch_storage(1449))&
         , &
         (s_cplps_alitmp, hspf_scratch_storage(1450)), (s_cplps_slidox, hspf_scratch_storage(1451))&
         , &
         (s_cplps_ilidox, hspf_scratch_storage(1452)), (s_cplps_alidox, hspf_scratch_storage(1453))&
         , &
         (s_cplps_slico2, hspf_scratch_storage(1454)), (s_cplps_ilico2, hspf_scratch_storage(1455))&
         , &
         (s_cplps_alico2, hspf_scratch_storage(1456)), (s_cplps_slitfp, hspf_scratch_storage(1457))&
         , &
         (s_cplps_ilitfp, hspf_scratch_storage(1458)), (s_cplps_alitfp, hspf_scratch_storage(1459))&
         , &
         (s_cplps_sldofp, hspf_scratch_storage(1460)), (s_cplps_ildofp, hspf_scratch_storage(1461))&
         , &
         (s_cplps_aldofp, hspf_scratch_storage(1462)), (s_cplps_slcofp, hspf_scratch_storage(1463))&
         , &
         (s_cplps_ilcofp, hspf_scratch_storage(1464)), (s_cplps_alcofp, hspf_scratch_storage(1465))&
         , &
         (s_cplps_idvfg, hspf_scratch_storage(1466)), (s_cplps_icvfg, hspf_scratch_storage(1467)), &
         (s_cplps_gdvfg, hspf_scratch_storage(1468)), (s_cplps_gcvfg, hspf_scratch_storage(1469)), &
         (s_cplps_elevgc, hspf_scratch_storage(1470)), (s_cplps_idoxpm, hspf_scratch_storage(1471))&
         , &
         (s_cplps_ico2pm, hspf_scratch_storage(1483)), (s_cplps_adoxpm, hspf_scratch_storage(1495))&
         , &
         (s_cplps_aco2pm, hspf_scratch_storage(1507)), (s_cplps_lifac, hspf_scratch_storage(1519)), &
         (s_cplps_sotmp, hspf_scratch_storage(1523)), (s_cplps_iotmp, hspf_scratch_storage(1524)), &
         (s_cplps_aotmp, hspf_scratch_storage(1525)), (s_cplps_sodox, hspf_scratch_storage(1526)), &
         (s_cplps_soco2, hspf_scratch_storage(1527)), (s_cplps_iodox, hspf_scratch_storage(1528)), &
         (s_cplps_ioco2, hspf_scratch_storage(1529)), (s_cplps_aodox, hspf_scratch_storage(1530)), &
         (s_cplps_aoco2, hspf_scratch_storage(1531)), (s_cplps_idoxp, hspf_scratch_storage(1532)), &
         (s_cplps_ico2p, hspf_scratch_storage(1533)), (s_cplps_adoxp, hspf_scratch_storage(1534)), &
         (s_cplps_aco2p, hspf_scratch_storage(1535)), (s_cplps_sotfp, hspf_scratch_storage(1536)), &
         (s_cplps_iotfp, hspf_scratch_storage(1537)), (s_cplps_aotfp, hspf_scratch_storage(1538)), &
         (s_cplps_sodofp, hspf_scratch_storage(1539)), (s_cplps_socdfp, hspf_scratch_storage(1540))&
         , &
         (s_cplps_iodofp, hspf_scratch_storage(1541)), (s_cplps_iocdfp, hspf_scratch_storage(1542))&
         , &
         (s_cplps_aodofp, hspf_scratch_storage(1543)), (s_cplps_aocdfp, hspf_scratch_storage(1544))&
         , &
         (s_cplps_pgcf1, hspf_scratch_storage(1545)), (s_cplps_poht, hspf_scratch_storage(1560)), &
         (s_cplps_pgcf2, hspf_scratch_storage(1561)), (s_cplps_podoxm, hspf_scratch_storage(1591)), &
         (s_cplps_poco2m, hspf_scratch_storage(1592)), (s_cplps_sohtfp, hspf_scratch_storage(1593))&
         , &
         (s_cplps_iohtfp, hspf_scratch_storage(1594)), (s_cplps_aohtfp, hspf_scratch_storage(1595))&
         , &
         (s_cplps_pohtfp, hspf_scratch_storage(1596)), (s_cplps_sodomx, hspf_scratch_storage(1597))&
         , &
         (s_cplps_socdmx, hspf_scratch_storage(1598)), (s_cplps_iodomx, hspf_scratch_storage(1599))&
         , &
         (s_cplps_iocdmx, hspf_scratch_storage(1600)), (s_cplps_aodomx, hspf_scratch_storage(1601))&
         , &
         (s_cplps_aocdmx, hspf_scratch_storage(1602)), (s_cplps_podomx, hspf_scratch_storage(1603))&
         , &
         (s_cplps_pocdmx, hspf_scratch_storage(1604)), (s_cplps_dumper, hspf_scratch_storage(1605))
   EQUIVALENCE(s_cplps_asvec, s_cplps_airtfg), (s_cplps_unit, s_cplps_uunits), (s_cplps_timfg, &
         s_cplps_hrfg), (s_cplps_datim, s_cplps_yr), (s_cplps_wyield, s_cplps_sncf1(4, 1)), (&
         s_cplps_surli, &
         s_cplps_pwif(1, 1)), (s_cplps_ifwli, s_cplps_pwif(3, 1)), (s_cplps_agwli, &
         s_cplps_pwif(5, 1)), (s_cplps_suro, s_cplps_pwcf1(2, 1)), (s_cplps_ifwo, s_cplps_pwcf1(3, &
         1)), (s_cplps_agwo, s_cplps_pwcf1(4, 1)), (s_cplps_pgpm1, s_cplps_idvfg), (s_cplps_pgst1, &
         s_cplps_sotmp), (s_cplps_pgst2, s_cplps_sodox), (s_cplps_pgst1x, s_cplps_sotfp), (&
         s_cplps_pgst2x, &
         s_cplps_sodofp), (s_cplps_soht, s_cplps_pgcf1(1, 1)), (s_cplps_ioht, &
         s_cplps_pgcf1(2, 1)), (s_cplps_aoht, s_cplps_pgcf1(3, 1)), (s_cplps_sodoxm, s_cplps_pgcf2(&
         1, 1)), (&
         s_cplps_soco2m, s_cplps_pgcf2(2, 1)), (s_cplps_iodoxm, s_cplps_pgcf2(3, 1)), (&
         s_cplps_ioco2m, &
         s_cplps_pgcf2(4, 1)), (s_cplps_aodoxm, s_cplps_pgcf2(5, 1))
   EQUIVALENCE(s_cplps_aoco2m, s_cplps_pgcf2(6, 1)), (s_cplps_pgcf1x, s_cplps_sohtfp), (&
         s_cplps_pgcf2x, &
         s_cplps_sodomx)

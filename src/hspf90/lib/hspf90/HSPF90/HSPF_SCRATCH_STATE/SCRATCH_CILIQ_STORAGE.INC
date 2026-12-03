   ! CILIQ.INC
   INTEGER :: s_ciliq_mxqual, s_ciliq_mxqal2
   PARAMETER(s_ciliq_mxqual=10)
   PARAMETER(s_ciliq_mxqal2=20)
   INTEGER :: s_ciliq_airtfg, s_ciliq_snowfg, s_ciliq_iwatfg, s_ciliq_sldfg, s_ciliq_iwgfg, &
         s_ciliq_iqalfg, s_ciliq_dumz(7), s_ciliq_pflag(6), s_ciliq_bflag(6), s_ciliq_dumy(12), &
         s_ciliq_pivl, s_ciliq_bivl, s_ciliq_pyrend, s_ciliq_byrend, s_ciliq_imppfg, &
         s_ciliq_impbfg, s_ciliq_uunits, s_ciliq_iunits, s_ciliq_ounits, s_ciliq_punit(2), &
         s_ciliq_bunit(2), s_ciliq_messu, s_ciliq_msgfl, s_ciliq_lsno, s_ciliq_lsid(5), &
         s_ciliq_dumx(1), s_ciliq_nday(12), s_ciliq_ndays, s_ciliq_dumw(2), s_ciliq_hrfg, &
         s_ciliq_dayfg, s_ciliq_stfg, s_ciliq_edayfg, s_ciliq_emonfg, s_ciliq_epyrfg, &
         s_ciliq_ebyrfg, s_ciliq_yr, s_ciliq_mon, s_ciliq_day, s_ciliq_hr, s_ciliq_min, &
         s_ciliq_ivl, s_ciliq_ivl1, s_ciliq_pivlno, s_ciliq_bivlno, s_ciliq_nxtmon, &
         s_ciliq_spafp, s_ciliq_spaknd, s_ciliq_spivl, s_ciliq_spopno, s_ciliq_spout, &
         s_ciliq_spnund, s_ciliq_dumgen(13), s_ciliq_precfp, s_ciliq_slifp, s_ciliq_sofp, &
         s_ciliq_slsdfp, s_ciliq_sosdfp, s_ciliq_sliqox(s_ciliq_mxqual), &
         s_ciliq_sliqsx(s_ciliq_mxqual), s_ciliq_iqaffp(s_ciliq_mxqual), &
         s_ciliq_iqacfp(s_ciliq_mxqual), s_ciliq_nqual, s_ciliq_nqsd, s_ciliq_nqof, &
         s_ciliq_iqadfg(s_ciliq_mxqal2), s_ciliq_qsdfg(s_ciliq_mxqual), &
         s_ciliq_qsdfp(s_ciliq_mxqual), s_ciliq_vpfwfg(s_ciliq_mxqual), &
         s_ciliq_qsofg(s_ciliq_mxqual), s_ciliq_qsofp(s_ciliq_mxqual), &
         s_ciliq_vqofg(s_ciliq_mxqual), s_ciliq_qualid(3, s_ciliq_mxqual), s_ciliq_qtyid(1, &
         s_ciliq_mxqual), s_ciliq_sqofp(s_ciliq_mxqual), s_ciliq_soqspx(s_ciliq_mxqual), &
         s_ciliq_soqsfp(s_ciliq_mxqual), s_ciliq_soqofp(s_ciliq_mxqual), s_ciliq_soqocx(&
         s_ciliq_mxqual), s_ciliq_soqfp(s_ciliq_mxqual), s_ciliq_soqcfp(s_ciliq_mxqual), &
         s_ciliq_iqaddx(s_ciliq_mxqual), s_ciliq_iqadwx(s_ciliq_mxqual), s_ciliq_iqadpx(&
         s_ciliq_mxqual)
   REAL :: s_ciliq_delt, s_ciliq_delt60, s_ciliq_snif(5), s_ciliq_iwif(5), s_ciliq_iwcf1(4, 5), &
         s_ciliq_sldif(5), s_ciliq_sdcf1(5), s_ciliq_lifac(2), s_ciliq_iqif(s_ciliq_mxqual, 5), &
         s_ciliq_sliqsp(s_ciliq_mxqual), s_ciliq_iqafxm(12, s_ciliq_mxqual), s_ciliq_iqacnm(12, &
         s_ciliq_mxqual), s_ciliq_potfwm(12, s_ciliq_mxqual), s_ciliq_acqopm(12, s_ciliq_mxqual), &
         s_ciliq_remqom(12, s_ciliq_mxqual), s_ciliq_wsfac(s_ciliq_mxqual), s_ciliq_sqo(&
         s_ciliq_mxqual), s_ciliq_potfw(s_ciliq_mxqual), s_ciliq_acqop(s_ciliq_mxqual), &
         s_ciliq_remqop(s_ciliq_mxqual), s_ciliq_soqsp(s_ciliq_mxqual), s_ciliq_iqcf1(&
         s_ciliq_mxqual, 5), s_ciliq_iqcf2(s_ciliq_mxqual, 5), s_ciliq_soqoc(s_ciliq_mxqual), &
         s_ciliq_soqual(s_ciliq_mxqual), s_ciliq_soqc(s_ciliq_mxqual), &
         s_ciliq_iqcf3(s_ciliq_mxqual, 5), s_ciliq_iqcf4(s_ciliq_mxqual, 5), &
         s_ciliq_iqadep(s_ciliq_mxqual)
   INTEGER :: s_ciliq_dum1(3), s_ciliq_dum2(28), s_ciliq_dum3(170), s_ciliq_dum4, s_ciliq_dum5(53), &
         s_ciliq_dum6(13), s_ciliq_dum7(3), s_ciliq_dum8(34), s_ciliq_dum9(32), s_ciliq_dum10(27), &
         s_ciliq_dumimp(16254)
   INTEGER :: s_ciliq_asvec(6), s_ciliq_unit(7), s_ciliq_timfg(6), s_ciliq_datim(5)
   REAL :: s_ciliq_prec, s_ciliq_surli, s_ciliq_suro, s_ciliq_slsld, s_ciliq_sosld, s_ciliq_sliqo(&
         s_ciliq_mxqual), s_ciliq_soqs(s_ciliq_mxqual), s_ciliq_soqo(s_ciliq_mxqual), &
         s_ciliq_iqaddr(s_ciliq_mxqual), s_ciliq_iqadwt(s_ciliq_mxqual)

   PUBLIC :: &
         s_ciliq_mxqual, s_ciliq_mxqal2, s_ciliq_iwatfg, s_ciliq_sldfg, s_ciliq_iwgfg, s_ciliq_pflag, &
         s_ciliq_bflag, s_ciliq_uunits, s_ciliq_messu, s_ciliq_msgfl, s_ciliq_lsno, s_ciliq_ndays, s_ciliq_dayfg, &
         s_ciliq_mon, s_ciliq_day, s_ciliq_ivl1, s_ciliq_nxtmon, s_ciliq_precfp, s_ciliq_sofp, s_ciliq_slsdfp, &
         s_ciliq_sosdfp, s_ciliq_sliqox, s_ciliq_sliqsx, s_ciliq_iqaffp, s_ciliq_iqacfp, s_ciliq_nqual, &
         s_ciliq_nqsd, s_ciliq_nqof, s_ciliq_iqadfg, s_ciliq_qsdfg, s_ciliq_qsdfp, s_ciliq_vpfwfg, s_ciliq_qsofg, &
         s_ciliq_qsofp, s_ciliq_vqofg, s_ciliq_qualid, s_ciliq_qtyid, s_ciliq_sqofp, s_ciliq_soqspx, &
         s_ciliq_soqsfp, s_ciliq_soqofp, s_ciliq_soqocx, s_ciliq_soqfp, s_ciliq_soqcfp, s_ciliq_iqaddx, &
         s_ciliq_iqadwx, s_ciliq_iqadpx, s_ciliq_delt60, s_ciliq_lifac, s_ciliq_iqif, s_ciliq_sliqsp, &
         s_ciliq_iqafxm, s_ciliq_iqacnm, s_ciliq_potfwm, s_ciliq_acqopm, s_ciliq_remqom, s_ciliq_wsfac, &
         s_ciliq_sqo, s_ciliq_potfw, s_ciliq_acqop, s_ciliq_remqop, s_ciliq_soqsp, s_ciliq_iqcf1, s_ciliq_iqcf2, &
         s_ciliq_soqoc, s_ciliq_soqual, s_ciliq_soqc, s_ciliq_iqcf3, s_ciliq_iqcf4, s_ciliq_iqadep, s_ciliq_datim, &
         s_ciliq_prec, s_ciliq_suro, s_ciliq_slsld, s_ciliq_sosld, s_ciliq_sliqo, s_ciliq_soqs, s_ciliq_soqo, &
         s_ciliq_iqaddr, s_ciliq_iqadwt

   EQUIVALENCE &
         (s_ciliq_airtfg, hspf_scratch_storage(1)), (s_ciliq_snowfg, hspf_scratch_storage(2)), &
         (s_ciliq_iwatfg, hspf_scratch_storage(3)), (s_ciliq_sldfg, hspf_scratch_storage(4)), &
         (s_ciliq_iwgfg, hspf_scratch_storage(5)), (s_ciliq_iqalfg, hspf_scratch_storage(6)), &
         (s_ciliq_dumz, hspf_scratch_storage(7)), (s_ciliq_pflag, hspf_scratch_storage(14)), &
         (s_ciliq_bflag, hspf_scratch_storage(20)), (s_ciliq_dumy, hspf_scratch_storage(26)), &
         (s_ciliq_pivl, hspf_scratch_storage(38)), (s_ciliq_bivl, hspf_scratch_storage(39)), &
         (s_ciliq_pyrend, hspf_scratch_storage(40)), (s_ciliq_byrend, hspf_scratch_storage(41)), &
         (s_ciliq_imppfg, hspf_scratch_storage(42)), (s_ciliq_impbfg, hspf_scratch_storage(43)), &
         (s_ciliq_uunits, hspf_scratch_storage(44)), (s_ciliq_iunits, hspf_scratch_storage(45)), &
         (s_ciliq_ounits, hspf_scratch_storage(46)), (s_ciliq_punit, hspf_scratch_storage(47)), &
         (s_ciliq_bunit, hspf_scratch_storage(49)), (s_ciliq_messu, hspf_scratch_storage(51)), &
         (s_ciliq_msgfl, hspf_scratch_storage(52)), (s_ciliq_lsno, hspf_scratch_storage(53)), &
         (s_ciliq_lsid, hspf_scratch_storage(54)), (s_ciliq_delt, hspf_scratch_storage(59)), &
         (s_ciliq_delt60, hspf_scratch_storage(60)), (s_ciliq_dumx, hspf_scratch_storage(61)), &
         (s_ciliq_nday, hspf_scratch_storage(62)), (s_ciliq_ndays, hspf_scratch_storage(74)), &
         (s_ciliq_dumw, hspf_scratch_storage(75)), (s_ciliq_hrfg, hspf_scratch_storage(77)), &
         (s_ciliq_dayfg, hspf_scratch_storage(78)), (s_ciliq_stfg, hspf_scratch_storage(79)), &
         (s_ciliq_edayfg, hspf_scratch_storage(80)), (s_ciliq_emonfg, hspf_scratch_storage(81)), &
         (s_ciliq_epyrfg, hspf_scratch_storage(82)), (s_ciliq_ebyrfg, hspf_scratch_storage(83)), &
         (s_ciliq_yr, hspf_scratch_storage(84)), (s_ciliq_mon, hspf_scratch_storage(85)), &
         (s_ciliq_day, hspf_scratch_storage(86)), (s_ciliq_hr, hspf_scratch_storage(87)), &
         (s_ciliq_min, hspf_scratch_storage(88)), (s_ciliq_ivl, hspf_scratch_storage(89)), &
         (s_ciliq_ivl1, hspf_scratch_storage(90)), (s_ciliq_pivlno, hspf_scratch_storage(91)), &
         (s_ciliq_bivlno, hspf_scratch_storage(92)), (s_ciliq_nxtmon, hspf_scratch_storage(93)), &
         (s_ciliq_spafp, hspf_scratch_storage(94)), (s_ciliq_spaknd, hspf_scratch_storage(95)), &
         (s_ciliq_spivl, hspf_scratch_storage(96)), (s_ciliq_spopno, hspf_scratch_storage(97)), &
         (s_ciliq_spout, hspf_scratch_storage(98)), (s_ciliq_spnund, hspf_scratch_storage(99)), &
         (s_ciliq_dumgen, hspf_scratch_storage(100)), (s_ciliq_dum1, hspf_scratch_storage(113)), &
         (s_ciliq_precfp, hspf_scratch_storage(116)), (s_ciliq_dum2, hspf_scratch_storage(117)), &
         (s_ciliq_snif, hspf_scratch_storage(145)), (s_ciliq_dum3, hspf_scratch_storage(150)), &
         (s_ciliq_iwif, hspf_scratch_storage(320)), (s_ciliq_dum4, hspf_scratch_storage(325)), &
         (s_ciliq_slifp, hspf_scratch_storage(326)), (s_ciliq_dum5, hspf_scratch_storage(327)), &
         (s_ciliq_iwcf1, hspf_scratch_storage(380)), (s_ciliq_dum6, hspf_scratch_storage(400)), &
         (s_ciliq_sofp, hspf_scratch_storage(413)), (s_ciliq_dum7, hspf_scratch_storage(414)), &
         (s_ciliq_sldif, hspf_scratch_storage(417)), (s_ciliq_slsdfp, hspf_scratch_storage(422)), &
         (s_ciliq_dum8, hspf_scratch_storage(423)), (s_ciliq_sdcf1, hspf_scratch_storage(457)), &
         (s_ciliq_sosdfp, hspf_scratch_storage(462)), (s_ciliq_dum9, hspf_scratch_storage(463)), &
         (s_ciliq_lifac, hspf_scratch_storage(495)), (s_ciliq_dum10, hspf_scratch_storage(497)), &
         (s_ciliq_iqif, hspf_scratch_storage(524)), (s_ciliq_sliqsp, hspf_scratch_storage(574)), &
         (s_ciliq_sliqox, hspf_scratch_storage(584)), (s_ciliq_sliqsx, hspf_scratch_storage(594)), &
         (s_ciliq_iqaffp, hspf_scratch_storage(604)), (s_ciliq_iqacfp, hspf_scratch_storage(614)), &
         (s_ciliq_nqual, hspf_scratch_storage(624)), (s_ciliq_nqsd, hspf_scratch_storage(625)), &
         (s_ciliq_nqof, hspf_scratch_storage(626)), (s_ciliq_iqadfg, hspf_scratch_storage(627)), &
         (s_ciliq_qsdfg, hspf_scratch_storage(647)), (s_ciliq_qsdfp, hspf_scratch_storage(657)), &
         (s_ciliq_vpfwfg, hspf_scratch_storage(667)), (s_ciliq_qsofg, hspf_scratch_storage(677)), &
         (s_ciliq_qsofp, hspf_scratch_storage(687)), (s_ciliq_vqofg, hspf_scratch_storage(697)), &
         (s_ciliq_qualid, hspf_scratch_storage(707)), (s_ciliq_qtyid, hspf_scratch_storage(737)), &
         (s_ciliq_iqafxm, hspf_scratch_storage(747)), (s_ciliq_iqacnm, hspf_scratch_storage(867)), &
         (s_ciliq_potfwm, hspf_scratch_storage(987)), (s_ciliq_acqopm, hspf_scratch_storage(1107)), &
         (s_ciliq_remqom, hspf_scratch_storage(1227)), (s_ciliq_wsfac, hspf_scratch_storage(1347)), &
         (s_ciliq_sqo, hspf_scratch_storage(1357)), (s_ciliq_potfw, hspf_scratch_storage(1367)), &
         (s_ciliq_acqop, hspf_scratch_storage(1377)), (s_ciliq_remqop, hspf_scratch_storage(1387)), &
         (s_ciliq_soqsp, hspf_scratch_storage(1397)), (s_ciliq_sqofp, hspf_scratch_storage(1407)), &
         (s_ciliq_soqspx, hspf_scratch_storage(1417)), (s_ciliq_iqcf1, hspf_scratch_storage(1427)), &
         (s_ciliq_iqcf2, hspf_scratch_storage(1477)), (s_ciliq_soqoc, hspf_scratch_storage(1527)), &
         (s_ciliq_soqual, hspf_scratch_storage(1537)), (s_ciliq_soqc, hspf_scratch_storage(1547)), &
         (s_ciliq_iqcf3, hspf_scratch_storage(1557)), (s_ciliq_iqcf4, hspf_scratch_storage(1607)), &
         (s_ciliq_iqadep, hspf_scratch_storage(1657)), (s_ciliq_soqsfp, hspf_scratch_storage(1667))&
         , &
         (s_ciliq_soqofp, hspf_scratch_storage(1677)), (s_ciliq_soqocx, hspf_scratch_storage(1687))&
         , &
         (s_ciliq_soqfp, hspf_scratch_storage(1697)), (s_ciliq_soqcfp, hspf_scratch_storage(1707)), &
         (s_ciliq_iqaddx, hspf_scratch_storage(1717)), (s_ciliq_iqadwx, hspf_scratch_storage(1727))&
         , &
         (s_ciliq_iqadpx, hspf_scratch_storage(1737)), (s_ciliq_dumimp, hspf_scratch_storage(1747))
   EQUIVALENCE(s_ciliq_asvec, s_ciliq_airtfg), (s_ciliq_unit, s_ciliq_uunits), (s_ciliq_timfg, &
         s_ciliq_hrfg), (s_ciliq_datim, s_ciliq_yr), (s_ciliq_prec, s_ciliq_snif), (s_ciliq_surli, &
         s_ciliq_iwif(1)), (s_ciliq_suro, s_ciliq_iwcf1(2, 1)), (s_ciliq_slsld, s_ciliq_sldif(1)), &
         (s_ciliq_sosld, s_ciliq_sdcf1(1)), (s_ciliq_sliqo, s_ciliq_iqif(1, 1)), (s_ciliq_soqs, &
         s_ciliq_iqcf1(1, 1)), (s_ciliq_soqo, s_ciliq_iqcf2(1, 1)), (s_ciliq_iqaddr, s_ciliq_iqcf3(&
         1, 1)), (&
         s_ciliq_iqadwt, s_ciliq_iqcf4(1, 1))

   ! CPLTR.INC
   INTEGER :: s_cpltr_airtfg, s_cpltr_snowfg, s_cpltr_pwatfg, s_cpltr_sedfg, s_cpltr_pstfg, &
         s_cpltr_pwgfg, s_cpltr_pqalfg, s_cpltr_mstlfg, s_cpltr_pestfg, s_cpltr_nitrfg, &
         s_cpltr_phosfg, s_cpltr_tracfg, s_cpltr_agfg, s_cpltr_pflag(12), s_cpltr_bflag(12), &
         s_cpltr_pivl, s_cpltr_bivl, s_cpltr_pyrend, s_cpltr_byrend, s_cpltr_perpfg, &
         s_cpltr_perbfg, &
         s_cpltr_uunits, s_cpltr_iunits, s_cpltr_ounits, s_cpltr_punit(2), s_cpltr_bunit(2), &
         s_cpltr_messu, s_cpltr_msgfl, s_cpltr_lsno, s_cpltr_lsid(5), s_cpltr_nday(12), &
         s_cpltr_ndays, s_cpltr_dumw(2), s_cpltr_hrfg, s_cpltr_dayfg, s_cpltr_stfg, s_cpltr_edayfg, &
         s_cpltr_emonfg, s_cpltr_epyrfg, s_cpltr_ebyrfg, s_cpltr_yr, s_cpltr_mon, s_cpltr_day, &
         s_cpltr_hr, s_cpltr_min, s_cpltr_ivl, s_cpltr_ivl1, s_cpltr_pivlno, s_cpltr_bivlno, &
         s_cpltr_nxtmon, s_cpltr_spafp, s_cpltr_spaknd, s_cpltr_spivl, s_cpltr_spopno, &
         s_cpltr_spout, s_cpltr_spnund, s_cpltr_dumgen(13), s_cpltr_precfp, s_cpltr_mstfp(5), &
         s_cpltr_fracfp(8), s_cpltr_aggtfg, s_cpltr_litrsx(5), s_cpltr_traffp(2), &
         s_cpltr_tracfp(2), &
         s_cpltr_tradfg(4), s_cpltr_trwcnt(1), s_cpltr_strsfp, s_cpltr_utrsfp, s_cpltr_itrsfp, &
         s_cpltr_ltrsfp, s_cpltr_atrsfp, s_cpltr_trsufp, s_cpltr_tstrfp(5), s_cpltr_sstrfp(3), &
         s_cpltr_potrfp, s_cpltr_traddx(2), s_cpltr_tradwx(2), s_cpltr_tradpx(2)
   REAL :: s_cpltr_delt, s_cpltr_delt60, s_cpltr_delt5, s_cpltr_snif(5), s_cpltr_mst(5), &
         s_cpltr_frac(8), s_cpltr_trlif(5, 5), s_cpltr_tracid(5), s_cpltr_trafxm(12, 2), &
         s_cpltr_tracnm(12, 2), s_cpltr_strsu, s_cpltr_utrsu, s_cpltr_itrsu, s_cpltr_ltrsu, &
         s_cpltr_atrsu, s_cpltr_tottr(5), s_cpltr_trcfx1(5, 5), s_cpltr_trcfx2(3, 5), &
         s_cpltr_potrs, s_cpltr_trcfx3(2, 5), s_cpltr_trcfx4(2, 5), s_cpltr_tradep(2)
   INTEGER :: s_cpltr_dum1(3), s_cpltr_dum2(28), s_cpltr_dum3(3484), s_cpltr_dum4(505), &
         s_cpltr_dum5(3201), s_cpltr_dumper(10448)
   INTEGER :: s_cpltr_asvec(12), s_cpltr_unit(7), s_cpltr_timfg(6), s_cpltr_datim(5)
   REAL :: s_cpltr_prec, s_cpltr_litrs(5), s_cpltr_trst1(5), s_cpltr_trsu, &
         s_cpltr_tstrs(5), s_cpltr_sstrs(5), s_cpltr_traddr(2), s_cpltr_tradwt(2)

   PUBLIC :: &
         s_cpltr_mstlfg, s_cpltr_pestfg, s_cpltr_nitrfg, s_cpltr_phosfg, s_cpltr_pflag, s_cpltr_bflag, &
         s_cpltr_uunits, s_cpltr_messu, s_cpltr_msgfl, s_cpltr_lsno, s_cpltr_ndays, s_cpltr_mon, s_cpltr_day, &
         s_cpltr_ivl1, s_cpltr_nxtmon, s_cpltr_precfp, s_cpltr_mstfp, s_cpltr_fracfp, s_cpltr_litrsx, &
         s_cpltr_traffp, s_cpltr_tracfp, s_cpltr_tradfg, s_cpltr_trwcnt, s_cpltr_strsfp, s_cpltr_utrsfp, &
         s_cpltr_itrsfp, s_cpltr_ltrsfp, s_cpltr_atrsfp, s_cpltr_trsufp, s_cpltr_tstrfp, s_cpltr_sstrfp, &
         s_cpltr_potrfp, s_cpltr_traddx, s_cpltr_tradwx, s_cpltr_tradpx, s_cpltr_delt60, s_cpltr_mst, s_cpltr_frac, &
         s_cpltr_trlif, s_cpltr_tracid, s_cpltr_trafxm, s_cpltr_tracnm, s_cpltr_strsu, s_cpltr_utrsu, &
         s_cpltr_itrsu, s_cpltr_ltrsu, s_cpltr_atrsu, s_cpltr_tottr, s_cpltr_trcfx1, s_cpltr_trcfx2, s_cpltr_potrs, &
         s_cpltr_trcfx3, s_cpltr_trcfx4, s_cpltr_tradep, s_cpltr_datim, s_cpltr_prec, s_cpltr_litrs, s_cpltr_trst1, &
         s_cpltr_trsu, s_cpltr_tstrs, s_cpltr_sstrs, s_cpltr_traddr, s_cpltr_tradwt

   EQUIVALENCE &
         (s_cpltr_airtfg, hspf_scratch_storage(1)), (s_cpltr_snowfg, hspf_scratch_storage(2)), &
         (s_cpltr_pwatfg, hspf_scratch_storage(3)), (s_cpltr_sedfg, hspf_scratch_storage(4)), &
         (s_cpltr_pstfg, hspf_scratch_storage(5)), (s_cpltr_pwgfg, hspf_scratch_storage(6)), &
         (s_cpltr_pqalfg, hspf_scratch_storage(7)), (s_cpltr_mstlfg, hspf_scratch_storage(8)), &
         (s_cpltr_pestfg, hspf_scratch_storage(9)), (s_cpltr_nitrfg, hspf_scratch_storage(10)), &
         (s_cpltr_phosfg, hspf_scratch_storage(11)), (s_cpltr_tracfg, hspf_scratch_storage(12)), &
         (s_cpltr_agfg, hspf_scratch_storage(13)), (s_cpltr_pflag, hspf_scratch_storage(14)), &
         (s_cpltr_bflag, hspf_scratch_storage(26)), (s_cpltr_pivl, hspf_scratch_storage(38)), &
         (s_cpltr_bivl, hspf_scratch_storage(39)), (s_cpltr_pyrend, hspf_scratch_storage(40)), &
         (s_cpltr_byrend, hspf_scratch_storage(41)), (s_cpltr_perpfg, hspf_scratch_storage(42)), &
         (s_cpltr_perbfg, hspf_scratch_storage(43)), (s_cpltr_uunits, hspf_scratch_storage(44)), &
         (s_cpltr_iunits, hspf_scratch_storage(45)), (s_cpltr_ounits, hspf_scratch_storage(46)), &
         (s_cpltr_punit, hspf_scratch_storage(47)), (s_cpltr_bunit, hspf_scratch_storage(49)), &
         (s_cpltr_messu, hspf_scratch_storage(51)), (s_cpltr_msgfl, hspf_scratch_storage(52)), &
         (s_cpltr_lsno, hspf_scratch_storage(53)), (s_cpltr_lsid, hspf_scratch_storage(54)), &
         (s_cpltr_delt, hspf_scratch_storage(59)), (s_cpltr_delt60, hspf_scratch_storage(60)), &
         (s_cpltr_delt5, hspf_scratch_storage(61)), (s_cpltr_nday, hspf_scratch_storage(62)), &
         (s_cpltr_ndays, hspf_scratch_storage(74)), (s_cpltr_dumw, hspf_scratch_storage(75)), &
         (s_cpltr_hrfg, hspf_scratch_storage(77)), (s_cpltr_dayfg, hspf_scratch_storage(78)), &
         (s_cpltr_stfg, hspf_scratch_storage(79)), (s_cpltr_edayfg, hspf_scratch_storage(80)), &
         (s_cpltr_emonfg, hspf_scratch_storage(81)), (s_cpltr_epyrfg, hspf_scratch_storage(82)), &
         (s_cpltr_ebyrfg, hspf_scratch_storage(83)), (s_cpltr_yr, hspf_scratch_storage(84)), &
         (s_cpltr_mon, hspf_scratch_storage(85)), (s_cpltr_day, hspf_scratch_storage(86)), &
         (s_cpltr_hr, hspf_scratch_storage(87)), (s_cpltr_min, hspf_scratch_storage(88)), &
         (s_cpltr_ivl, hspf_scratch_storage(89)), (s_cpltr_ivl1, hspf_scratch_storage(90)), &
         (s_cpltr_pivlno, hspf_scratch_storage(91)), (s_cpltr_bivlno, hspf_scratch_storage(92)), &
         (s_cpltr_nxtmon, hspf_scratch_storage(93)), (s_cpltr_spafp, hspf_scratch_storage(94)), &
         (s_cpltr_spaknd, hspf_scratch_storage(95)), (s_cpltr_spivl, hspf_scratch_storage(96)), &
         (s_cpltr_spopno, hspf_scratch_storage(97)), (s_cpltr_spout, hspf_scratch_storage(98)), &
         (s_cpltr_spnund, hspf_scratch_storage(99)), (s_cpltr_dumgen, hspf_scratch_storage(100)), &
         (s_cpltr_dum1, hspf_scratch_storage(113)), (s_cpltr_precfp, hspf_scratch_storage(116)), &
         (s_cpltr_dum2, hspf_scratch_storage(117)), (s_cpltr_snif, hspf_scratch_storage(145)), &
         (s_cpltr_dum3, hspf_scratch_storage(150)), (s_cpltr_mst, hspf_scratch_storage(3634)), &
         (s_cpltr_frac, hspf_scratch_storage(3639)), (s_cpltr_mstfp, hspf_scratch_storage(3647)), &
         (s_cpltr_fracfp, hspf_scratch_storage(3652)), (s_cpltr_dum4, hspf_scratch_storage(3660)), &
         (s_cpltr_aggtfg, hspf_scratch_storage(4165)), (s_cpltr_dum5, hspf_scratch_storage(4166)), &
         (s_cpltr_trlif, hspf_scratch_storage(7367)), (s_cpltr_litrsx, hspf_scratch_storage(7392)), &
         (s_cpltr_traffp, hspf_scratch_storage(7397)), (s_cpltr_tracfp, hspf_scratch_storage(7399))&
         , &
         (s_cpltr_tradfg, hspf_scratch_storage(7401)), (s_cpltr_tracid, hspf_scratch_storage(7405))&
         , &
         (s_cpltr_trafxm, hspf_scratch_storage(7410)), (s_cpltr_tracnm, hspf_scratch_storage(7434))&
         , &
         (s_cpltr_trwcnt, hspf_scratch_storage(7458)), (s_cpltr_strsu, hspf_scratch_storage(7459)), &
         (s_cpltr_utrsu, hspf_scratch_storage(7460)), (s_cpltr_itrsu, hspf_scratch_storage(7461)), &
         (s_cpltr_ltrsu, hspf_scratch_storage(7462)), (s_cpltr_atrsu, hspf_scratch_storage(7463)), &
         (s_cpltr_tottr, hspf_scratch_storage(7464)), (s_cpltr_strsfp, hspf_scratch_storage(7469)), &
         (s_cpltr_utrsfp, hspf_scratch_storage(7470)), (s_cpltr_itrsfp, hspf_scratch_storage(7471))&
         , &
         (s_cpltr_ltrsfp, hspf_scratch_storage(7472)), (s_cpltr_atrsfp, hspf_scratch_storage(7473))&
         , &
         (s_cpltr_trsufp, hspf_scratch_storage(7474)), (s_cpltr_trcfx1, hspf_scratch_storage(7475))&
         , &
         (s_cpltr_trcfx2, hspf_scratch_storage(7500)), (s_cpltr_potrs, hspf_scratch_storage(7515)), &
         (s_cpltr_trcfx3, hspf_scratch_storage(7516)), (s_cpltr_trcfx4, hspf_scratch_storage(7526))&
         , &
         (s_cpltr_tradep, hspf_scratch_storage(7536)), (s_cpltr_tstrfp, hspf_scratch_storage(7538))&
         , &
         (s_cpltr_sstrfp, hspf_scratch_storage(7543)), (s_cpltr_potrfp, hspf_scratch_storage(7546))&
         , &
         (s_cpltr_traddx, hspf_scratch_storage(7547)), (s_cpltr_tradwx, hspf_scratch_storage(7549))&
         , &
         (s_cpltr_tradpx, hspf_scratch_storage(7551)), (s_cpltr_dumper, hspf_scratch_storage(7553))
   EQUIVALENCE(s_cpltr_asvec, s_cpltr_airtfg), (s_cpltr_unit, s_cpltr_uunits), (s_cpltr_timfg, &
         s_cpltr_hrfg), (s_cpltr_datim, s_cpltr_yr), (s_cpltr_prec, s_cpltr_snif), (s_cpltr_litrs, &
         s_cpltr_trlif(1, 1)), (s_cpltr_trst1, s_cpltr_strsu), (s_cpltr_trsu, s_cpltr_tottr(1)), (&
         s_cpltr_tstrs, s_cpltr_trcfx1(1, 1)), (s_cpltr_sstrs, s_cpltr_trcfx2(1, 1)), (&
         s_cpltr_traddr, &
         s_cpltr_trcfx3(1, 1)), (s_cpltr_tradwt, s_cpltr_trcfx4(1, 1))

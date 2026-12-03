   ! CPLNI.INC
   INTEGER :: s_cplni_airtfg, s_cplni_snowfg, s_cplni_pwatfg, s_cplni_sedfg, s_cplni_pstfg, &
         s_cplni_pwgfg, s_cplni_pqalfg, s_cplni_mstlfg, s_cplni_pestfg, s_cplni_nitrfg, &
         s_cplni_phosfg, s_cplni_tracfg, s_cplni_agfg, s_cplni_pflag(12), s_cplni_bflag(12), &
         s_cplni_pivl, s_cplni_bivl, s_cplni_pyrend, s_cplni_byrend, s_cplni_perpfg, &
         s_cplni_perbfg, s_cplni_uunits, s_cplni_iunits, s_cplni_ounits, s_cplni_punit(2), &
         s_cplni_bunit(2), s_cplni_messu, s_cplni_msgfl, s_cplni_lsno, s_cplni_lsid(5), &
         s_cplni_nday(12), s_cplni_ndays, s_cplni_dumw(2), s_cplni_hrfg, s_cplni_dayfg, &
         s_cplni_stfg, s_cplni_edayfg, s_cplni_emonfg, s_cplni_epyrfg, s_cplni_ebyrfg, &
         s_cplni_yr, s_cplni_mon, s_cplni_day, s_cplni_hr, s_cplni_min, s_cplni_ivl, &
         s_cplni_ivl1, s_cplni_pivlno, s_cplni_bivlno, s_cplni_nxtmon, s_cplni_spafp, &
         s_cplni_spaknd, s_cplni_spivl, s_cplni_spopno, s_cplni_spout, s_cplni_spnund, &
         s_cplni_dumgen(13), s_cplni_precfp, s_cplni_ncrp, s_cplni_crpdat(4, 3), &
         s_cplni_sosdfp, s_cplni_sltfp, s_cplni_ultfp, s_cplni_lgtfp, s_cplni_mstfp(5), &
         s_cplni_fracfp(8), s_cplni_aggtfg, s_cplni_pswcnt(6), s_cplni_nitifx(4), &
         s_cplni_liamsx(5), s_cplni_lino3x(5), s_cplni_lislnx(5), s_cplni_lisrnx(5), &
         s_cplni_lisdnx(3), s_cplni_niaffp(3, 2), s_cplni_niacfp(3, 2), s_cplni_vnutfg, &
         s_cplni_forafg, s_cplni_itmaxa, s_cplni_bnumn, s_cplni_cnumn, s_cplni_nuptfg, &
         s_cplni_fixnfg, s_cplni_amvofg, s_cplni_alpnfg, s_cplni_vnprfg, s_cplni_niadfg(12), &
         s_cplni_crpday(13, 3), s_cplni_bivln, s_cplni_civln, s_cplni_nwcnt(8), &
         s_cplni_necnt(1), s_cplni_agplnx, s_cplni_litrnx, s_cplni_snfp(8), s_cplni_unfp(8), &
         s_cplni_infp(4), s_cplni_lnfp(8), s_cplni_anfp(8), s_cplni_tnfp(8), s_cplni_tntfp(5), &
         s_cplni_tnitfp, s_cplni_ndfctx(5), s_cplni_nuptgx(4), s_cplni_sdnfp(3), &
         s_cplni_tsamsx(5), s_cplni_ssamsx(3), s_cplni_tsno3x(5), s_cplni_ssno3x(3), &
         s_cplni_denifx(5), s_cplni_tdnifp, s_cplni_amnitx(5), s_cplni_amimbx(5)
   INTEGER :: s_cplni_ornmnx(5), s_cplni_niaddx(3, 2), s_cplni_niadwx(3, 2), s_cplni_niadpx(3, 2), &
         s_cplni_nfixfp(5), s_cplni_tsslnx(5), s_cplni_ssslnx(3), s_cplni_tssrnx(5), &
         s_cplni_sssrnx(3), s_cplni_niimbx(5), s_cplni_amvolx(5), s_cplni_rfronx(5), &
         s_cplni_niupax(5), s_cplni_amupax(5), s_cplni_niupbx(5), s_cplni_amupbx(5), &
         s_cplni_rtagnx, s_cplni_rtllnx(3), s_cplni_rtrlnx(3), s_cplni_rtlbnx(5), &
         s_cplni_rtrbnx(5), s_cplni_osdnfp, s_cplni_ponifp, s_cplni_poamfp, s_cplni_poonfp, &
         s_cplni_ponfp
   REAL :: s_cplni_delt, s_cplni_delt60, s_cplni_delt5, s_cplni_snif(5), s_cplni_soild(4), &
         s_cplni_slme, s_cplni_slsm, s_cplni_ulsm, s_cplni_llsm, s_cplni_alsm, s_cplni_wiltpt(4), &
         s_cplni_surs, s_cplni_uzs, s_cplni_lzs, s_cplni_agws, s_cplni_sosed, s_cplni_sltmp, &
         s_cplni_ultmp, s_cplni_lgtmp, s_cplni_mst(5), s_cplni_frac(8), s_cplni_nitif(4, 5), &
         s_cplni_nitlif(5, 4, 5), s_cplni_nsdif(3, 5), s_cplni_crpfrc(13, 3), s_cplni_nuptgt, &
         s_cplni_nmxrat, s_cplni_niafxm(12, 3, 2), s_cplni_niacnm(12, 3, 2), s_cplni_skplnm(12), &
         s_cplni_ukplnm(12), s_cplni_lkplnm(12), s_cplni_akplnm(12), s_cplni_skrbnm(12), &
         s_cplni_ukrbnm(12), s_cplni_lkrbnm(12), s_cplni_akrbnm(12), s_cplni_kranm(12), &
         s_cplni_skrlnm(12), s_cplni_ukrlnm(12), s_cplni_bnprfm(12), s_cplni_lnprfm(12), &
         s_cplni_skunim(12), s_cplni_ukunim(12), s_cplni_lkunim(12), s_cplni_akunim(12), &
         s_cplni_skuamm(12), s_cplni_ukuamm(12), s_cplni_lkuamm(12), s_cplni_akuamm(12), &
         s_cplni_skinim(12), s_cplni_ukinim(12), s_cplni_lkinim(12), s_cplni_akinim(12), &
         s_cplni_skiamm(12), s_cplni_ukiamm(12), s_cplni_lkiamm(12), s_cplni_akiamm(12), &
         s_cplni_nuptfm(12), s_cplni_snuptm(12), s_cplni_unuptm(12), s_cplni_lnuptm(12), &
         s_cplni_anuptm(12), s_cplni_gnpm(11), s_cplni_snpm(11), s_cplni_unpm(11), &
         s_cplni_lnpm(11), s_cplni_anpm(11), s_cplni_sornpm(4), s_cplni_uornpm(4), &
         s_cplni_lornpm(4), s_cplni_aornpm(4), s_cplni_scsatn(4), s_cplni_ucsatn(4), &
         s_cplni_lcsatn(4), s_cplni_acsatn(4), s_cplni_sanufm(12), s_cplni_uanufm(12), &
         s_cplni_lanufm(12), s_cplni_aanufm(12), s_cplni_skvol, s_cplni_ukvol, s_cplni_lkvol, &
         s_cplni_akvol, s_cplni_thvol, s_cplni_trfvol, s_cplni_agpltn, s_cplni_littrn
   REAL :: s_cplni_sn(8), s_cplni_un(8), s_cplni_in(4), s_cplni_ln(8), s_cplni_an(8), &
         s_cplni_tn(8), s_cplni_tnit(5), s_cplni_totn(5), s_cplni_sndfc, s_cplni_undfc, &
         s_cplni_lndfc, s_cplni_andfc, s_cplni_tndfc, s_cplni_skpln, s_cplni_ukpln, &
         s_cplni_lkpln, s_cplni_akpln, s_cplni_kretbn(5), s_cplni_kretan(4), s_cplni_sksatn(4), &
         s_cplni_uksatn(4), s_cplni_lksatn(4), s_cplni_aksatn(4), s_cplni_snuptg, &
         s_cplni_unuptg, s_cplni_lnuptg, s_cplni_anuptg, s_cplni_spnutg, s_cplni_upnutg, &
         s_cplni_lpnutg, s_cplni_apnutg, s_cplni_anutf(4), s_cplni_snrxf(16), s_cplni_unrxf(16), &
         s_cplni_lnrxf(16), s_cplni_anrxf(16), s_cplni_ncfx1(3, 5), s_cplni_ncfx2(5, 5), &
         s_cplni_ncfx3(3, 5), s_cplni_ncfx4(5, 5), s_cplni_ncfx5(3, 5), s_cplni_ncfx6(5, 5), &
         s_cplni_ncfx7(5, 5), s_cplni_ncfx8(5, 5), s_cplni_ncfx9(5, 5), s_cplni_ncfx10(3, 2, 5), &
         s_cplni_ncfx11(3, 2, 5), s_cplni_ncfx12(5, 5), s_cplni_niadep(3, 2), &
         s_cplni_ncfx13(5, 5), s_cplni_ncfx14(3, 5), s_cplni_ncfx15(5, 5), s_cplni_ncfx16(3, 5), &
         s_cplni_ncfx17(5, 5), s_cplni_ncfx18(5, 5), s_cplni_ncfx19(5, 5), s_cplni_ncfx20(5, 5), &
         s_cplni_ncfx21(5, 5), s_cplni_ncfx22(5, 5), s_cplni_ncfx23(5, 5), s_cplni_ncfx24(1, 5), &
         s_cplni_ncfx25(3, 5), s_cplni_ncfx26(3, 5), s_cplni_ncfx27(5, 5), s_cplni_ncfx28(5, 5), &
         s_cplni_sosedn, s_cplni_pono3, s_cplni_ponh4, s_cplni_poorn, s_cplni_ponitr
   INTEGER :: s_cplni_dum1(3), s_cplni_dum2(28), s_cplni_dum3(249), s_cplni_dum4(400), &
         s_cplni_dum5(114), s_cplni_dum6, s_cplni_dum7(397), s_cplni_dum8(12), s_cplni_dum9(79), &
         s_cplni_dum10(8), s_cplni_dum11(2186), s_cplni_dum12(505), s_cplni_dum13(601), &
         s_cplni_dumper(11254)
   INTEGER :: s_cplni_asvec(12), s_cplni_unit(7), s_cplni_timfg(6), s_cplni_datim(5), &
         s_cplni_nitfg(10)
   REAL :: s_cplni_prec, s_cplni_soilm(5), s_cplni_liams(5), s_cplni_lino3(5), s_cplni_lisln(5), &
         s_cplni_lisrn(5), s_cplni_lisedn(3), s_cplni_nyldpm(2), s_cplni_amvopm(6), s_cplni_totnit, &
         s_cplni_ndfct(5), s_cplni_kpln(4), s_cplni_nuptg(4), s_cplni_sedn(3), s_cplni_tsams(5), &
         s_cplni_ssams(3), s_cplni_tsno3(5), s_cplni_ssno3(3), s_cplni_denif(5), s_cplni_amnit(5), &
         s_cplni_amimb(5), s_cplni_ornmn(5), s_cplni_niaddr(3, 2), s_cplni_niadwt(3, 2), &
         s_cplni_nfixfx(5), s_cplni_tssln(5), s_cplni_sssln(3), s_cplni_tssrn(5), s_cplni_sssrn(3), &
         s_cplni_niimb(5), s_cplni_amvol(5), s_cplni_refron(5), s_cplni_niupa(5), s_cplni_amupa(5), &
         s_cplni_niupb(5), s_cplni_amupb(5), s_cplni_retagn, s_cplni_rtlln(3), s_cplni_rtrln(3), &
         s_cplni_rtlbn(5), s_cplni_rtrbn(5)

   PUBLIC :: &
         s_cplni_sedfg, s_cplni_pstfg, s_cplni_mstlfg, s_cplni_pestfg, s_cplni_pflag, s_cplni_bflag, &
         s_cplni_uunits, s_cplni_messu, s_cplni_msgfl, s_cplni_lsno, s_cplni_nday, s_cplni_ndays, s_cplni_dayfg, &
         s_cplni_stfg, s_cplni_yr, s_cplni_mon, s_cplni_day, s_cplni_ivl1, s_cplni_nxtmon, s_cplni_precfp, &
         s_cplni_ncrp, s_cplni_crpdat, s_cplni_sosdfp, s_cplni_sltfp, s_cplni_ultfp, s_cplni_lgtfp, s_cplni_mstfp, &
         s_cplni_fracfp, s_cplni_pswcnt, s_cplni_nitifx, s_cplni_liamsx, s_cplni_lino3x, s_cplni_lislnx, &
         s_cplni_lisrnx, s_cplni_lisdnx, s_cplni_niaffp, s_cplni_niacfp, s_cplni_vnutfg, s_cplni_forafg, &
         s_cplni_itmaxa, s_cplni_bnumn, s_cplni_cnumn, s_cplni_nuptfg, s_cplni_fixnfg, s_cplni_amvofg, &
         s_cplni_alpnfg, s_cplni_vnprfg, s_cplni_niadfg, s_cplni_crpday, s_cplni_bivln, s_cplni_civln, &
         s_cplni_nwcnt, s_cplni_necnt, s_cplni_agplnx, s_cplni_litrnx, s_cplni_snfp, s_cplni_unfp, s_cplni_infp, &
         s_cplni_lnfp, s_cplni_anfp, s_cplni_tnfp, s_cplni_tntfp, s_cplni_tnitfp, s_cplni_ndfctx, s_cplni_nuptgx, &
         s_cplni_sdnfp, s_cplni_tsamsx, s_cplni_ssamsx, s_cplni_tsno3x, s_cplni_ssno3x, s_cplni_denifx, &
         s_cplni_tdnifp, s_cplni_amnitx, s_cplni_amimbx, s_cplni_ornmnx, s_cplni_niaddx, s_cplni_niadwx, &
         s_cplni_niadpx, s_cplni_nfixfp, s_cplni_tsslnx, s_cplni_ssslnx, s_cplni_tssrnx, s_cplni_sssrnx, &
         s_cplni_niimbx, s_cplni_amvolx, s_cplni_rfronx, s_cplni_niupax, s_cplni_amupax, s_cplni_niupbx, &
         s_cplni_amupbx, s_cplni_rtagnx, s_cplni_rtllnx, s_cplni_rtrlnx, s_cplni_rtlbnx, s_cplni_rtrbnx, &
         s_cplni_osdnfp, s_cplni_ponifp, s_cplni_poamfp, s_cplni_poonfp, s_cplni_ponfp, s_cplni_delt60, &
         s_cplni_soild, s_cplni_slme, s_cplni_slsm, s_cplni_ulsm, s_cplni_llsm, s_cplni_alsm, s_cplni_wiltpt, &
         s_cplni_surs, s_cplni_uzs, s_cplni_lzs, s_cplni_agws, s_cplni_sosed, s_cplni_sltmp, s_cplni_ultmp, &
         s_cplni_lgtmp, s_cplni_mst, s_cplni_frac, s_cplni_nitif, s_cplni_nitlif, s_cplni_nsdif, s_cplni_crpfrc, &
         s_cplni_nuptgt, s_cplni_nmxrat, s_cplni_niafxm, s_cplni_niacnm, s_cplni_skplnm, s_cplni_ukplnm, &
         s_cplni_lkplnm, s_cplni_akplnm, s_cplni_skrbnm, s_cplni_ukrbnm, s_cplni_lkrbnm, s_cplni_akrbnm, &
         s_cplni_kranm, s_cplni_skrlnm, s_cplni_ukrlnm, s_cplni_bnprfm, s_cplni_lnprfm, s_cplni_skunim, &
         s_cplni_ukunim, s_cplni_lkunim, s_cplni_akunim, s_cplni_skuamm, s_cplni_ukuamm, s_cplni_lkuamm, &
         s_cplni_akuamm, s_cplni_skinim, s_cplni_ukinim, s_cplni_lkinim, s_cplni_akinim, s_cplni_skiamm, &
         s_cplni_ukiamm, s_cplni_lkiamm, s_cplni_akiamm, s_cplni_nuptfm, s_cplni_snuptm, s_cplni_unuptm, &
         s_cplni_lnuptm, s_cplni_anuptm, s_cplni_gnpm, s_cplni_snpm, s_cplni_unpm, s_cplni_lnpm, s_cplni_anpm, &
         s_cplni_sornpm, s_cplni_uornpm, s_cplni_lornpm, s_cplni_aornpm, s_cplni_scsatn, s_cplni_ucsatn, &
         s_cplni_lcsatn, s_cplni_acsatn, s_cplni_sanufm, s_cplni_uanufm, s_cplni_lanufm, s_cplni_aanufm, &
         s_cplni_skvol, s_cplni_ukvol, s_cplni_lkvol, s_cplni_akvol, s_cplni_thvol, s_cplni_trfvol, s_cplni_agpltn, &
         s_cplni_littrn, s_cplni_sn, s_cplni_un, s_cplni_in, s_cplni_ln, s_cplni_an, s_cplni_tn, s_cplni_tnit, &
         s_cplni_totn, s_cplni_sndfc, s_cplni_undfc, s_cplni_lndfc, s_cplni_andfc, s_cplni_tndfc, s_cplni_skpln, &
         s_cplni_ukpln, s_cplni_lkpln, s_cplni_akpln, s_cplni_kretbn, s_cplni_kretan, s_cplni_sksatn, &
         s_cplni_uksatn, s_cplni_lksatn, s_cplni_aksatn, s_cplni_snuptg, s_cplni_unuptg, s_cplni_lnuptg, &
         s_cplni_anuptg, s_cplni_spnutg, s_cplni_upnutg, s_cplni_lpnutg, s_cplni_apnutg, s_cplni_anutf, &
         s_cplni_snrxf, s_cplni_unrxf, s_cplni_lnrxf, s_cplni_anrxf, s_cplni_ncfx1, s_cplni_ncfx2, s_cplni_ncfx3, &
         s_cplni_ncfx4, s_cplni_ncfx5, s_cplni_ncfx6, s_cplni_ncfx7, s_cplni_ncfx8, s_cplni_ncfx9, s_cplni_ncfx10, &
         s_cplni_ncfx11, s_cplni_ncfx12, s_cplni_niadep, s_cplni_ncfx13, s_cplni_ncfx14, s_cplni_ncfx15, &
         s_cplni_ncfx16, s_cplni_ncfx17, s_cplni_ncfx18, s_cplni_ncfx19, s_cplni_ncfx20, s_cplni_ncfx21, &
         s_cplni_ncfx22, s_cplni_ncfx23, s_cplni_ncfx24, s_cplni_ncfx25, s_cplni_ncfx26, s_cplni_ncfx27, &
         s_cplni_ncfx28, s_cplni_sosedn, s_cplni_pono3, s_cplni_ponh4, s_cplni_poorn, s_cplni_ponitr, &
         s_cplni_datim, s_cplni_nitfg, s_cplni_prec, s_cplni_soilm, s_cplni_liams, s_cplni_lino3, s_cplni_lisln, &
         s_cplni_lisrn, s_cplni_lisedn, s_cplni_nyldpm, s_cplni_amvopm, s_cplni_totnit, s_cplni_ndfct, &
         s_cplni_kpln, s_cplni_nuptg, s_cplni_sedn, s_cplni_tsams, s_cplni_ssams, s_cplni_tsno3, s_cplni_ssno3, &
         s_cplni_denif, s_cplni_amnit, s_cplni_amimb, s_cplni_ornmn, s_cplni_niaddr, s_cplni_niadwt, &
         s_cplni_nfixfx, s_cplni_tssln, s_cplni_sssln, s_cplni_tssrn, s_cplni_sssrn, s_cplni_niimb, s_cplni_amvol, &
         s_cplni_refron, s_cplni_niupa, s_cplni_amupa, s_cplni_niupb, s_cplni_amupb, s_cplni_retagn, s_cplni_rtlln, &
         s_cplni_rtrln, s_cplni_rtlbn, s_cplni_rtrbn

   EQUIVALENCE &
         (s_cplni_airtfg, hspf_scratch_storage(1)), (s_cplni_snowfg, hspf_scratch_storage(2)), &
         (s_cplni_pwatfg, hspf_scratch_storage(3)), (s_cplni_sedfg, hspf_scratch_storage(4)), &
         (s_cplni_pstfg, hspf_scratch_storage(5)), (s_cplni_pwgfg, hspf_scratch_storage(6)), &
         (s_cplni_pqalfg, hspf_scratch_storage(7)), (s_cplni_mstlfg, hspf_scratch_storage(8)), &
         (s_cplni_pestfg, hspf_scratch_storage(9)), (s_cplni_nitrfg, hspf_scratch_storage(10)), &
         (s_cplni_phosfg, hspf_scratch_storage(11)), (s_cplni_tracfg, hspf_scratch_storage(12)), &
         (s_cplni_agfg, hspf_scratch_storage(13)), (s_cplni_pflag, hspf_scratch_storage(14)), &
         (s_cplni_bflag, hspf_scratch_storage(26)), (s_cplni_pivl, hspf_scratch_storage(38)), &
         (s_cplni_bivl, hspf_scratch_storage(39)), (s_cplni_pyrend, hspf_scratch_storage(40)), &
         (s_cplni_byrend, hspf_scratch_storage(41)), (s_cplni_perpfg, hspf_scratch_storage(42)), &
         (s_cplni_perbfg, hspf_scratch_storage(43)), (s_cplni_uunits, hspf_scratch_storage(44)), &
         (s_cplni_iunits, hspf_scratch_storage(45)), (s_cplni_ounits, hspf_scratch_storage(46)), &
         (s_cplni_punit, hspf_scratch_storage(47)), (s_cplni_bunit, hspf_scratch_storage(49)), &
         (s_cplni_messu, hspf_scratch_storage(51)), (s_cplni_msgfl, hspf_scratch_storage(52)), &
         (s_cplni_lsno, hspf_scratch_storage(53)), (s_cplni_lsid, hspf_scratch_storage(54)), &
         (s_cplni_delt, hspf_scratch_storage(59)), (s_cplni_delt60, hspf_scratch_storage(60)), &
         (s_cplni_delt5, hspf_scratch_storage(61)), (s_cplni_nday, hspf_scratch_storage(62)), &
         (s_cplni_ndays, hspf_scratch_storage(74)), (s_cplni_dumw, hspf_scratch_storage(75)), &
         (s_cplni_hrfg, hspf_scratch_storage(77)), (s_cplni_dayfg, hspf_scratch_storage(78)), &
         (s_cplni_stfg, hspf_scratch_storage(79)), (s_cplni_edayfg, hspf_scratch_storage(80)), &
         (s_cplni_emonfg, hspf_scratch_storage(81)), (s_cplni_epyrfg, hspf_scratch_storage(82)), &
         (s_cplni_ebyrfg, hspf_scratch_storage(83)), (s_cplni_yr, hspf_scratch_storage(84)), &
         (s_cplni_mon, hspf_scratch_storage(85)), (s_cplni_day, hspf_scratch_storage(86)), &
         (s_cplni_hr, hspf_scratch_storage(87)), (s_cplni_min, hspf_scratch_storage(88)), &
         (s_cplni_ivl, hspf_scratch_storage(89)), (s_cplni_ivl1, hspf_scratch_storage(90)), &
         (s_cplni_pivlno, hspf_scratch_storage(91)), (s_cplni_bivlno, hspf_scratch_storage(92)), &
         (s_cplni_nxtmon, hspf_scratch_storage(93)), (s_cplni_spafp, hspf_scratch_storage(94)), &
         (s_cplni_spaknd, hspf_scratch_storage(95)), (s_cplni_spivl, hspf_scratch_storage(96)), &
         (s_cplni_spopno, hspf_scratch_storage(97)), (s_cplni_spout, hspf_scratch_storage(98)), &
         (s_cplni_spnund, hspf_scratch_storage(99)), (s_cplni_dumgen, hspf_scratch_storage(100)), &
         (s_cplni_dum1, hspf_scratch_storage(113)), (s_cplni_precfp, hspf_scratch_storage(116)), &
         (s_cplni_dum2, hspf_scratch_storage(117)), (s_cplni_snif, hspf_scratch_storage(145)), &
         (s_cplni_dum3, hspf_scratch_storage(150)), (s_cplni_ncrp, hspf_scratch_storage(399)), &
         (s_cplni_crpdat, hspf_scratch_storage(400)), (s_cplni_dum4, hspf_scratch_storage(412)), &
         (s_cplni_soild, hspf_scratch_storage(812)), (s_cplni_slme, hspf_scratch_storage(816)), &
         (s_cplni_slsm, hspf_scratch_storage(817)), (s_cplni_ulsm, hspf_scratch_storage(818)), &
         (s_cplni_llsm, hspf_scratch_storage(819)), (s_cplni_alsm, hspf_scratch_storage(820)), &
         (s_cplni_wiltpt, hspf_scratch_storage(821)), (s_cplni_dum5, hspf_scratch_storage(825)), &
         (s_cplni_surs, hspf_scratch_storage(939)), (s_cplni_uzs, hspf_scratch_storage(940)), &
         (s_cplni_dum6, hspf_scratch_storage(941)), (s_cplni_lzs, hspf_scratch_storage(942)), &
         (s_cplni_agws, hspf_scratch_storage(943)), (s_cplni_dum7, hspf_scratch_storage(944)), &
         (s_cplni_sosed, hspf_scratch_storage(1341)), (s_cplni_dum8, hspf_scratch_storage(1342)), &
         (s_cplni_sosdfp, hspf_scratch_storage(1354)), (s_cplni_dum9, hspf_scratch_storage(1355)), &
         (s_cplni_sltmp, hspf_scratch_storage(1434)), (s_cplni_ultmp, hspf_scratch_storage(1435)), &
         (s_cplni_lgtmp, hspf_scratch_storage(1436)), (s_cplni_dum10, hspf_scratch_storage(1437)), &
         (s_cplni_sltfp, hspf_scratch_storage(1445)), (s_cplni_ultfp, hspf_scratch_storage(1446)), &
         (s_cplni_lgtfp, hspf_scratch_storage(1447)), (s_cplni_dum11, hspf_scratch_storage(1448)), &
         (s_cplni_mst, hspf_scratch_storage(3634)), (s_cplni_frac, hspf_scratch_storage(3639)), &
         (s_cplni_mstfp, hspf_scratch_storage(3647)), (s_cplni_fracfp, hspf_scratch_storage(3652)), &
         (s_cplni_dum12, hspf_scratch_storage(3660)), (s_cplni_aggtfg, hspf_scratch_storage(4165)), &
         (s_cplni_pswcnt, hspf_scratch_storage(4166)), (s_cplni_dum13, hspf_scratch_storage(4172)), &
         (s_cplni_nitif, hspf_scratch_storage(4773)), (s_cplni_nitifx, hspf_scratch_storage(4793)), &
         (s_cplni_nitlif, hspf_scratch_storage(4797)), (s_cplni_nsdif, hspf_scratch_storage(4897)), &
         (s_cplni_liamsx, hspf_scratch_storage(4912)), (s_cplni_lino3x, hspf_scratch_storage(4917))&
         , &
         (s_cplni_lislnx, hspf_scratch_storage(4922)), (s_cplni_lisrnx, hspf_scratch_storage(4927))&
         , &
         (s_cplni_lisdnx, hspf_scratch_storage(4932)), (s_cplni_niaffp, hspf_scratch_storage(4935))&
         , &
         (s_cplni_niacfp, hspf_scratch_storage(4941)), (s_cplni_vnutfg, hspf_scratch_storage(4947))&
         , &
         (s_cplni_forafg, hspf_scratch_storage(4948)), (s_cplni_itmaxa, hspf_scratch_storage(4949))&
         , &
         (s_cplni_bnumn, hspf_scratch_storage(4950)), (s_cplni_cnumn, hspf_scratch_storage(4951)), &
         (s_cplni_nuptfg, hspf_scratch_storage(4952)), (s_cplni_fixnfg, hspf_scratch_storage(4953))&
         , &
         (s_cplni_amvofg, hspf_scratch_storage(4954)), (s_cplni_alpnfg, hspf_scratch_storage(4955))&
         , &
         (s_cplni_vnprfg, hspf_scratch_storage(4956)), (s_cplni_niadfg, hspf_scratch_storage(4957))&
         , &
         (s_cplni_crpday, hspf_scratch_storage(4969)), (s_cplni_crpfrc, hspf_scratch_storage(5008))&
         , &
         (s_cplni_nuptgt, hspf_scratch_storage(5047)), (s_cplni_nmxrat, hspf_scratch_storage(5048))&
         , &
         (s_cplni_niafxm, hspf_scratch_storage(5049)), (s_cplni_niacnm, hspf_scratch_storage(5121))&
         , &
         (s_cplni_skplnm, hspf_scratch_storage(5193)), (s_cplni_ukplnm, hspf_scratch_storage(5205))&
         , &
         (s_cplni_lkplnm, hspf_scratch_storage(5217)), (s_cplni_akplnm, hspf_scratch_storage(5229))&
         , &
         (s_cplni_skrbnm, hspf_scratch_storage(5241)), (s_cplni_ukrbnm, hspf_scratch_storage(5253))&
         , &
         (s_cplni_lkrbnm, hspf_scratch_storage(5265)), (s_cplni_akrbnm, hspf_scratch_storage(5277))&
         , &
         (s_cplni_kranm, hspf_scratch_storage(5289)), (s_cplni_skrlnm, hspf_scratch_storage(5301)), &
         (s_cplni_ukrlnm, hspf_scratch_storage(5313)), (s_cplni_bnprfm, hspf_scratch_storage(5325))&
         , &
         (s_cplni_lnprfm, hspf_scratch_storage(5337)), (s_cplni_skunim, hspf_scratch_storage(5349))&
         , &
         (s_cplni_ukunim, hspf_scratch_storage(5361)), (s_cplni_lkunim, hspf_scratch_storage(5373))&
         , &
         (s_cplni_akunim, hspf_scratch_storage(5385)), (s_cplni_skuamm, hspf_scratch_storage(5397))&
         , &
         (s_cplni_ukuamm, hspf_scratch_storage(5409)), (s_cplni_lkuamm, hspf_scratch_storage(5421))&
         , &
         (s_cplni_akuamm, hspf_scratch_storage(5433)), (s_cplni_skinim, hspf_scratch_storage(5445))&
         , &
         (s_cplni_ukinim, hspf_scratch_storage(5457)), (s_cplni_lkinim, hspf_scratch_storage(5469))&
         , &
         (s_cplni_akinim, hspf_scratch_storage(5481)), (s_cplni_skiamm, hspf_scratch_storage(5493))&
         , &
         (s_cplni_ukiamm, hspf_scratch_storage(5505)), (s_cplni_lkiamm, hspf_scratch_storage(5517))&
         , &
         (s_cplni_akiamm, hspf_scratch_storage(5529)), (s_cplni_nuptfm, hspf_scratch_storage(5541))&
         , &
         (s_cplni_snuptm, hspf_scratch_storage(5553)), (s_cplni_unuptm, hspf_scratch_storage(5565))&
         , &
         (s_cplni_lnuptm, hspf_scratch_storage(5577)), (s_cplni_anuptm, hspf_scratch_storage(5589))&
         , &
         (s_cplni_gnpm, hspf_scratch_storage(5601)), (s_cplni_snpm, hspf_scratch_storage(5612)), &
         (s_cplni_unpm, hspf_scratch_storage(5623)), (s_cplni_lnpm, hspf_scratch_storage(5634)), &
         (s_cplni_anpm, hspf_scratch_storage(5645)), (s_cplni_sornpm, hspf_scratch_storage(5656)), &
         (s_cplni_uornpm, hspf_scratch_storage(5660)), (s_cplni_lornpm, hspf_scratch_storage(5664))&
         , &
         (s_cplni_aornpm, hspf_scratch_storage(5668)), (s_cplni_scsatn, hspf_scratch_storage(5672))&
         , &
         (s_cplni_ucsatn, hspf_scratch_storage(5676)), (s_cplni_lcsatn, hspf_scratch_storage(5680))&
         , &
         (s_cplni_acsatn, hspf_scratch_storage(5684)), (s_cplni_sanufm, hspf_scratch_storage(5688))&
         , &
         (s_cplni_uanufm, hspf_scratch_storage(5700)), (s_cplni_lanufm, hspf_scratch_storage(5712))&
         , &
         (s_cplni_aanufm, hspf_scratch_storage(5724)), (s_cplni_skvol, hspf_scratch_storage(5736)), &
         (s_cplni_ukvol, hspf_scratch_storage(5737)), (s_cplni_lkvol, hspf_scratch_storage(5738)), &
         (s_cplni_akvol, hspf_scratch_storage(5739)), (s_cplni_thvol, hspf_scratch_storage(5740)), &
         (s_cplni_trfvol, hspf_scratch_storage(5741)), (s_cplni_bivln, hspf_scratch_storage(5742)), &
         (s_cplni_civln, hspf_scratch_storage(5743)), (s_cplni_nwcnt, hspf_scratch_storage(5744)), &
         (s_cplni_necnt, hspf_scratch_storage(5752)), (s_cplni_agpltn, hspf_scratch_storage(5753)), &
         (s_cplni_littrn, hspf_scratch_storage(5754)), (s_cplni_sn, hspf_scratch_storage(5755)), &
         (s_cplni_un, hspf_scratch_storage(5763)), (s_cplni_in, hspf_scratch_storage(5771)), &
         (s_cplni_ln, hspf_scratch_storage(5775)), (s_cplni_an, hspf_scratch_storage(5783)), &
         (s_cplni_tn, hspf_scratch_storage(5791)), (s_cplni_tnit, hspf_scratch_storage(5799)), &
         (s_cplni_totn, hspf_scratch_storage(5804)), (s_cplni_sndfc, hspf_scratch_storage(5809)), &
         (s_cplni_undfc, hspf_scratch_storage(5810)), (s_cplni_lndfc, hspf_scratch_storage(5811)), &
         (s_cplni_andfc, hspf_scratch_storage(5812)), (s_cplni_tndfc, hspf_scratch_storage(5813)), &
         (s_cplni_agplnx, hspf_scratch_storage(5814)), (s_cplni_litrnx, hspf_scratch_storage(5815))&
         , &
         (s_cplni_snfp, hspf_scratch_storage(5816)), (s_cplni_unfp, hspf_scratch_storage(5824)), &
         (s_cplni_infp, hspf_scratch_storage(5832)), (s_cplni_lnfp, hspf_scratch_storage(5836)), &
         (s_cplni_anfp, hspf_scratch_storage(5844)), (s_cplni_tnfp, hspf_scratch_storage(5852)), &
         (s_cplni_tntfp, hspf_scratch_storage(5860)), (s_cplni_tnitfp, hspf_scratch_storage(5865)), &
         (s_cplni_ndfctx, hspf_scratch_storage(5866)), (s_cplni_skpln, hspf_scratch_storage(5871)), &
         (s_cplni_ukpln, hspf_scratch_storage(5872)), (s_cplni_lkpln, hspf_scratch_storage(5873)), &
         (s_cplni_akpln, hspf_scratch_storage(5874)), (s_cplni_kretbn, hspf_scratch_storage(5875)), &
         (s_cplni_kretan, hspf_scratch_storage(5880)), (s_cplni_sksatn, hspf_scratch_storage(5884))&
         , &
         (s_cplni_uksatn, hspf_scratch_storage(5888)), (s_cplni_lksatn, hspf_scratch_storage(5892))&
         , &
         (s_cplni_aksatn, hspf_scratch_storage(5896)), (s_cplni_snuptg, hspf_scratch_storage(5900))&
         , &
         (s_cplni_unuptg, hspf_scratch_storage(5901)), (s_cplni_lnuptg, hspf_scratch_storage(5902))&
         , &
         (s_cplni_anuptg, hspf_scratch_storage(5903)), (s_cplni_nuptgx, hspf_scratch_storage(5904))&
         , &
         (s_cplni_spnutg, hspf_scratch_storage(5908)), (s_cplni_upnutg, hspf_scratch_storage(5909))&
         , &
         (s_cplni_lpnutg, hspf_scratch_storage(5910)), (s_cplni_apnutg, hspf_scratch_storage(5911))&
         , &
         (s_cplni_anutf, hspf_scratch_storage(5912)), (s_cplni_snrxf, hspf_scratch_storage(5916)), &
         (s_cplni_unrxf, hspf_scratch_storage(5932)), (s_cplni_lnrxf, hspf_scratch_storage(5948)), &
         (s_cplni_anrxf, hspf_scratch_storage(5964)), (s_cplni_ncfx1, hspf_scratch_storage(5980)), &
         (s_cplni_ncfx2, hspf_scratch_storage(5995)), (s_cplni_ncfx3, hspf_scratch_storage(6020)), &
         (s_cplni_ncfx4, hspf_scratch_storage(6035)), (s_cplni_ncfx5, hspf_scratch_storage(6060)), &
         (s_cplni_ncfx6, hspf_scratch_storage(6075)), (s_cplni_ncfx7, hspf_scratch_storage(6100)), &
         (s_cplni_ncfx8, hspf_scratch_storage(6125)), (s_cplni_ncfx9, hspf_scratch_storage(6150)), &
         (s_cplni_ncfx10, hspf_scratch_storage(6175)), (s_cplni_ncfx11, hspf_scratch_storage(6205))&
         , &
         (s_cplni_ncfx12, hspf_scratch_storage(6235)), (s_cplni_niadep, hspf_scratch_storage(6260))&
         , &
         (s_cplni_ncfx13, hspf_scratch_storage(6266)), (s_cplni_ncfx14, hspf_scratch_storage(6291))&
         , &
         (s_cplni_ncfx15, hspf_scratch_storage(6306)), (s_cplni_ncfx16, hspf_scratch_storage(6331))&
         , &
         (s_cplni_ncfx17, hspf_scratch_storage(6346)), (s_cplni_ncfx18, hspf_scratch_storage(6371))&
         , &
         (s_cplni_ncfx19, hspf_scratch_storage(6396)), (s_cplni_ncfx20, hspf_scratch_storage(6421))&
         , &
         (s_cplni_ncfx21, hspf_scratch_storage(6446)), (s_cplni_ncfx22, hspf_scratch_storage(6471))&
         , &
         (s_cplni_ncfx23, hspf_scratch_storage(6496)), (s_cplni_ncfx24, hspf_scratch_storage(6521))&
         , &
         (s_cplni_ncfx25, hspf_scratch_storage(6526)), (s_cplni_ncfx26, hspf_scratch_storage(6541))&
         , &
         (s_cplni_ncfx27, hspf_scratch_storage(6556)), (s_cplni_ncfx28, hspf_scratch_storage(6581))&
         , &
         (s_cplni_sosedn, hspf_scratch_storage(6606)), (s_cplni_pono3, hspf_scratch_storage(6607)), &
         (s_cplni_ponh4, hspf_scratch_storage(6608)), (s_cplni_poorn, hspf_scratch_storage(6609)), &
         (s_cplni_ponitr, hspf_scratch_storage(6610)), (s_cplni_sdnfp, hspf_scratch_storage(6611)), &
         (s_cplni_tsamsx, hspf_scratch_storage(6614)), (s_cplni_ssamsx, hspf_scratch_storage(6619))&
         , &
         (s_cplni_tsno3x, hspf_scratch_storage(6622)), (s_cplni_ssno3x, hspf_scratch_storage(6627))&
         , &
         (s_cplni_denifx, hspf_scratch_storage(6630)), (s_cplni_tdnifp, hspf_scratch_storage(6635))&
         , &
         (s_cplni_amnitx, hspf_scratch_storage(6636)), (s_cplni_amimbx, hspf_scratch_storage(6641))&
         , &
         (s_cplni_ornmnx, hspf_scratch_storage(6646)), (s_cplni_niaddx, hspf_scratch_storage(6651))&
         , &
         (s_cplni_niadwx, hspf_scratch_storage(6657)), (s_cplni_niadpx, hspf_scratch_storage(6663))&
         , &
         (s_cplni_nfixfp, hspf_scratch_storage(6669)), (s_cplni_tsslnx, hspf_scratch_storage(6674))&
         , &
         (s_cplni_ssslnx, hspf_scratch_storage(6679)), (s_cplni_tssrnx, hspf_scratch_storage(6682))&
         , &
         (s_cplni_sssrnx, hspf_scratch_storage(6687)), (s_cplni_niimbx, hspf_scratch_storage(6690))&
         , &
         (s_cplni_amvolx, hspf_scratch_storage(6695)), (s_cplni_rfronx, hspf_scratch_storage(6700))&
         , &
         (s_cplni_niupax, hspf_scratch_storage(6705)), (s_cplni_amupax, hspf_scratch_storage(6710))&
         , &
         (s_cplni_niupbx, hspf_scratch_storage(6715)), (s_cplni_amupbx, hspf_scratch_storage(6720))&
         , &
         (s_cplni_rtagnx, hspf_scratch_storage(6725)), (s_cplni_rtllnx, hspf_scratch_storage(6726))&
         , &
         (s_cplni_rtrlnx, hspf_scratch_storage(6729)), (s_cplni_rtlbnx, hspf_scratch_storage(6732))&
         , &
         (s_cplni_rtrbnx, hspf_scratch_storage(6737)), (s_cplni_osdnfp, hspf_scratch_storage(6742))&
         , &
         (s_cplni_ponifp, hspf_scratch_storage(6743)), (s_cplni_poamfp, hspf_scratch_storage(6744))&
         , &
         (s_cplni_poonfp, hspf_scratch_storage(6745)), (s_cplni_ponfp, hspf_scratch_storage(6746)), &
         (s_cplni_dumper, hspf_scratch_storage(6747))
   EQUIVALENCE(s_cplni_asvec, s_cplni_airtfg), (s_cplni_unit, s_cplni_uunits), (s_cplni_timfg, &
         s_cplni_hrfg), (s_cplni_datim, s_cplni_yr), (s_cplni_prec, s_cplni_snif), (s_cplni_soilm, &
         s_cplni_slme), (s_cplni_liams, s_cplni_nitlif(1, 1, 1)), (s_cplni_lino3, s_cplni_nitlif(1, &
         2, 1)), (s_cplni_lisln, s_cplni_nitlif(1, 3, 1)), (s_cplni_lisrn, s_cplni_nitlif(1, 4, 1))&
         , (&
         s_cplni_lisedn, s_cplni_nsdif(1, 1)), (s_cplni_nitfg, s_cplni_vnutfg), (s_cplni_nyldpm, &
         s_cplni_nuptgt), (s_cplni_amvopm, s_cplni_skvol), (s_cplni_totnit, s_cplni_totn(1)), (&
         s_cplni_ndfct, &
         s_cplni_sndfc), (s_cplni_kpln, s_cplni_skpln), (s_cplni_nuptg, &
         s_cplni_snuptg), (s_cplni_sedn, s_cplni_ncfx1(1, 1)), (s_cplni_tsams, s_cplni_ncfx2(1, 1))&
         , (&
         s_cplni_ssams, s_cplni_ncfx3(1, 1)), (s_cplni_tsno3, s_cplni_ncfx4(1, 1)), (s_cplni_ssno3, &
         s_cplni_ncfx5(1, 1)), (s_cplni_denif, s_cplni_ncfx6(1, 1))
   EQUIVALENCE(s_cplni_amnit, s_cplni_ncfx7(1, 1)), (s_cplni_amimb, s_cplni_ncfx8(1, 1)), (&
         s_cplni_ornmn, &
         s_cplni_ncfx9(1, 1)), (s_cplni_niaddr, s_cplni_ncfx10(1, 1, 1)), (s_cplni_niadwt, &
         s_cplni_ncfx11(1, &
         1, 1)), (s_cplni_nfixfx, s_cplni_ncfx12(1, 1)), (s_cplni_tssln, s_cplni_ncfx13(1, 1)), (&
         s_cplni_sssln, s_cplni_ncfx14(1, 1)), (s_cplni_tssrn, s_cplni_ncfx15(1, 1)), (&
         s_cplni_sssrn, &
         s_cplni_ncfx16(1, 1)), (s_cplni_niimb, s_cplni_ncfx17(1, 1)), (s_cplni_amvol, &
         s_cplni_ncfx18(1, 1)), &
         (s_cplni_refron, s_cplni_ncfx19(1, 1)), (s_cplni_niupa, s_cplni_ncfx20(1, 1)), (&
         s_cplni_amupa, &
         s_cplni_ncfx21(1, 1)), (s_cplni_niupb, s_cplni_ncfx22(1, 1)), (s_cplni_amupb, &
         s_cplni_ncfx23(1, 1)), &
         (s_cplni_retagn, s_cplni_ncfx24(1, 1)), (s_cplni_rtlln, s_cplni_ncfx25(1, 1)), (&
         s_cplni_rtrln, &
         s_cplni_ncfx26(1, 1))
   EQUIVALENCE(s_cplni_rtlbn, s_cplni_ncfx27(1, 1)), (s_cplni_rtrbn, s_cplni_ncfx28(1, 1))

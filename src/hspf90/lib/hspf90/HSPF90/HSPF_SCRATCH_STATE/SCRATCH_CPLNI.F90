MODULE hspf_scratch_cplni
   USE hspf_scratch_state, ONLY: &
         & aanufm => s_cplni_aanufm, acsatn => s_cplni_acsatn, agfg => s_cplni_agfg, aggtfg => s_cplni_aggtfg, &
         & agplnx => s_cplni_agplnx, agpltn => s_cplni_agpltn, agws => s_cplni_agws, airtfg => s_cplni_airtfg, &
         & akiamm => s_cplni_akiamm, akinim => s_cplni_akinim, akpln => s_cplni_akpln, akplnm => s_cplni_akplnm, &
         & akrbnm => s_cplni_akrbnm, aksatn => s_cplni_aksatn, akuamm => s_cplni_akuamm, akunim => s_cplni_akunim, &
         & akvol => s_cplni_akvol, alpnfg => s_cplni_alpnfg, alsm => s_cplni_alsm, amimb => s_cplni_amimb, &
         & amimbx => s_cplni_amimbx, amnit => s_cplni_amnit, amnitx => s_cplni_amnitx, amupa => s_cplni_amupa, &
         & amupax => s_cplni_amupax, amupb => s_cplni_amupb, amupbx => s_cplni_amupbx, amvofg => s_cplni_amvofg, &
         & amvol => s_cplni_amvol, amvolx => s_cplni_amvolx, amvopm => s_cplni_amvopm, an => s_cplni_an, &
         & andfc => s_cplni_andfc, anfp => s_cplni_anfp, anpm => s_cplni_anpm, anrxf => s_cplni_anrxf, &
         & anuptg => s_cplni_anuptg, anuptm => s_cplni_anuptm, anutf => s_cplni_anutf, aornpm => s_cplni_aornpm, &
         & apnutg => s_cplni_apnutg, asvec => s_cplni_asvec, bflag => s_cplni_bflag, bivl => s_cplni_bivl, &
         & bivln => s_cplni_bivln, bivlno => s_cplni_bivlno, bnprfm => s_cplni_bnprfm, bnumn => s_cplni_bnumn, &
         & bunit => s_cplni_bunit, byrend => s_cplni_byrend, civln => s_cplni_civln, cnumn => s_cplni_cnumn, &
         & crpdat => s_cplni_crpdat, crpday => s_cplni_crpday, crpfrc => s_cplni_crpfrc, datim => s_cplni_datim, &
         & day => s_cplni_day, dayfg => s_cplni_dayfg, delt => s_cplni_delt, delt5 => s_cplni_delt5, &
         & delt60 => s_cplni_delt60, denif => s_cplni_denif, denifx => s_cplni_denifx, dum1 => s_cplni_dum1, &
         & dum10 => s_cplni_dum10, dum11 => s_cplni_dum11, dum12 => s_cplni_dum12, dum13 => s_cplni_dum13, &
         & dum2 => s_cplni_dum2, dum3 => s_cplni_dum3, dum4 => s_cplni_dum4, dum5 => s_cplni_dum5, &
         & dum6 => s_cplni_dum6, dum7 => s_cplni_dum7, dum8 => s_cplni_dum8, dum9 => s_cplni_dum9, &
         & dumgen => s_cplni_dumgen, dumper => s_cplni_dumper, dumw => s_cplni_dumw, ebyrfg => s_cplni_ebyrfg, &
         & edayfg => s_cplni_edayfg, emonfg => s_cplni_emonfg, epyrfg => s_cplni_epyrfg, fixnfg => s_cplni_fixnfg, &
         & forafg => s_cplni_forafg, frac => s_cplni_frac, fracfp => s_cplni_fracfp, gnpm => s_cplni_gnpm, &
         & hr => s_cplni_hr, hrfg => s_cplni_hrfg, in => s_cplni_in, infp => s_cplni_infp, &
         & itmaxa => s_cplni_itmaxa, iunits => s_cplni_iunits, ivl => s_cplni_ivl, ivl1 => s_cplni_ivl1, &
         & kpln => s_cplni_kpln, kranm => s_cplni_kranm, kretan => s_cplni_kretan, kretbn => s_cplni_kretbn, &
         & lanufm => s_cplni_lanufm, lcsatn => s_cplni_lcsatn, lgtfp => s_cplni_lgtfp, lgtmp => s_cplni_lgtmp, &
         & liams => s_cplni_liams, liamsx => s_cplni_liamsx, lino3 => s_cplni_lino3, lino3x => s_cplni_lino3x, &
         & lisdnx => s_cplni_lisdnx, lisedn => s_cplni_lisedn, lisln => s_cplni_lisln, lislnx => s_cplni_lislnx, &
         & lisrn => s_cplni_lisrn, lisrnx => s_cplni_lisrnx, litrnx => s_cplni_litrnx, littrn => s_cplni_littrn, &
         & lkiamm => s_cplni_lkiamm, lkinim => s_cplni_lkinim, lkpln => s_cplni_lkpln, lkplnm => s_cplni_lkplnm, &
         & lkrbnm => s_cplni_lkrbnm, lksatn => s_cplni_lksatn, lkuamm => s_cplni_lkuamm, lkunim => s_cplni_lkunim, &
         & lkvol => s_cplni_lkvol, llsm => s_cplni_llsm, ln => s_cplni_ln, lndfc => s_cplni_lndfc, &
         & lnfp => s_cplni_lnfp, lnpm => s_cplni_lnpm, lnprfm => s_cplni_lnprfm, lnrxf => s_cplni_lnrxf, &
         & lnuptg => s_cplni_lnuptg, lnuptm => s_cplni_lnuptm, lornpm => s_cplni_lornpm, lpnutg => s_cplni_lpnutg, &
         & lsid => s_cplni_lsid, lsno => s_cplni_lsno, lzs => s_cplni_lzs, messu => s_cplni_messu, &
         & min => s_cplni_min, mon => s_cplni_mon, msgfl => s_cplni_msgfl, mst => s_cplni_mst, &
         & mstfp => s_cplni_mstfp, mstlfg => s_cplni_mstlfg, ncfx1 => s_cplni_ncfx1, ncfx10 => s_cplni_ncfx10, &
         & ncfx11 => s_cplni_ncfx11, ncfx12 => s_cplni_ncfx12, ncfx13 => s_cplni_ncfx13, ncfx14 => s_cplni_ncfx14, &
         & ncfx15 => s_cplni_ncfx15, ncfx16 => s_cplni_ncfx16, ncfx17 => s_cplni_ncfx17, ncfx18 => s_cplni_ncfx18, &
         & ncfx19 => s_cplni_ncfx19, ncfx2 => s_cplni_ncfx2, ncfx20 => s_cplni_ncfx20, ncfx21 => s_cplni_ncfx21, &
         & ncfx22 => s_cplni_ncfx22, ncfx23 => s_cplni_ncfx23, ncfx24 => s_cplni_ncfx24, ncfx25 => s_cplni_ncfx25, &
         & ncfx26 => s_cplni_ncfx26, ncfx27 => s_cplni_ncfx27, ncfx28 => s_cplni_ncfx28, ncfx3 => s_cplni_ncfx3, &
         & ncfx4 => s_cplni_ncfx4, ncfx5 => s_cplni_ncfx5, ncfx6 => s_cplni_ncfx6, ncfx7 => s_cplni_ncfx7, &
         & ncfx8 => s_cplni_ncfx8, ncfx9 => s_cplni_ncfx9, ncrp => s_cplni_ncrp, nday => s_cplni_nday, &
         & ndays => s_cplni_ndays, ndfct => s_cplni_ndfct, ndfctx => s_cplni_ndfctx, necnt => s_cplni_necnt, &
         & nfixfp => s_cplni_nfixfp, nfixfx => s_cplni_nfixfx, niacfp => s_cplni_niacfp, niacnm => s_cplni_niacnm, &
         & niaddr => s_cplni_niaddr, niaddx => s_cplni_niaddx, niadep => s_cplni_niadep, niadfg => s_cplni_niadfg, &
         & niadpx => s_cplni_niadpx, niadwt => s_cplni_niadwt, niadwx => s_cplni_niadwx, niaffp => s_cplni_niaffp, &
         & niafxm => s_cplni_niafxm, niimb => s_cplni_niimb, niimbx => s_cplni_niimbx, nitfg => s_cplni_nitfg, &
         & nitif => s_cplni_nitif, nitifx => s_cplni_nitifx, nitlif => s_cplni_nitlif, nitrfg => s_cplni_nitrfg, &
         & niupa => s_cplni_niupa, niupax => s_cplni_niupax, niupb => s_cplni_niupb, niupbx => s_cplni_niupbx, &
         & nmxrat => s_cplni_nmxrat, nsdif => s_cplni_nsdif, nuptfg => s_cplni_nuptfg, nuptfm => s_cplni_nuptfm, &
         & nuptg => s_cplni_nuptg, nuptgt => s_cplni_nuptgt, nuptgx => s_cplni_nuptgx, nwcnt => s_cplni_nwcnt, &
         & nxtmon => s_cplni_nxtmon, nyldpm => s_cplni_nyldpm, ornmn => s_cplni_ornmn, ornmnx => s_cplni_ornmnx, &
         & osdnfp => s_cplni_osdnfp, ounits => s_cplni_ounits, perbfg => s_cplni_perbfg, perpfg => s_cplni_perpfg, &
         & pestfg => s_cplni_pestfg, pflag => s_cplni_pflag, phosfg => s_cplni_phosfg, pivl => s_cplni_pivl, &
         & pivlno => s_cplni_pivlno, poamfp => s_cplni_poamfp, ponfp => s_cplni_ponfp, ponh4 => s_cplni_ponh4, &
         & ponifp => s_cplni_ponifp, ponitr => s_cplni_ponitr, pono3 => s_cplni_pono3, poonfp => s_cplni_poonfp, &
         & poorn => s_cplni_poorn, pqalfg => s_cplni_pqalfg, prec => s_cplni_prec, precfp => s_cplni_precfp, &
         & pstfg => s_cplni_pstfg, pswcnt => s_cplni_pswcnt, punit => s_cplni_punit, pwatfg => s_cplni_pwatfg, &
         & pwgfg => s_cplni_pwgfg, pyrend => s_cplni_pyrend, refron => s_cplni_refron, retagn => s_cplni_retagn, &
         & rfronx => s_cplni_rfronx, rtagnx => s_cplni_rtagnx, rtlbn => s_cplni_rtlbn, rtlbnx => s_cplni_rtlbnx, &
         & rtlln => s_cplni_rtlln, rtllnx => s_cplni_rtllnx, rtrbn => s_cplni_rtrbn, rtrbnx => s_cplni_rtrbnx, &
         & rtrln => s_cplni_rtrln, rtrlnx => s_cplni_rtrlnx, sanufm => s_cplni_sanufm, scsatn => s_cplni_scsatn, &
         & sdnfp => s_cplni_sdnfp, sedfg => s_cplni_sedfg, sedn => s_cplni_sedn, skiamm => s_cplni_skiamm, &
         & skinim => s_cplni_skinim, skpln => s_cplni_skpln, skplnm => s_cplni_skplnm, skrbnm => s_cplni_skrbnm, &
         & skrlnm => s_cplni_skrlnm, sksatn => s_cplni_sksatn, skuamm => s_cplni_skuamm, skunim => s_cplni_skunim, &
         & skvol => s_cplni_skvol, slme => s_cplni_slme, slsm => s_cplni_slsm, sltfp => s_cplni_sltfp, &
         & sltmp => s_cplni_sltmp, sn => s_cplni_sn, sndfc => s_cplni_sndfc, snfp => s_cplni_snfp, &
         & snif => s_cplni_snif, snowfg => s_cplni_snowfg, snpm => s_cplni_snpm, snrxf => s_cplni_snrxf, &
         & snuptg => s_cplni_snuptg, snuptm => s_cplni_snuptm, soild => s_cplni_soild, soilm => s_cplni_soilm, &
         & sornpm => s_cplni_sornpm, sosdfp => s_cplni_sosdfp, sosed => s_cplni_sosed, sosedn => s_cplni_sosedn, &
         & spafp => s_cplni_spafp, spaknd => s_cplni_spaknd, spivl => s_cplni_spivl, spnund => s_cplni_spnund, &
         & spnutg => s_cplni_spnutg, spopno => s_cplni_spopno, spout => s_cplni_spout, ssams => s_cplni_ssams, &
         & ssamsx => s_cplni_ssamsx, ssno3 => s_cplni_ssno3, ssno3x => s_cplni_ssno3x, sssln => s_cplni_sssln, &
         & ssslnx => s_cplni_ssslnx, sssrn => s_cplni_sssrn, sssrnx => s_cplni_sssrnx, stfg => s_cplni_stfg, &
         & surs => s_cplni_surs, tdnifp => s_cplni_tdnifp, thvol => s_cplni_thvol, timfg => s_cplni_timfg, &
         & tn => s_cplni_tn, tndfc => s_cplni_tndfc, tnfp => s_cplni_tnfp, tnit => s_cplni_tnit, &
         & tnitfp => s_cplni_tnitfp, tntfp => s_cplni_tntfp, totn => s_cplni_totn, totnit => s_cplni_totnit, &
         & tracfg => s_cplni_tracfg, trfvol => s_cplni_trfvol, tsams => s_cplni_tsams, tsamsx => s_cplni_tsamsx, &
         & tsno3 => s_cplni_tsno3, tsno3x => s_cplni_tsno3x, tssln => s_cplni_tssln, tsslnx => s_cplni_tsslnx, &
         & tssrn => s_cplni_tssrn, tssrnx => s_cplni_tssrnx, uanufm => s_cplni_uanufm, ucsatn => s_cplni_ucsatn, &
         & ukiamm => s_cplni_ukiamm, ukinim => s_cplni_ukinim, ukpln => s_cplni_ukpln, ukplnm => s_cplni_ukplnm, &
         & ukrbnm => s_cplni_ukrbnm, ukrlnm => s_cplni_ukrlnm, uksatn => s_cplni_uksatn, ukuamm => s_cplni_ukuamm, &
         & ukunim => s_cplni_ukunim, ukvol => s_cplni_ukvol, ulsm => s_cplni_ulsm, ultfp => s_cplni_ultfp, &
         & ultmp => s_cplni_ultmp, un => s_cplni_un, undfc => s_cplni_undfc, unfp => s_cplni_unfp, &
         & unit => s_cplni_unit, unpm => s_cplni_unpm, unrxf => s_cplni_unrxf, unuptg => s_cplni_unuptg, &
         & unuptm => s_cplni_unuptm, uornpm => s_cplni_uornpm, upnutg => s_cplni_upnutg, uunits => s_cplni_uunits, &
         & uzs => s_cplni_uzs, vnprfg => s_cplni_vnprfg, vnutfg => s_cplni_vnutfg, wiltpt => s_cplni_wiltpt, &
         & yr => s_cplni_yr, maxosv, mxcat, mxcusr, &
         & mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & aanufm, acsatn, agfg, aggtfg, agplnx, agpltn, agws, airtfg, &
         & akiamm, akinim, akpln, akplnm, akrbnm, aksatn, akuamm, akunim, &
         & akvol, alpnfg, alsm, amimb, amimbx, amnit, amnitx, amupa, &
         & amupax, amupb, amupbx, amvofg, amvol, amvolx, amvopm, an, &
         & andfc, anfp, anpm, anrxf, anuptg, anuptm, anutf, aornpm, &
         & apnutg, asvec, bflag, bivl, bivln, bivlno, bnprfm, bnumn, &
         & bunit, byrend, civln, cnumn, crpdat, crpday, crpfrc, datim, &
         & day, dayfg, delt, delt5, delt60, denif, denifx, dum1, &
         & dum10, dum11, dum12, dum13, dum2, dum3, dum4, dum5, &
         & dum6, dum7, dum8, dum9, dumgen, dumper, dumw, ebyrfg, &
         & edayfg, emonfg, epyrfg, fixnfg, forafg, frac, fracfp, gnpm, &
         & hr, hrfg, in, infp, itmaxa, iunits, ivl, ivl1, &
         & kpln, kranm, kretan, kretbn, lanufm, lcsatn, lgtfp, lgtmp, &
         & liams, liamsx, lino3, lino3x, lisdnx, lisedn, lisln, lislnx, &
         & lisrn, lisrnx, litrnx, littrn, lkiamm, lkinim, lkpln, lkplnm, &
         & lkrbnm, lksatn, lkuamm, lkunim, lkvol, llsm, ln, lndfc, &
         & lnfp, lnpm, lnprfm, lnrxf, lnuptg, lnuptm, lornpm, lpnutg, &
         & lsid, lsno, lzs, messu, min, mon, msgfl, mst, &
         & mstfp, mstlfg, ncfx1, ncfx10, ncfx11, ncfx12, ncfx13, ncfx14, &
         & ncfx15, ncfx16, ncfx17, ncfx18, ncfx19, ncfx2, ncfx20, ncfx21, &
         & ncfx22, ncfx23, ncfx24, ncfx25, ncfx26, ncfx27, ncfx28, ncfx3, &
         & ncfx4, ncfx5, ncfx6, ncfx7, ncfx8, ncfx9, ncrp, nday, &
         & ndays, ndfct, ndfctx, necnt, nfixfp, nfixfx, niacfp, niacnm, &
         & niaddr, niaddx, niadep, niadfg, niadpx, niadwt, niadwx, niaffp, &
         & niafxm, niimb, niimbx, nitfg, nitif, nitifx, nitlif, nitrfg, &
         & niupa, niupax, niupb, niupbx, nmxrat, nsdif, nuptfg, nuptfm, &
         & nuptg, nuptgt, nuptgx, nwcnt, nxtmon, nyldpm, ornmn, ornmnx, &
         & osdnfp, ounits, perbfg, perpfg, pestfg, pflag, phosfg, pivl, &
         & pivlno, poamfp, ponfp, ponh4, ponifp, ponitr, pono3, poonfp, &
         & poorn, pqalfg, prec, precfp, pstfg, pswcnt, punit, pwatfg, &
         & pwgfg, pyrend, refron, retagn, rfronx, rtagnx, rtlbn, rtlbnx, &
         & rtlln, rtllnx, rtrbn, rtrbnx, rtrln, rtrlnx, sanufm, scsatn, &
         & sdnfp, sedfg, sedn, skiamm, skinim, skpln, skplnm, skrbnm, &
         & skrlnm, sksatn, skuamm, skunim, skvol, slme, slsm, sltfp, &
         & sltmp, sn, sndfc, snfp, snif, snowfg, snpm, snrxf, &
         & snuptg, snuptm, soild, soilm, sornpm, sosdfp, sosed, sosedn, &
         & spafp, spaknd, spivl, spnund, spnutg, spopno, spout, ssams, &
         & ssamsx, ssno3, ssno3x, sssln, ssslnx, sssrn, sssrnx, stfg, &
         & surs, tdnifp, thvol, timfg, tn, tndfc, tnfp, tnit, &
         & tnitfp, tntfp, totn, totnit, tracfg, trfvol, tsams, tsamsx, &
         & tsno3, tsno3x, tssln, tsslnx, tssrn, tssrnx, uanufm, ucsatn, &
         & ukiamm, ukinim, ukpln, ukplnm, ukrbnm, ukrlnm, uksatn, ukuamm, &
         & ukunim, ukvol, ulsm, ultfp, ultmp, un, undfc, unfp, &
         & unit, unpm, unrxf, unuptg, unuptm, uornpm, upnutg, uunits, &
         & uzs, vnprfg, vnutfg, wiltpt, yr, maxosv, mxcat, mxcusr, &
         & mxexit
END MODULE hspf_scratch_cplni

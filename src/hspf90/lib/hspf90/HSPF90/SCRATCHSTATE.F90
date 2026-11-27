MODULE hspf_scratch_state
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INCLUDE 'PHCAT.INC'
   INCLUDE 'PMXEXI.INC'
   INCLUDE 'PMXOSV.INC'
   INTEGER, PARAMETER :: scratch_storage_words = 10500000
   INTEGER :: hspf_scratch_storage(scratch_storage_words)
   ! Preserve the legacy block identity so TSS and module scratch views alias.
   INTEGER, PARAMETER, PUBLIC :: scrsiz = 518000, scrsz2 = 259000
   INTEGER, PUBLIC :: ipad(scrsiz)
   REAL, PUBLIC :: pad(scrsiz)
   REAL(KIND=REAL64), PUBLIC :: dppad(scrsz2)
   ! CBMPR.INC
   INTEGER, PUBLIC :: s_cbmpr_bmpid(5), s_cbmpr_bmptyp, s_cbmpr_ncons, s_cbmpr_ngqual, &
         s_cbmpr_ncats, s_cbmpr_nacid, s_cbmpr_pflag(10), s_cbmpr_bflag(10), s_cbmpr_pivl, &
         s_cbmpr_bivl, s_cbmpr_pyrend, s_cbmpr_byrend, s_cbmpr_bmppfg, s_cbmpr_bmpbfg, &
         s_cbmpr_messu, s_cbmpr_msgfl, s_cbmpr_bmpno, s_cbmpr_duma(2), s_cbmpr_uunits, &
         s_cbmpr_iunits, s_cbmpr_ounits, s_cbmpr_punit(2), s_cbmpr_bunit(2), s_cbmpr_nday(12), &
         s_cbmpr_ndays, s_cbmpr_hrfg, s_cbmpr_dayfg, s_cbmpr_stfg, s_cbmpr_edayfg, s_cbmpr_emonfg, &
         s_cbmpr_epyrfg, s_cbmpr_ebyrfg, s_cbmpr_yr, s_cbmpr_mon, s_cbmpr_day, s_cbmpr_hr, &
         s_cbmpr_min, s_cbmpr_ivl, s_cbmpr_ivl1, s_cbmpr_pivlno, s_cbmpr_bivlno, s_cbmpr_nxtmon, &
         s_cbmpr_spafp, s_cbmpr_spaknd, s_cbmpr_spivl, s_cbmpr_spopno, s_cbmpr_spout, &
         s_cbmpr_spnund, s_cbmpr_ivolfp, s_cbmpr_rcvolx, s_cbmpr_civlfp(mxcat), s_cbmpr_rccvfp(&
         mxcat), &
         s_cbmpr_volffg, s_cbmpr_rovfp, s_cbmpr_crovfp(mxcat), s_cbmpr_rmvfp, &
         s_cbmpr_crmvfp(mxcat), s_cbmpr_icnfp(10), s_cbmpr_rccnfp(10), s_cbmpr_conffg(10), &
         s_cbmpr_rocnfp(10), s_cbmpr_rmcnfp(10), s_cbmpr_ihtfp, s_cbmpr_rchtfp, s_cbmpr_htffg, &
         s_cbmpr_rohtfp, s_cbmpr_rmhtfp, s_cbmpr_isedfp(3), s_cbmpr_rcsdfp(3), s_cbmpr_sedffg(3), &
         s_cbmpr_rosdfp(3), s_cbmpr_rmsdfp(3), s_cbmpr_idqfp(3), s_cbmpr_rcdqfp(3), &
         s_cbmpr_isqfp(3, 3), &
         s_cbmpr_rcsqfp(3, 3), s_cbmpr_gqffg(12), s_cbmpr_rodqfp(3), s_cbmpr_rosqfp(3, 3), &
         s_cbmpr_rmdqfp(3), s_cbmpr_rmsqfp(3, 3), s_cbmpr_ioxfp(2), s_cbmpr_rcoxfp(2), &
         s_cbmpr_oxffg(2), s_cbmpr_rooxfp(2), s_cbmpr_rmoxfp(2), s_cbmpr_idnutx(4), s_cbmpr_rcdnux(&
         4), &
         s_cbmpr_isnutx(3, 2), s_cbmpr_rcsnux(3, 2), s_cbmpr_nutffg(10), s_cbmpr_rodnux(4), &
         s_cbmpr_rosnux(3, 2), s_cbmpr_rmdnux(4), s_cbmpr_rmsnux(3, 2), s_cbmpr_iplkfp(5), &
         s_cbmpr_rcpkfp(5), s_cbmpr_plkffg(5), s_cbmpr_roplkx(5), s_cbmpr_rmplkx(5)
   INTEGER, PUBLIC :: s_cbmpr_iphfp(2), s_cbmpr_rcphfp(2), s_cbmpr_phffg(2), s_cbmpr_rophfp(2), &
         s_cbmpr_rmphfp(2), s_cbmpr_iacidx(7), s_cbmpr_rcacix(7), s_cbmpr_aciffg(7), s_cbmpr_roacix&
         (7), &
         s_cbmpr_rmacix(7)
   REAL, PUBLIC :: s_cbmpr_delt, s_cbmpr_hyif(5), s_cbmpr_hyifc(mxcat, 5), s_cbmpr_volfrm(12), &
         s_cbmpr_volfrc, s_cbmpr_hyof(5), s_cbmpr_hyofc(mxcat, 5), s_cbmpr_hyrf(5), s_cbmpr_hyrfc(&
         mxcat, 5), &
         s_cbmpr_cnif(10, 5), s_cbmpr_confrm(12, 10), s_cbmpr_conid(5, 10), &
         s_cbmpr_cqtyid(2, 10), s_cbmpr_confrc(10), s_cbmpr_cnof(10, 5), s_cbmpr_cnrf(10, 5), &
         s_cbmpr_htif(5), s_cbmpr_htfrm(12), s_cbmpr_htfrc, s_cbmpr_htof(5), s_cbmpr_htrf(5), &
         s_cbmpr_sdif(3, 5), s_cbmpr_sedfrm(12, 3), s_cbmpr_sedfrc(3), s_cbmpr_sdof(3, 5), &
         s_cbmpr_sdrf(3, 5), s_cbmpr_gqdif(3, 5), s_cbmpr_gqsif(3, 3, 5), s_cbmpr_gqdfrm(12, 3), &
         s_cbmpr_gqsfrm(12, 3, 3), s_cbmpr_gqid(5, 3), s_cbmpr_gqtyid(2, 3), s_cbmpr_gqdfrc(3), &
         s_cbmpr_gqsfrc(3, 3), s_cbmpr_gqdof(3, 5), s_cbmpr_gqsof(3, 3, 5), s_cbmpr_gqdrf(3, 5), &
         s_cbmpr_gqsrf(3, 3, 5), s_cbmpr_oxif(2, 5), s_cbmpr_oxfrm(12, 2), s_cbmpr_oxfrc(2), &
         s_cbmpr_oxof(2, 5), s_cbmpr_oxrf(2, 5), s_cbmpr_dnuif(4, 5), s_cbmpr_snuif(3, 2, 5), &
         s_cbmpr_dnufrm(12, 4), s_cbmpr_snufrm(12, 3, 2), s_cbmpr_dnufrc(4), s_cbmpr_snufrc(3, 2), &
         s_cbmpr_dnuof(4, 5), s_cbmpr_snuof(3, 2, 5), s_cbmpr_dnurf(4, 5), s_cbmpr_snurf(3, 2, 5), &
         s_cbmpr_pkif(5, 5), s_cbmpr_plkfrm(12, 5), s_cbmpr_plkfrc(5), s_cbmpr_pkof(5, 5), &
         s_cbmpr_pkrf(5, 5), s_cbmpr_phif(2, 5), s_cbmpr_phfrm(12, 2), s_cbmpr_phfrc(2), &
         s_cbmpr_phof(2, 5), s_cbmpr_phrf(2, 5), s_cbmpr_acif(7, 5), s_cbmpr_acifrm(12, 7), &
         s_cbmpr_acifrc(7), s_cbmpr_acof(7, 5), s_cbmpr_acrf(7, 5)
   INTEGER, PUBLIC :: s_cbmpr_dumbmp(14175)
   INTEGER, PUBLIC :: s_cbmpr_asvec(1), s_cbmpr_unit(7), s_cbmpr_timfg(6), s_cbmpr_datim(5)
   REAL, PUBLIC :: s_cbmpr_ivol, s_cbmpr_civol(mxcat), s_cbmpr_rovol, s_cbmpr_crovol(mxcat), &
         s_cbmpr_rmvol, s_cbmpr_crmvol(mxcat), s_cbmpr_icon(10), s_cbmpr_rocon(10), s_cbmpr_rmcon(&
         10), &
         s_cbmpr_iheat, s_cbmpr_roheat, s_cbmpr_rmheat, s_cbmpr_ised(3), s_cbmpr_rosed(3), &
         s_cbmpr_rmsed(3), s_cbmpr_idqal(3), s_cbmpr_isqal(3, 3), s_cbmpr_rodqal(3), s_cbmpr_rosqal&
         (3, 3), &
         s_cbmpr_rmdqal(3), s_cbmpr_rmsqal(3, 3), s_cbmpr_iox(2), s_cbmpr_roox(2), &
         s_cbmpr_rmox(2), s_cbmpr_idnut(4), s_cbmpr_isnut(3, 2), s_cbmpr_rodnut(4), s_cbmpr_rosnut(&
         3, 2), &
         s_cbmpr_rmdnut(4), s_cbmpr_rmsnut(3, 2), s_cbmpr_iplk(5), s_cbmpr_roplk(5), &
         s_cbmpr_rmplk(5), s_cbmpr_iph(2), s_cbmpr_roph(2), s_cbmpr_rmph(2), s_cbmpr_iacid(7), &
         s_cbmpr_roacid(7), s_cbmpr_rmacid(7)
   ! CCOPY.INC
   INTEGER, PUBLIC :: s_ccopy_copyno, s_ccopy_npt, s_ccopy_nmn, s_ccopy_messu, s_ccopy_nday(12), &
         s_ccopy_yr, s_ccopy_mon, s_ccopy_day, s_ccopy_hr, s_ccopy_min, s_ccopy_ndays, &
         s_ccopy_spafp, s_ccopy_spaknd, s_ccopy_spivl, s_ccopy_spopno, s_ccopy_spout, &
         s_ccopy_uunits, s_ccopy_iptfp(20), s_ccopy_imnfp(20), s_ccopy_optfp(20), s_ccopy_omnfp(20)&
         , &
         s_ccopy_spnund
   REAL, PUBLIC :: s_ccopy_delt, s_ccopy_ptval(20), s_ccopy_mnval(20)
   INTEGER, PUBLIC :: s_ccopy_dumcop(17850)
   INTEGER, PUBLIC :: s_ccopy_asvec(1), s_ccopy_numbr(2), s_ccopy_datim(5)
   ! CDISP.INC
   INTEGER, PUBLIC :: s_cdisp_title(7), s_cdisp_tran(1), s_cdisp_pivl, s_cdisp_digit1, &
         s_cdisp_file1, s_cdisp_pyrfg, s_cdisp_digit2, s_cdisp_file2, s_cdisp_pyrend, s_cdisp_duma(&
         13), &
         s_cdisp_uunits, s_cdisp_pshfg, s_cdisp_pdelt, s_cdisp_nivl, s_cdisp_dispno, &
         s_cdisp_nday(12), s_cdisp_trncod, s_cdisp_msgfl, s_cdisp_messu, s_cdisp_fmt1(16), &
         s_cdisp_fmt2(30), s_cdisp_fmt3(30), s_cdisp_fmt4(30), s_cdisp_fmt5(30), s_cdisp_months(2, &
         12), s_cdisp_ivlday, s_cdisp_hrspan(2), s_cdisp_daspan(2), s_cdisp_mnspan(2), s_cdisp_yr, &
         s_cdisp_mon, s_cdisp_day, s_cdisp_hr, s_cdisp_min, s_cdisp_ivl, s_cdisp_ivl1, &
         s_cdisp_ndays, s_cdisp_pivlno, s_cdisp_nxtmon, s_cdisp_hrfg, s_cdisp_dayfg, s_cdisp_edayfg&
         , &
         s_cdisp_emonfg, s_cdisp_epyrfg, s_cdisp_ifp
   REAL, PUBLIC :: s_cdisp_blankr, s_cdisp_stval, s_cdisp_delt, s_cdisp_a, s_cdisp_b, &
         s_cdisp_thrsh1, s_cdisp_thrsh2, s_cdisp_data(60, 31), s_cdisp_dyval(31, 12)
   INTEGER, PUBLIC :: s_cdisp_dumdis(15530)
   INTEGER, PUBLIC :: s_cdisp_asvec(1), s_cdisp_info1(15), s_cdisp_datim(5)
   REAL, PUBLIC :: s_cdisp_info2(4)
   ! CDURA.INC
   INTEGER, PUBLIC :: s_cdura_title(10), s_cdura_ndur, s_cdura_nlev, s_cdura_prfg, s_cdura_punit, &
         s_cdura_lcnum, s_cdura_lcout, s_cdura_m, s_cdura_messu, s_cdura_duma(10), s_cdura_uunits, &
         s_cdura_msgfl, s_cdura_pivl, s_cdura_pyrend, s_cdura_durat(10), s_cdura_durano, &
         s_cdura_nday(12), s_cdura_datims(5), s_cdura_datime(5), s_cdura_yr, s_cdura_mon, &
         s_cdura_day, s_cdura_hr, s_cdura_min, s_cdura_sesons(5), s_cdura_sesone(5), s_cdura_ivl, &
         s_cdura_ivl1, s_cdura_ndays, s_cdura_pivlno, s_cdura_sesfg, s_cdura_dsfp, s_cdura_num, &
         s_cdura_laspos, s_cdura_lasneg, s_cdura_curpos, s_cdura_curneg, s_cdura_lgtpos(22), &
         s_cdura_lgtneg(22), s_cdura_lgtnw, s_cdura_lctsct(10, 5), s_cdura_lctsto(5), &
         s_cdura_lctiml(10, 5), s_cdura_lclev(10, 5)
   REAL, PUBLIC :: s_cdura_level(22), s_cdura_delt, s_cdura_sum, s_cdura_sumsq, s_cdura_mean, &
         s_cdura_max, s_cdura_minim, s_cdura_frqpos(10, 22), s_cdura_frqneg(10, 22), s_cdura_frqnw(&
         10), &
         s_cdura_spos(10, 22), s_cdura_sneg(10, 22), s_cdura_snw(10), s_cdura_sqpos(10, 22), &
         s_cdura_sqneg(10, 22), s_cdura_sqnw(10), s_cdura_mpos(10, 22), s_cdura_mneg(10, 22), &
         s_cdura_mnw(10), s_cdura_ptpos(10, 22), s_cdura_ptneg(10, 22), s_cdura_ptnw(10), &
         s_cdura_pt1pos(10, 22), s_cdura_pt1neg(10, 22), s_cdura_pt1nw(10), s_cdura_lcconc(10, 5)
   INTEGER, PUBLIC :: s_cdura_dumdur(14931)
   INTEGER, PUBLIC :: s_cdura_asvec(1), s_cdura_gendat(16), s_cdura_datim(5), s_cdura_season(10), &
         s_cdura_lgtnw1(1)
   ! CGENE.INC
   INTEGER, PUBLIC :: s_cgene_messu, s_cgene_msgfl, s_cgene_genrno, s_cgene_nday(12), s_cgene_yr, &
         s_cgene_mon, s_cgene_day, s_cgene_hr, s_cgene_min, s_cgene_ndays, s_cgene_spafp, &
         s_cgene_spaknd, s_cgene_spivl, s_cgene_spopno, s_cgene_spout, s_cgene_spnund, &
         s_cgene_uunits, s_cgene_opcode, s_cgene_nterms, s_cgene_ivl, s_cgene_ivl1, s_cgene_nts, &
         s_cgene_dsfp1(20), s_cgene_dsfp2(20), s_cgene_dsfp3(20)
   REAL, PUBLIC :: s_cgene_delt, s_cgene_k(7), s_cgene_sum(20)
   INTEGER, PUBLIC :: s_cgene_dumgen(17879)
   INTEGER, PUBLIC :: s_cgene_asvec(1), s_cgene_datim(5)
   ! CILGE.INC
   INTEGER, PUBLIC :: s_cilge_airtfg, s_cilge_snowfg, s_cilge_iwatfg, s_cilge_sldfg, s_cilge_iwgfg, &
         s_cilge_iqalfg, s_cilge_dumz(7), s_cilge_pflag(6), s_cilge_bflag(6), s_cilge_dumy(12), &
         s_cilge_pivl, s_cilge_bivl, s_cilge_pyrend, s_cilge_byrend, s_cilge_imppfg, s_cilge_impbfg&
         , &
         s_cilge_uunits, s_cilge_iunits, s_cilge_ounits, s_cilge_punit(2), s_cilge_bunit(2), &
         s_cilge_messu, s_cilge_msgfl, s_cilge_lsno, s_cilge_lsid(5), s_cilge_dumx(1), s_cilge_nday&
         (12), &
         s_cilge_ndays, s_cilge_dumw(2), s_cilge_hrfg, s_cilge_dayfg, s_cilge_stfg, &
         s_cilge_edayfg, s_cilge_emonfg, s_cilge_epyrfg, s_cilge_ebyrfg, s_cilge_yr, s_cilge_mon, &
         s_cilge_day, s_cilge_hr, s_cilge_min, s_cilge_ivl, s_cilge_ivl1, s_cilge_pivlno, &
         s_cilge_bivlno, s_cilge_nxtmon, s_cilge_spafp, s_cilge_spaknd, s_cilge_spivl, &
         s_cilge_spopno, s_cilge_spout, s_cilge_spnund, s_cilge_dumgen(13)
   REAL, PUBLIC :: s_cilge_delt, s_cilge_delt60
   INTEGER, PUBLIC :: s_cilge_dumimp(17888)
   INTEGER, PUBLIC :: s_cilge_asvec(6), s_cilge_unit(7), s_cilge_timfg(6), s_cilge_datim(5)
   ! CILIG.INC
   INTEGER, PUBLIC :: s_cilig_airtfg, s_cilig_snowfg, s_cilig_iwatfg, s_cilig_sldfg, s_cilig_iwgfg, &
         s_cilig_iqalfg, s_cilig_dumz(7), s_cilig_pflag(6), s_cilig_bflag(6), s_cilig_dumy(12), &
         s_cilig_pivl, s_cilig_bivl, s_cilig_pyrend, s_cilig_byrend, s_cilig_imppfg, s_cilig_impbfg&
         , &
         s_cilig_uunits, s_cilig_iunits, s_cilig_ounits, s_cilig_punit(2), s_cilig_bunit(2), &
         s_cilig_messu, s_cilig_msgfl, s_cilig_lsno, s_cilig_lsid(5), s_cilig_dumx(1), s_cilig_nday&
         (12), &
         s_cilig_ndays, s_cilig_dumw(2), s_cilig_hrfg, s_cilig_dayfg, s_cilig_stfg, &
         s_cilig_edayfg, s_cilig_emonfg, s_cilig_epyrfg, s_cilig_ebyrfg, s_cilig_yr, s_cilig_mon, &
         s_cilig_day, s_cilig_hr, s_cilig_min, s_cilig_ivl, s_cilig_ivl1, s_cilig_pivlno, &
         s_cilig_bivlno, s_cilig_nxtmon, s_cilig_spafp, s_cilig_spaknd, s_cilig_spivl, &
         s_cilig_spopno, s_cilig_spout, s_cilig_spnund, s_cilig_dumgen(13), s_cilig_airtfp, &
         s_cilig_wyfp, s_cilig_slifp, s_cilig_csnofg, s_cilig_sofp, s_cilig_slitfp, s_cilig_sldofp, &
         s_cilig_slcofp, s_cilig_wtfvfg, s_cilig_sotfp, s_cilig_sodofp, s_cilig_socdfp, &
         s_cilig_sohtfp, s_cilig_sodomx, s_cilig_socdmx
   REAL, PUBLIC :: s_cilig_delt, s_cilig_delt60, s_cilig_airtmp, s_cilig_sncf1(5, 5), s_cilig_iwif(&
         5), &
         s_cilig_iwcf1(4, 5), s_cilig_slitmp, s_cilig_slidox, s_cilig_slico2, s_cilig_elevgc, &
         s_cilig_awtfm(12), s_cilig_bwtfm(12), s_cilig_lifac(2), s_cilig_airtc, s_cilig_sotmp, &
         s_cilig_sodox, s_cilig_soco2, s_cilig_awtf, s_cilig_bwtf, s_cilig_igcf1(3, 5)
   INTEGER, PUBLIC :: s_cilig_dum1(29), s_cilig_dum2, s_cilig_dum3(133), s_cilig_dum4(14), &
         s_cilig_dum5(2), s_cilig_dum6, s_cilig_dum7, s_cilig_dum8(51), s_cilig_dum9(13), &
         s_cilig_dum10(49), s_cilig_dumimp(17477)
   INTEGER, PUBLIC :: s_cilig_asvec(6), s_cilig_unit(7), s_cilig_timfg(6), s_cilig_datim(5), &
         s_cilig_igst1x(3), s_cilig_igcf1x(3)
   REAL, PUBLIC :: s_cilig_wyield, s_cilig_surli, s_cilig_suro, s_cilig_igst1(3), s_cilig_soht, &
         s_cilig_sodoxm, s_cilig_soco2m
   ! CILIQ.INC
   INTEGER, PUBLIC :: s_ciliq_mxqual, s_ciliq_mxqal2
   PARAMETER(s_ciliq_mxqual=10)
   PARAMETER(s_ciliq_mxqal2=20)
   INTEGER, PUBLIC :: s_ciliq_airtfg, s_ciliq_snowfg, s_ciliq_iwatfg, s_ciliq_sldfg, s_ciliq_iwgfg, &
         s_ciliq_iqalfg, s_ciliq_dumz(7), s_ciliq_pflag(6), s_ciliq_bflag(6), s_ciliq_dumy(12), &
         s_ciliq_pivl, s_ciliq_bivl, s_ciliq_pyrend, s_ciliq_byrend, s_ciliq_imppfg, s_ciliq_impbfg&
         , &
         s_ciliq_uunits, s_ciliq_iunits, s_ciliq_ounits, s_ciliq_punit(2), s_ciliq_bunit(2), &
         s_ciliq_messu, s_ciliq_msgfl, s_ciliq_lsno, s_ciliq_lsid(5), s_ciliq_dumx(1), s_ciliq_nday&
         (12), &
         s_ciliq_ndays, s_ciliq_dumw(2), s_ciliq_hrfg, s_ciliq_dayfg, s_ciliq_stfg, &
         s_ciliq_edayfg, s_ciliq_emonfg, s_ciliq_epyrfg, s_ciliq_ebyrfg, s_ciliq_yr, s_ciliq_mon, &
         s_ciliq_day, s_ciliq_hr, s_ciliq_min, s_ciliq_ivl, s_ciliq_ivl1, s_ciliq_pivlno, &
         s_ciliq_bivlno, s_ciliq_nxtmon, s_ciliq_spafp, s_ciliq_spaknd, s_ciliq_spivl, &
         s_ciliq_spopno, s_ciliq_spout, s_ciliq_spnund, s_ciliq_dumgen(13), s_ciliq_precfp, &
         s_ciliq_slifp, s_ciliq_sofp, s_ciliq_slsdfp, s_ciliq_sosdfp, s_ciliq_sliqox(s_ciliq_mxqual&
         ), &
         s_ciliq_sliqsx(s_ciliq_mxqual), s_ciliq_iqaffp(s_ciliq_mxqual), s_ciliq_iqacfp(&
         s_ciliq_mxqual), &
         s_ciliq_nqual, s_ciliq_nqsd, s_ciliq_nqof, s_ciliq_iqadfg(s_ciliq_mxqal2), s_ciliq_qsdfg(&
         s_ciliq_mxqual), s_ciliq_qsdfp(s_ciliq_mxqual), s_ciliq_vpfwfg(s_ciliq_mxqual), &
         s_ciliq_qsofg(&
         s_ciliq_mxqual), s_ciliq_qsofp(s_ciliq_mxqual), &
         s_ciliq_vqofg(s_ciliq_mxqual), s_ciliq_qualid(3, s_ciliq_mxqual), s_ciliq_qtyid(1, &
         s_ciliq_mxqual), s_ciliq_sqofp(s_ciliq_mxqual), s_ciliq_soqspx(s_ciliq_mxqual), &
         s_ciliq_soqsfp(s_ciliq_mxqual), s_ciliq_soqofp(s_ciliq_mxqual), s_ciliq_soqocx(&
         s_ciliq_mxqual), &
         s_ciliq_soqfp(s_ciliq_mxqual), s_ciliq_soqcfp(s_ciliq_mxqual), &
         s_ciliq_iqaddx(s_ciliq_mxqual), s_ciliq_iqadwx(s_ciliq_mxqual), s_ciliq_iqadpx(&
         s_ciliq_mxqual)
   REAL, PUBLIC :: s_ciliq_delt, s_ciliq_delt60, s_ciliq_snif(5), s_ciliq_iwif(5), s_ciliq_iwcf1(4, &
         5), s_ciliq_sldif(5), s_ciliq_sdcf1(5), s_ciliq_lifac(2), s_ciliq_iqif(s_ciliq_mxqual, 5), &
         s_ciliq_sliqsp(s_ciliq_mxqual), s_ciliq_iqafxm(12, s_ciliq_mxqual), s_ciliq_iqacnm(12, &
         s_ciliq_mxqual), s_ciliq_potfwm(12, s_ciliq_mxqual), s_ciliq_acqopm(12, s_ciliq_mxqual), &
         s_ciliq_remqom(12, s_ciliq_mxqual), s_ciliq_wsfac(s_ciliq_mxqual), s_ciliq_sqo(&
         s_ciliq_mxqual), &
         s_ciliq_potfw(s_ciliq_mxqual), s_ciliq_acqop(s_ciliq_mxqual), &
         s_ciliq_remqop(s_ciliq_mxqual), s_ciliq_soqsp(s_ciliq_mxqual), s_ciliq_iqcf1(&
         s_ciliq_mxqual, 5), &
         s_ciliq_iqcf2(s_ciliq_mxqual, 5), s_ciliq_soqoc(s_ciliq_mxqual), &
         s_ciliq_soqual(s_ciliq_mxqual), s_ciliq_soqc(s_ciliq_mxqual), s_ciliq_iqcf3(s_ciliq_mxqual&
         , 5), &
         s_ciliq_iqcf4(s_ciliq_mxqual, 5), s_ciliq_iqadep(s_ciliq_mxqual)
   INTEGER, PUBLIC :: s_ciliq_dum1(3), s_ciliq_dum2(28), s_ciliq_dum3(170), s_ciliq_dum4, &
         s_ciliq_dum5(53), s_ciliq_dum6(13), s_ciliq_dum7(3), s_ciliq_dum8(34), s_ciliq_dum9(32), &
         s_ciliq_dum10(27), s_ciliq_dumimp(16254)
   INTEGER, PUBLIC :: s_ciliq_asvec(6), s_ciliq_unit(7), s_ciliq_timfg(6), s_ciliq_datim(5)
   REAL, PUBLIC :: s_ciliq_prec, s_ciliq_surli, s_ciliq_suro, s_ciliq_slsld, s_ciliq_sosld, &
         s_ciliq_sliqo(s_ciliq_mxqual), s_ciliq_soqs(s_ciliq_mxqual), s_ciliq_soqo(s_ciliq_mxqual), &
         s_ciliq_iqaddr(s_ciliq_mxqual), s_ciliq_iqadwt(s_ciliq_mxqual)
   ! CILIW.INC
   INTEGER, PUBLIC :: s_ciliw_airtfg, s_ciliw_snowfg, s_ciliw_iwatfg, s_ciliw_sldfg, s_ciliw_iwgfg, &
         s_ciliw_iqalfg, s_ciliw_dumz(7), s_ciliw_pflag(6), s_ciliw_bflag(6), s_ciliw_dumy(12), &
         s_ciliw_pivl, s_ciliw_bivl, s_ciliw_pyrend, s_ciliw_byrend, s_ciliw_imppfg, s_ciliw_impbfg&
         , &
         s_ciliw_uunits, s_ciliw_iunits, s_ciliw_ounits, s_ciliw_punit(2), s_ciliw_bunit(2), &
         s_ciliw_messu, s_ciliw_msgfl, s_ciliw_lsno, s_ciliw_lsid(5), s_ciliw_dumx(1), s_ciliw_nday&
         (12), &
         s_ciliw_ndays, s_ciliw_dumw(2), s_ciliw_hrfg, s_ciliw_dayfg, s_ciliw_stfg, &
         s_ciliw_edayfg, s_ciliw_emonfg, s_ciliw_epyrfg, s_ciliw_ebyrfg, s_ciliw_yr, s_ciliw_mon, &
         s_ciliw_day, s_ciliw_hr, s_ciliw_min, s_ciliw_ivl, s_ciliw_ivl1, s_ciliw_pivlno, &
         s_ciliw_bivlno, s_ciliw_nxtmon, s_ciliw_spafp, s_ciliw_spaknd, s_ciliw_spivl, &
         s_ciliw_spopno, s_ciliw_spout, s_ciliw_spnund, s_ciliw_dumgen(13), s_ciliw_precfp, &
         s_ciliw_airtfp, s_ciliw_icefg, s_ciliw_pifp, s_ciliw_snocfp, s_ciliw_wyfp, s_ciliw_rnffp, &
         s_ciliw_slifp, s_ciliw_petifp, s_ciliw_csnofg, s_ciliw_rtopfg, s_ciliw_vrsfg, &
         s_ciliw_vnnfg, s_ciliw_rtlifg, s_ciliw_smsfg, s_ciliw_fsmsfg, s_ciliw_iwwcnt(1), &
         s_ciliw_impsfp, s_ciliw_retsfp, s_ciliw_ssfp, s_ciliw_petafp, s_ciliw_supyfp, s_ciliw_sofp&
         , &
         s_ciliw_petfp, s_ciliw_ievfp, s_ciliw_surifp
   REAL, PUBLIC :: s_ciliw_delt, s_ciliw_delt60, s_ciliw_airtmp, s_ciliw_snif(5), s_ciliw_packi, &
         s_ciliw_snocov, s_ciliw_sncf1(5, 5), s_ciliw_rainf, s_ciliw_iwif(5), s_ciliw_petinp, &
         s_ciliw_lsur, s_ciliw_slsur, s_ciliw_petmax, s_ciliw_petmin, s_ciliw_retscm(12), &
         s_ciliw_nsurm(12), s_ciliw_rets, s_ciliw_surs, s_ciliw_iwst2, s_ciliw_iwst3(5), &
         s_ciliw_retsc, s_ciliw_nsur, s_ciliw_src, s_ciliw_dec, s_ciliw_iwcf1(4, 5), s_ciliw_iwcf2(&
         2, 5), &
         s_ciliw_reto, s_ciliw_suri
   INTEGER, PUBLIC :: s_ciliw_dum1(3), s_ciliw_dum2(25), s_ciliw_dum3, s_ciliw_dum4(7), &
         s_ciliw_dum5(77), s_ciliw_dum6(6), s_ciliw_dum7(22), s_ciliw_dum8(6), s_ciliw_dum9(5), &
         s_ciliw_dum10(10), s_ciliw_dum11(3), s_ciliw_dum12, s_ciliw_dumimp(17584)
   INTEGER, PUBLIC :: s_ciliw_asvec(6), s_ciliw_unit(7), s_ciliw_timfg(6), s_ciliw_datim(5), &
         s_ciliw_iwpm1(5)
   REAL, PUBLIC :: s_ciliw_prec, s_ciliw_wyield, s_ciliw_surli, s_ciliw_iwpm2(2), s_ciliw_iwpm3(2), &
         s_ciliw_iwst1(2), s_ciliw_imps, s_ciliw_supy, s_ciliw_suro, s_ciliw_pet, s_ciliw_impev, &
         s_ciliw_watin, s_ciliw_watdif
   ! CILSL.INC
   INTEGER, PUBLIC :: s_cilsl_airtfg, s_cilsl_snowfg, s_cilsl_iwatfg, s_cilsl_sldfg, s_cilsl_iwgfg, &
         s_cilsl_iqalfg, s_cilsl_dumz(7), s_cilsl_pflag(6), s_cilsl_bflag(6), s_cilsl_dumy(12), &
         s_cilsl_pivl, s_cilsl_bivl, s_cilsl_pyrend, s_cilsl_byrend, s_cilsl_imppfg, s_cilsl_impbfg&
         , &
         s_cilsl_uunits, s_cilsl_iunits, s_cilsl_ounits, s_cilsl_punit(2), s_cilsl_bunit(2), &
         s_cilsl_messu, s_cilsl_msgfl, s_cilsl_lsno, s_cilsl_lsid(5), s_cilsl_dumx(1), s_cilsl_nday&
         (12), &
         s_cilsl_ndays, s_cilsl_dumw(2), s_cilsl_hrfg, s_cilsl_dayfg, s_cilsl_stfg, &
         s_cilsl_edayfg, s_cilsl_emonfg, s_cilsl_epyrfg, s_cilsl_ebyrfg, s_cilsl_yr, s_cilsl_mon, &
         s_cilsl_day, s_cilsl_hr, s_cilsl_min, s_cilsl_ivl, s_cilsl_ivl1, s_cilsl_pivlno, &
         s_cilsl_bivlno, s_cilsl_nxtmon, s_cilsl_spafp, s_cilsl_spaknd, s_cilsl_spivl, &
         s_cilsl_spopno, s_cilsl_spout, s_cilsl_spnund, s_cilsl_dumgen(13), s_cilsl_precfp, &
         s_cilsl_snocfp, s_cilsl_rnffp, s_cilsl_ssfp, s_cilsl_sofp, s_cilsl_slsdfp, s_cilsl_vasdfg, &
         s_cilsl_vrsdfg, s_cilsl_sdopfg, s_cilsl_drydfg, s_cilsl_sldsfp, s_cilsl_sosdfp
   REAL, PUBLIC :: s_cilsl_delt, s_cilsl_delt60, s_cilsl_snif(5), s_cilsl_snocov, s_cilsl_rainf, &
         s_cilsl_surs, s_cilsl_iwcf1(4, 5), s_cilsl_sldif(5), s_cilsl_accsdm(12), &
         s_cilsl_remsdm(12), &
         s_cilsl_keim, s_cilsl_jeim, s_cilsl_slds, s_cilsl_accsdp, s_cilsl_remsdp, s_cilsl_sdcf1(5)
   INTEGER, PUBLIC :: s_cilsl_dum1(3), s_cilsl_dum2(28), s_cilsl_dum3(92), s_cilsl_dum4(29), &
         s_cilsl_dum5(40), s_cilsl_dum6(5), s_cilsl_dum7(45), s_cilsl_dum8(12), s_cilsl_dum9, &
         s_cilsl_dum10(13), s_cilsl_dum11(3), s_cilsl_dumimp(17538)
   INTEGER, PUBLIC :: s_cilsl_asvec(6), s_cilsl_unit(7), s_cilsl_timfg(6), s_cilsl_datim(5), &
         s_cilsl_sldpm1(3)
   REAL, PUBLIC :: s_cilsl_prec, s_cilsl_suro, s_cilsl_slsld, s_cilsl_sosld
   ! CMDUM.INC
   INTEGER, PUBLIC :: s_cmdum_asvec(1)
   ! CMOSV.INC
   INTEGER, PUBLIC :: s_cmosv_osv(maxosv)
   INTEGER, PUBLIC :: s_cmosv_asvec(2)
   REAL, PUBLIC :: s_cmosv_osvr(maxosv)
   ! CMUTS.INC
   INTEGER, PUBLIC :: s_cmuts_mutfl, s_cmuts_npt, s_cmuts_nmn, s_cmuts_nlines, s_cmuts_missfg, &
         s_cmuts_ncurv, s_cmuts_messu, s_cmuts_msgfl, s_cmuts_mutno, s_cmuts_duma(18), &
         s_cmuts_uunits, s_cmuts_pivl, s_cmuts_nday(12), s_cmuts_yr, s_cmuts_mon, s_cmuts_day, &
         s_cmuts_hr, s_cmuts_min, s_cmuts_ivl, s_cmuts_ivl1, s_cmuts_ndays, s_cmuts_pivlno, &
         s_cmuts_stfg, s_cmuts_ptfp(20), s_cmuts_mnfp(20)
   REAL, PUBLIC :: s_cmuts_filval, s_cmuts_delt, s_cmuts_val(20)
   INTEGER, PUBLIC :: s_cmuts_dummut(17887)
   INTEGER, PUBLIC :: s_cmuts_asvec(1), s_cmuts_mutinf(5), s_cmuts_datim(5)
   ! CPLAT.INC
   INTEGER, PUBLIC :: s_cplat_airtfg, s_cplat_snowfg, s_cplat_pwatfg, s_cplat_sedfg, s_cplat_pstfg, &
         s_cplat_pwgfg, s_cplat_pqalfg, s_cplat_mstlfg, s_cplat_pestfg, s_cplat_nitrfg, &
         s_cplat_phosfg, s_cplat_tracfg, s_cplat_agfg, s_cplat_pflag(12), s_cplat_bflag(12), &
         s_cplat_pivl, s_cplat_bivl, s_cplat_pyrend, s_cplat_byrend, s_cplat_perpfg, s_cplat_perbfg&
         , &
         s_cplat_uunits, s_cplat_iunits, s_cplat_ounits, s_cplat_punit(2), s_cplat_bunit(2), &
         s_cplat_messu, s_cplat_msgfl, s_cplat_lsno, s_cplat_lsid(5), s_cplat_nday(12), &
         s_cplat_ndays, s_cplat_dumw(2), s_cplat_hrfg, s_cplat_dayfg, s_cplat_stfg, s_cplat_edayfg, &
         s_cplat_emonfg, s_cplat_epyrfg, s_cplat_ebyrfg, s_cplat_yr, s_cplat_mon, s_cplat_day, &
         s_cplat_hr, s_cplat_min, s_cplat_ivl, s_cplat_ivl1, s_cplat_pivlno, s_cplat_bivlno, &
         s_cplat_nxtmon, s_cplat_spafp, s_cplat_spaknd, s_cplat_spivl, s_cplat_spopno, &
         s_cplat_spout, s_cplat_spnund, s_cplat_dumgen(13), s_cplat_gatfp, s_cplat_precfp, &
         s_cplat_airtfp
   REAL, PUBLIC :: s_cplat_delt, s_cplat_delt60, s_cplat_delt5, s_cplat_gatmp, s_cplat_preca, &
         s_cplat_lapse(24), s_cplat_eldat, s_cplat_airtmp, s_cplat_airts
   INTEGER, PUBLIC :: s_cplat_dumper(17856)
   INTEGER, PUBLIC :: s_cplat_asvec(12), s_cplat_unit(7), s_cplat_timfg(6), s_cplat_datim(5)
   ! CPLMS.INC
   INTEGER, PUBLIC :: s_cplms_airtfg, s_cplms_snowfg, s_cplms_pwatfg, s_cplms_sedfg, s_cplms_pstfg, &
         s_cplms_pwgfg, s_cplms_pqalfg, s_cplms_mstlfg, s_cplms_pestfg, s_cplms_nitrfg, &
         s_cplms_phosfg, s_cplms_tracfg, s_cplms_agfg, s_cplms_pflag(12), s_cplms_bflag(12), &
         s_cplms_pivl, s_cplms_bivl, s_cplms_pyrend, s_cplms_byrend, s_cplms_perpfg, s_cplms_perbfg&
         , &
         s_cplms_uunits, s_cplms_iunits, s_cplms_ounits, s_cplms_punit(2), s_cplms_bunit(2), &
         s_cplms_messu, s_cplms_msgfl, s_cplms_lsno, s_cplms_lsid(5), s_cplms_nday(12), &
         s_cplms_ndays, s_cplms_dumw(2), s_cplms_hrfg, s_cplms_dayfg, s_cplms_stfg, s_cplms_edayfg, &
         s_cplms_emonfg, s_cplms_epyrfg, s_cplms_ebyrfg, s_cplms_yr, s_cplms_mon, s_cplms_day, &
         s_cplms_hr, s_cplms_min, s_cplms_ivl, s_cplms_ivl1, s_cplms_pivlno, s_cplms_bivlno, &
         s_cplms_nxtmon, s_cplms_spafp, s_cplms_spaknd, s_cplms_spivl, s_cplms_spopno, &
         s_cplms_spout, s_cplms_spnund, s_cplms_dumgen(13), s_cplms_vuzfg, s_cplms_ssfp, &
         s_cplms_uzsfp, s_cplms_isfp, s_cplms_lzsfp, s_cplms_agwsfp, s_cplms_sofp, s_cplms_iofp, &
         s_cplms_aofp, s_cplms_igifp, s_cplms_iifp, s_cplms_uzifp, s_cplms_inffp, s_cplms_pcfp, &
         s_cplms_aifp, s_cplms_surifp, s_cplms_irdmfp, s_cplms_mstfp(5), s_cplms_fracfp(8)
   REAL, PUBLIC :: s_cplms_delt, s_cplms_delt60, s_cplms_delt5, s_cplms_lzsn, s_cplms_uzsnm(12), &
         s_cplms_surs, s_cplms_uzs, s_cplms_ifws, s_cplms_lzs, s_cplms_agws, s_cplms_uzsn, &
         s_cplms_surss, s_cplms_pwcf1(6, 5), s_cplms_pwcf5(6, 5), s_cplms_suri, s_cplms_cfinma, &
         s_cplms_slmpf, s_cplms_ulpf, s_cplms_llpf, s_cplms_mst(5), s_cplms_frac(8)
   INTEGER, PUBLIC :: s_cplms_dum1(259), s_cplms_dum2(167), s_cplms_dum3(91), s_cplms_dum4(295), &
         s_cplms_dum5(15), s_cplms_dum6(4), s_cplms_dum7(15), s_cplms_dum8(7), s_cplms_dum9(60), &
         s_cplms_dum10(15), s_cplms_dum11(56), s_cplms_dum12, s_cplms_dum13(19), s_cplms_dum14, &
         s_cplms_dum15(2414), s_cplms_dumper(14341)
   INTEGER, PUBLIC :: s_cplms_asvec(12), s_cplms_unit(7), s_cplms_timfg(6), s_cplms_datim(5)
   REAL, PUBLIC :: s_cplms_suro, s_cplms_ifwo, s_cplms_agwo, s_cplms_igwi, s_cplms_ifwi, &
         s_cplms_uzi, s_cplms_infil, s_cplms_perc, s_cplms_agwi, s_cplms_mstpm(3)
   ! CPLNI.INC
   INTEGER, PUBLIC :: s_cplni_airtfg, s_cplni_snowfg, s_cplni_pwatfg, s_cplni_sedfg, s_cplni_pstfg, &
         s_cplni_pwgfg, s_cplni_pqalfg, s_cplni_mstlfg, s_cplni_pestfg, s_cplni_nitrfg, &
         s_cplni_phosfg, s_cplni_tracfg, s_cplni_agfg, s_cplni_pflag(12), s_cplni_bflag(12), &
         s_cplni_pivl, s_cplni_bivl, s_cplni_pyrend, s_cplni_byrend, s_cplni_perpfg, s_cplni_perbfg&
         , &
         s_cplni_uunits, s_cplni_iunits, s_cplni_ounits, s_cplni_punit(2), s_cplni_bunit(2), &
         s_cplni_messu, s_cplni_msgfl, s_cplni_lsno, s_cplni_lsid(5), s_cplni_nday(12), &
         s_cplni_ndays, s_cplni_dumw(2), s_cplni_hrfg, s_cplni_dayfg, s_cplni_stfg, s_cplni_edayfg, &
         s_cplni_emonfg, s_cplni_epyrfg, s_cplni_ebyrfg, s_cplni_yr, s_cplni_mon, s_cplni_day, &
         s_cplni_hr, s_cplni_min, s_cplni_ivl, s_cplni_ivl1, s_cplni_pivlno, s_cplni_bivlno, &
         s_cplni_nxtmon, s_cplni_spafp, s_cplni_spaknd, s_cplni_spivl, s_cplni_spopno, &
         s_cplni_spout, s_cplni_spnund, s_cplni_dumgen(13), s_cplni_precfp, s_cplni_ncrp, &
         s_cplni_crpdat(4, 3), s_cplni_sosdfp, s_cplni_sltfp, s_cplni_ultfp, s_cplni_lgtfp, &
         s_cplni_mstfp(5), s_cplni_fracfp(8), s_cplni_aggtfg, s_cplni_pswcnt(6), s_cplni_nitifx(4), &
         s_cplni_liamsx(5), s_cplni_lino3x(5), s_cplni_lislnx(5), s_cplni_lisrnx(5), s_cplni_lisdnx&
         (3), &
         s_cplni_niaffp(3, 2), s_cplni_niacfp(3, 2), s_cplni_vnutfg, s_cplni_forafg, &
         s_cplni_itmaxa, s_cplni_bnumn, s_cplni_cnumn, s_cplni_nuptfg, s_cplni_fixnfg, &
         s_cplni_amvofg, s_cplni_alpnfg, s_cplni_vnprfg, s_cplni_niadfg(12), s_cplni_crpday(13, 3), &
         s_cplni_bivln, s_cplni_civln, s_cplni_nwcnt(8), s_cplni_necnt(1), s_cplni_agplnx, &
         s_cplni_litrnx, s_cplni_snfp(8), s_cplni_unfp(8), s_cplni_infp(4), s_cplni_lnfp(8), &
         s_cplni_anfp(8), s_cplni_tnfp(8), s_cplni_tntfp(5), s_cplni_tnitfp, s_cplni_ndfctx(5), &
         s_cplni_nuptgx(4), s_cplni_sdnfp(3), s_cplni_tsamsx(5), s_cplni_ssamsx(3), s_cplni_tsno3x(&
         5), &
         s_cplni_ssno3x(3), s_cplni_denifx(5), s_cplni_tdnifp, s_cplni_amnitx(5), &
         s_cplni_amimbx(5)
   INTEGER, PUBLIC :: s_cplni_ornmnx(5), s_cplni_niaddx(3, 2), s_cplni_niadwx(3, 2), s_cplni_niadpx&
         (3, 2), &
         s_cplni_nfixfp(5), s_cplni_tsslnx(5), s_cplni_ssslnx(3), s_cplni_tssrnx(5), &
         s_cplni_sssrnx(3), s_cplni_niimbx(5), s_cplni_amvolx(5), s_cplni_rfronx(5), s_cplni_niupax&
         (5), &
         s_cplni_amupax(5), s_cplni_niupbx(5), s_cplni_amupbx(5), s_cplni_rtagnx, &
         s_cplni_rtllnx(3), s_cplni_rtrlnx(3), s_cplni_rtlbnx(5), s_cplni_rtrbnx(5), s_cplni_osdnfp&
         , &
         s_cplni_ponifp, s_cplni_poamfp, s_cplni_poonfp, s_cplni_ponfp
   REAL, PUBLIC :: s_cplni_delt, s_cplni_delt60, s_cplni_delt5, s_cplni_snif(5), s_cplni_soild(4), &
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
         s_cplni_anuptm(12), s_cplni_gnpm(11), s_cplni_snpm(11), s_cplni_unpm(11), s_cplni_lnpm(11)&
         , &
         s_cplni_anpm(11), s_cplni_sornpm(4), s_cplni_uornpm(4), s_cplni_lornpm(4), &
         s_cplni_aornpm(4), s_cplni_scsatn(4), s_cplni_ucsatn(4), s_cplni_lcsatn(4), s_cplni_acsatn&
         (4), &
         s_cplni_sanufm(12), s_cplni_uanufm(12), s_cplni_lanufm(12), s_cplni_aanufm(12), &
         s_cplni_skvol, s_cplni_ukvol, s_cplni_lkvol, s_cplni_akvol, s_cplni_thvol, s_cplni_trfvol, &
         s_cplni_agpltn, s_cplni_littrn
   REAL, PUBLIC :: s_cplni_sn(8), s_cplni_un(8), s_cplni_in(4), s_cplni_ln(8), s_cplni_an(8), &
         s_cplni_tn(8), s_cplni_tnit(5), s_cplni_totn(5), s_cplni_sndfc, s_cplni_undfc, &
         s_cplni_lndfc, s_cplni_andfc, s_cplni_tndfc, s_cplni_skpln, s_cplni_ukpln, s_cplni_lkpln, &
         s_cplni_akpln, s_cplni_kretbn(5), s_cplni_kretan(4), s_cplni_sksatn(4), s_cplni_uksatn(4), &
         s_cplni_lksatn(4), s_cplni_aksatn(4), s_cplni_snuptg, s_cplni_unuptg, s_cplni_lnuptg, &
         s_cplni_anuptg, s_cplni_spnutg, s_cplni_upnutg, s_cplni_lpnutg, s_cplni_apnutg, &
         s_cplni_anutf(4), s_cplni_snrxf(16), s_cplni_unrxf(16), s_cplni_lnrxf(16), s_cplni_anrxf(&
         16), &
         s_cplni_ncfx1(3, 5), s_cplni_ncfx2(5, 5), s_cplni_ncfx3(3, 5), s_cplni_ncfx4(5, 5), &
         s_cplni_ncfx5(3, 5), s_cplni_ncfx6(5, 5), s_cplni_ncfx7(5, 5), s_cplni_ncfx8(5, 5), &
         s_cplni_ncfx9(5, 5), s_cplni_ncfx10(3, 2, 5), s_cplni_ncfx11(3, 2, 5), &
         s_cplni_ncfx12(5, 5), &
         s_cplni_niadep(3, 2), s_cplni_ncfx13(5, 5), s_cplni_ncfx14(3, 5), s_cplni_ncfx15(5, 5), &
         s_cplni_ncfx16(3, 5), s_cplni_ncfx17(5, 5), s_cplni_ncfx18(5, 5), s_cplni_ncfx19(5, 5), &
         s_cplni_ncfx20(5, 5), s_cplni_ncfx21(5, 5), s_cplni_ncfx22(5, 5), s_cplni_ncfx23(5, 5), &
         s_cplni_ncfx24(1, 5), s_cplni_ncfx25(3, 5), s_cplni_ncfx26(3, 5), s_cplni_ncfx27(5, 5), &
         s_cplni_ncfx28(5, 5), s_cplni_sosedn, s_cplni_pono3, s_cplni_ponh4, s_cplni_poorn, &
         s_cplni_ponitr
   INTEGER, PUBLIC :: s_cplni_dum1(3), s_cplni_dum2(28), s_cplni_dum3(249), s_cplni_dum4(400), &
         s_cplni_dum5(114), s_cplni_dum6, s_cplni_dum7(397), s_cplni_dum8(12), s_cplni_dum9(79), &
         s_cplni_dum10(8), s_cplni_dum11(2186), s_cplni_dum12(505), s_cplni_dum13(601), &
         s_cplni_dumper(11254)
   INTEGER, PUBLIC :: s_cplni_asvec(12), s_cplni_unit(7), s_cplni_timfg(6), s_cplni_datim(5), &
         s_cplni_nitfg(10)
   REAL, PUBLIC :: s_cplni_prec, s_cplni_soilm(5), s_cplni_liams(5), s_cplni_lino3(5), &
         s_cplni_lisln(5), s_cplni_lisrn(5), s_cplni_lisedn(3), s_cplni_nyldpm(2), &
         s_cplni_amvopm(6), &
         s_cplni_totnit, s_cplni_ndfct(5), s_cplni_kpln(4), s_cplni_nuptg(4), s_cplni_sedn(3), &
         s_cplni_tsams(5), s_cplni_ssams(3), s_cplni_tsno3(5), s_cplni_ssno3(3), s_cplni_denif(5), &
         s_cplni_amnit(5), s_cplni_amimb(5), s_cplni_ornmn(5), s_cplni_niaddr(3, 2), s_cplni_niadwt&
         (3, 2), &
         s_cplni_nfixfx(5), s_cplni_tssln(5), s_cplni_sssln(3), s_cplni_tssrn(5), &
         s_cplni_sssrn(3), s_cplni_niimb(5), s_cplni_amvol(5), s_cplni_refron(5), s_cplni_niupa(5), &
         s_cplni_amupa(5), s_cplni_niupb(5), s_cplni_amupb(5), s_cplni_retagn, s_cplni_rtlln(3), &
         s_cplni_rtrln(3), s_cplni_rtlbn(5), s_cplni_rtrbn(5)
   ! CPLPE.INC
   INTEGER, PUBLIC :: s_cplpe_airtfg, s_cplpe_snowfg, s_cplpe_pwatfg, s_cplpe_sedfg, s_cplpe_pstfg, &
         s_cplpe_pwgfg, s_cplpe_pqalfg, s_cplpe_mstlfg, s_cplpe_pestfg, s_cplpe_nitrfg, &
         s_cplpe_phosfg, s_cplpe_tracfg, s_cplpe_agfg, s_cplpe_pflag(12), s_cplpe_bflag(12), &
         s_cplpe_pivl, s_cplpe_bivl, s_cplpe_pyrend, s_cplpe_byrend, s_cplpe_perpfg, s_cplpe_perbfg&
         , &
         s_cplpe_uunits, s_cplpe_iunits, s_cplpe_ounits, s_cplpe_punit(2), s_cplpe_bunit(2), &
         s_cplpe_messu, s_cplpe_msgfl, s_cplpe_lsno, s_cplpe_lsid(5), s_cplpe_nday(12), &
         s_cplpe_ndays, s_cplpe_dumw(2), s_cplpe_hrfg, s_cplpe_dayfg, s_cplpe_stfg, s_cplpe_edayfg, &
         s_cplpe_emonfg, s_cplpe_epyrfg, s_cplpe_ebyrfg, s_cplpe_yr, s_cplpe_mon, s_cplpe_day, &
         s_cplpe_hr, s_cplpe_min, s_cplpe_ivl, s_cplpe_ivl1, s_cplpe_pivlno, s_cplpe_bivlno, &
         s_cplpe_nxtmon, s_cplpe_spafp, s_cplpe_spaknd, s_cplpe_spivl, s_cplpe_spopno, &
         s_cplpe_spout, s_cplpe_spnund, s_cplpe_dumgen(13), s_cplpe_precfp, s_cplpe_sosdfp, &
         s_cplpe_sltfp, s_cplpe_ultfp, s_cplpe_lgtfp, s_cplpe_mstfp(5), s_cplpe_fracfp(8), &
         s_cplpe_lipssx(5, 3), s_cplpe_lisdpx(2, 3), s_cplpe_peaffp(3, 3), s_cplpe_peacfp(3, 3), &
         s_cplpe_npst, s_cplpe_itmxps(3), s_cplpe_adopfg(3), s_cplpe_peadfg(18), s_cplpe_aggtfg, &
         s_cplpe_pswcnt(6), s_cplpe_psecnt(1), s_cplpe_scvfg(3), s_cplpe_ucvfg(3), s_cplpe_lcvfg(3)&
         , &
         s_cplpe_acvfg(3), s_cplpe_spsfp(3, 3), s_cplpe_upsfp(3, 3), s_cplpe_ipsfp(3), &
         s_cplpe_lpsfp(3, 3), s_cplpe_apsfp(3, 3), s_cplpe_tpsfp(3, 3), s_cplpe_tpesfp(5, 3), &
         s_cplpe_tpstfp(3), s_cplpe_sdpsfp(2, 3), s_cplpe_tspssx(5, 3), s_cplpe_sspssx(3, 3), &
         s_cplpe_sdegfp(3), s_cplpe_udegfp(3), s_cplpe_ldegfp(3), s_cplpe_adegfp(3), s_cplpe_tdegfp&
         (3), &
         s_cplpe_osdpsx(3), s_cplpe_sopsfp(3), s_cplpe_popsfp(3), s_cplpe_topsfp(3), &
         s_cplpe_peaddx(3, 3), s_cplpe_peadwx(3, 3), s_cplpe_peadpx(3, 3)
   REAL, PUBLIC :: s_cplpe_delt, s_cplpe_delt60, s_cplpe_delt5, s_cplpe_snif(5), s_cplpe_soild(4), &
         s_cplpe_slme, s_cplpe_slsm, s_cplpe_ulsm, s_cplpe_llsm, s_cplpe_alsm, s_cplpe_sosed, &
         s_cplpe_sltmp, s_cplpe_ultmp, s_cplpe_lgtmp, s_cplpe_mst(5), s_cplpe_frac(8), &
         s_cplpe_pssif(5, 3, 5), s_cplpe_sdpsif(2, 3, 5), s_cplpe_peafxm(12, 3, 3), s_cplpe_peacnm(&
         12, 3, 3), &
         s_cplpe_gpspm(8, 3), s_cplpe_spspm(8, 3), s_cplpe_upspm(8, 3), s_cplpe_lpspm(8, &
         3), s_cplpe_apspm(8, 3), s_cplpe_sps(3, 3), s_cplpe_ups(3, 3), s_cplpe_ips(3), s_cplpe_lps&
         (3, 3), &
         s_cplpe_aps(3, 3), s_cplpe_tps(3, 3), s_cplpe_tpst(5, 3), s_cplpe_totps(3, 5), &
         s_cplpe_sxjct(3), s_cplpe_uxjct(3), s_cplpe_lxjct(3), s_cplpe_axjct(3), s_cplpe_sxst(3), &
         s_cplpe_uxst(3), s_cplpe_lxst(3), s_cplpe_axst(3), s_cplpe_pscfx1(2, 3, 5), s_cplpe_pscfx2&
         (5, 3, 5), &
         s_cplpe_pscfx3(3, 3, 5), s_cplpe_pscfx4(5, 3, 5), s_cplpe_sosdps(3), &
         s_cplpe_sopest(3), s_cplpe_popst(3), s_cplpe_topst(3), s_cplpe_pscfx5(3, 3, 5), &
         s_cplpe_pscfx6(3, 3, 5), s_cplpe_peadep(3, 3)
   INTEGER, PUBLIC :: s_cplpe_dum1(3), s_cplpe_dum2(28), s_cplpe_dum3(662), s_cplpe_dum4(520), &
         s_cplpe_dum5(12), s_cplpe_dum6(79), s_cplpe_dum7(8), s_cplpe_dum8(2186), s_cplpe_dumper(&
         13228)
   INTEGER, PUBLIC :: s_cplpe_asvec(12), s_cplpe_unit(7), s_cplpe_timfg(6), s_cplpe_datim(5), &
         s_cplpe_psflag(7)
   REAL, PUBLIC :: s_cplpe_prec, s_cplpe_soilm(5), s_cplpe_lipss(5, 3), s_cplpe_lisdps(2, 3), &
         s_cplpe_totpst(3), s_cplpe_sdps(2, 3), s_cplpe_tspss(5, 3), s_cplpe_sspss(3, 3), &
         s_cplpe_degps(5, 3), s_cplpe_peaddr(3, 3), s_cplpe_peadwt(3, 3)
   ! CPLPG.INC
   INTEGER, PUBLIC :: s_cplpg_airtfg, s_cplpg_snowfg, s_cplpg_pwatfg, s_cplpg_sedfg, s_cplpg_pstfg, &
         s_cplpg_pwgfg, s_cplpg_pqalfg, s_cplpg_mstlfg, s_cplpg_pestfg, s_cplpg_nitrfg, &
         s_cplpg_phosfg, s_cplpg_tracfg, s_cplpg_agfg, s_cplpg_pflag(12), s_cplpg_bflag(12), &
         s_cplpg_pivl, s_cplpg_bivl, s_cplpg_pyrend, s_cplpg_byrend, s_cplpg_perpfg, s_cplpg_perbfg&
         , &
         s_cplpg_uunits, s_cplpg_iunits, s_cplpg_ounits, s_cplpg_punit(2), s_cplpg_bunit(2), &
         s_cplpg_messu, s_cplpg_msgfl, s_cplpg_lsno, s_cplpg_lsid(5), s_cplpg_nday(12), &
         s_cplpg_ndays, s_cplpg_dumw(2), s_cplpg_hrfg, s_cplpg_dayfg, s_cplpg_stfg, s_cplpg_edayfg, &
         s_cplpg_emonfg, s_cplpg_epyrfg, s_cplpg_ebyrfg, s_cplpg_yr, s_cplpg_mon, s_cplpg_day, &
         s_cplpg_hr, s_cplpg_min, s_cplpg_ivl, s_cplpg_ivl1, s_cplpg_pivlno, s_cplpg_bivlno, &
         s_cplpg_nxtmon, s_cplpg_spafp, s_cplpg_spaknd, s_cplpg_spivl, s_cplpg_spopno, &
         s_cplpg_spout, s_cplpg_spnund, s_cplpg_dumgen(13)
   REAL, PUBLIC :: s_cplpg_delt, s_cplpg_delt60, s_cplpg_delt5
   INTEGER, PUBLIC :: s_cplpg_dumper(17888)
   INTEGER, PUBLIC :: s_cplpg_asvec(12), s_cplpg_unit(7), s_cplpg_timfg(6), s_cplpg_datim(5)
   ! CPLPH.INC
   INTEGER, PUBLIC :: s_cplph_airtfg, s_cplph_snowfg, s_cplph_pwatfg, s_cplph_sedfg, s_cplph_pstfg, &
         s_cplph_pwgfg, s_cplph_pqalfg, s_cplph_mstlfg, s_cplph_pestfg, s_cplph_nitrfg, &
         s_cplph_phosfg, s_cplph_tracfg, s_cplph_agfg, s_cplph_pflag(12), s_cplph_bflag(12), &
         s_cplph_pivl, s_cplph_bivl, s_cplph_pyrend, s_cplph_byrend, s_cplph_perpfg, s_cplph_perbfg&
         , &
         s_cplph_uunits, s_cplph_iunits, s_cplph_ounits, s_cplph_punit(2), s_cplph_bunit(2), &
         s_cplph_messu, s_cplph_msgfl, s_cplph_lsno, s_cplph_lsid(5), s_cplph_nday(12), &
         s_cplph_ndays, s_cplph_dumw(2), s_cplph_hrfg, s_cplph_dayfg, s_cplph_stfg, s_cplph_edayfg, &
         s_cplph_emonfg, s_cplph_epyrfg, s_cplph_ebyrfg, s_cplph_yr, s_cplph_mon, s_cplph_day, &
         s_cplph_hr, s_cplph_min, s_cplph_ivl, s_cplph_ivl1, s_cplph_pivlno, s_cplph_bivlno, &
         s_cplph_nxtmon, s_cplph_spafp, s_cplph_spaknd, s_cplph_spivl, s_cplph_spopno, &
         s_cplph_spout, s_cplph_spnund, s_cplph_dumgen(13), s_cplph_precfp, s_cplph_ncrp, &
         s_cplph_crpdat(4, 3), s_cplph_sosdfp, s_cplph_sltfp, s_cplph_ultfp, s_cplph_lgtfp, &
         s_cplph_mstfp(5), s_cplph_fracfp(8), s_cplph_aggtfg, s_cplph_pswcnt(6), s_cplph_nuptfg, &
         s_cplph_crpday(13, 3), s_cplph_phoifx(3), s_cplph_lip4sx(5), s_cplph_lisdpx(2), &
         s_cplph_phaffp(2, 2), s_cplph_phacfp(2, 2), s_cplph_vputfg, s_cplph_forpfg, s_cplph_itmaxp&
         , &
         s_cplph_bnump, s_cplph_cnump, s_cplph_puptfg, s_cplph_phadfg(8), s_cplph_bivlp, &
         s_cplph_civlp, s_cplph_pwcnt(7), s_cplph_pecnt(1), s_cplph_spfp(4), s_cplph_upfp(4), &
         s_cplph_ipfp, s_cplph_lpfp(4), s_cplph_apfp(4), s_cplph_tpfp(4), s_cplph_tphfp(5), &
         s_cplph_tphofp, s_cplph_pdfctx(5), s_cplph_puptgx(4), s_cplph_sdpfp(2), s_cplph_tsp4sx(5), &
         s_cplph_ssp4sx(3), s_cplph_p4imbx(5), s_cplph_orpmnx(5), s_cplph_osdpfp, s_cplph_popfp, &
         s_cplph_phaddx(2, 2), s_cplph_phadwx(2, 2), s_cplph_phadpx(2, 2)
   REAL, PUBLIC :: s_cplph_delt, s_cplph_delt60, s_cplph_delt5, s_cplph_snif(5), s_cplph_soild(4), &
         s_cplph_slme, s_cplph_slsm, s_cplph_ulsm, s_cplph_llsm, s_cplph_alsm, s_cplph_wiltpt(4), &
         s_cplph_surs, s_cplph_uzs, s_cplph_lzs, s_cplph_agws, s_cplph_sosed, s_cplph_sltmp, &
         s_cplph_ultmp, s_cplph_lgtmp, s_cplph_mst(5), s_cplph_frac(8), s_cplph_crpfrc(13, 3), &
         s_cplph_phoif(3, 5), s_cplph_pholif(5, 5), s_cplph_psdif(2, 5), s_cplph_puptgt, &
         s_cplph_pmxrat, s_cplph_phafxm(12, 2, 2), s_cplph_phacnm(12, 2, 2), s_cplph_skplpm(12), &
         s_cplph_ukplpm(12), s_cplph_lkplpm(12), s_cplph_akplpm(12), s_cplph_puptfm(12), &
         s_cplph_spuptm(12), s_cplph_upuptm(12), s_cplph_lpuptm(12), s_cplph_apuptm(12), &
         s_cplph_gppm(6), s_cplph_sppm(8), s_cplph_uppm(8), s_cplph_lppm(8), s_cplph_appm(8), &
         s_cplph_sp(4), s_cplph_up(4), s_cplph_ip, s_cplph_lp(4), s_cplph_ap(4), s_cplph_tp(4), &
         s_cplph_tpho(5), s_cplph_totp(5), s_cplph_spdfc, s_cplph_updfc, s_cplph_lpdfc, &
         s_cplph_apdfc, s_cplph_tpdfc, s_cplph_skplp, s_cplph_ukplp, s_cplph_lkplp, s_cplph_akplp, &
         s_cplph_spuptg, s_cplph_upuptg, s_cplph_lpuptg, s_cplph_apuptg, s_cplph_spputg, &
         s_cplph_upputg, s_cplph_lpputg, s_cplph_apputg, s_cplph_sprxf(5), s_cplph_uprxf(5), &
         s_cplph_lprxf(5), s_cplph_aprxf(5), s_cplph_pcfx1(2, 5), s_cplph_pcfx2(5, 5), &
         s_cplph_pcfx3(3, 5), s_cplph_pcfx4(5, 5), s_cplph_pcfx5(5, 5), s_cplph_sosedp, &
         s_cplph_pophos, s_cplph_pcfx6(2, 2, 5), s_cplph_pcfx7(2, 2, 5), s_cplph_phadep(2, 2)
   INTEGER, PUBLIC :: s_cplph_dum1(3), s_cplph_dum2(28), s_cplph_dum3(249), s_cplph_dum4(400), &
         s_cplph_dum5(114), s_cplph_dum6, s_cplph_dum7(397), s_cplph_dum8(12), s_cplph_dum9(79), &
         s_cplph_dum10(8), s_cplph_dum11(2186), s_cplph_dum12(505), s_cplph_dum13(780), &
         s_cplph_dum14(16), s_cplph_dum15(1700), s_cplph_dumper(10634)
   INTEGER, PUBLIC :: s_cplph_asvec(12), s_cplph_unit(7), s_cplph_timfg(6), s_cplph_datim(5), &
         s_cplph_phofg(6)
   REAL, PUBLIC :: s_cplph_prec, s_cplph_soilm(5), s_cplph_lip4s(5), s_cplph_lisedp(2), &
         s_cplph_pyldpm(2), s_cplph_totpho, s_cplph_pdfct(5), s_cplph_kplp(4), s_cplph_puptg(4), &
         s_cplph_sedp(2), s_cplph_tsp4s(5), s_cplph_ssp4s(3), s_cplph_p4imb(5), s_cplph_orpmn(5), &
         s_cplph_phaddr(2, 2), s_cplph_phadwt(2, 2)
   ! CPLPQ.INC
   INTEGER, PUBLIC :: s_cplpq_mxqual, s_cplpq_mxqal2
   PARAMETER(s_cplpq_mxqual=10)
   PARAMETER(s_cplpq_mxqal2=20)
   INTEGER, PUBLIC :: s_cplpq_airtfg, s_cplpq_snowfg, s_cplpq_pwatfg, s_cplpq_sedfg, s_cplpq_pstfg, &
         s_cplpq_pwgfg, s_cplpq_pqalfg, s_cplpq_mstlfg, s_cplpq_pestfg, s_cplpq_nitrfg, &
         s_cplpq_phosfg, s_cplpq_tracfg, s_cplpq_agfg, s_cplpq_pflag(12), s_cplpq_bflag(12), &
         s_cplpq_pivl, s_cplpq_bivl, s_cplpq_pyrend, s_cplpq_byrend, s_cplpq_perpfg, s_cplpq_perbfg&
         , &
         s_cplpq_uunits, s_cplpq_iunits, s_cplpq_ounits, s_cplpq_punit(2), s_cplpq_bunit(2), &
         s_cplpq_messu, s_cplpq_msgfl, s_cplpq_lsno, s_cplpq_lsid(5), s_cplpq_nday(12), &
         s_cplpq_ndays, s_cplpq_dumw(2), s_cplpq_hrfg, s_cplpq_dayfg, s_cplpq_stfg, s_cplpq_edayfg, &
         s_cplpq_emonfg, s_cplpq_epyrfg, s_cplpq_ebyrfg, s_cplpq_yr, s_cplpq_mon, s_cplpq_day, &
         s_cplpq_hr, s_cplpq_min, s_cplpq_ivl, s_cplpq_ivl1, s_cplpq_pivlno, s_cplpq_bivlno, &
         s_cplpq_nxtmon, s_cplpq_spafp, s_cplpq_spaknd, s_cplpq_spivl, s_cplpq_spopno, &
         s_cplpq_spout, s_cplpq_spnund, s_cplpq_dumgen(13), s_cplpq_precfp, s_cplpq_slifp, &
         s_cplpq_ilifp, s_cplpq_alifp, s_cplpq_sofp, s_cplpq_iofp, s_cplpq_aofp, s_cplpq_pofp, &
         s_cplpq_slsdfp, s_cplpq_wsdfp, s_cplpq_csdfp, s_cplpq_sliqox(s_cplpq_mxqual), &
         s_cplpq_sliqsx(s_cplpq_mxqual), s_cplpq_iliqcx(s_cplpq_mxqual), s_cplpq_aliqcx(&
         s_cplpq_mxqual), &
         s_cplpq_pqaffp(s_cplpq_mxqual), s_cplpq_pqacfp(s_cplpq_mxqual), &
         s_cplpq_nqual, s_cplpq_nqsd, s_cplpq_nqof, s_cplpq_nqif, s_cplpq_nqgw, s_cplpq_pqadfg(&
         s_cplpq_mxqal2&
         ), s_cplpq_qsdfg(s_cplpq_mxqual), s_cplpq_qsdfp(s_cplpq_mxqual), &
         s_cplpq_vpfwfg(s_cplpq_mxqual), s_cplpq_vpfsfg(s_cplpq_mxqual), s_cplpq_qsofg(&
         s_cplpq_mxqual), &
         s_cplpq_qsofp(s_cplpq_mxqual), s_cplpq_vqofg(s_cplpq_mxqual), &
         s_cplpq_qifwfg(s_cplpq_mxqual), s_cplpq_qifwfp(s_cplpq_mxqual), s_cplpq_viqcfg(&
         s_cplpq_mxqual), &
         s_cplpq_qagwfg(s_cplpq_mxqual), s_cplpq_qagwfp(s_cplpq_mxqual), &
         s_cplpq_vaqcfg(s_cplpq_mxqual), s_cplpq_qualid(3, s_cplpq_mxqual), s_cplpq_qtyid(1, &
         s_cplpq_mxqual), s_cplpq_sqofp(s_cplpq_mxqual), s_cplpq_soqspx(s_cplpq_mxqual)
   INTEGER, PUBLIC :: s_cplpq_ioqcfp(s_cplpq_mxqual), s_cplpq_aoqcfp(s_cplpq_mxqual), &
         s_cplpq_wsqsfp(s_cplpq_mxqual), s_cplpq_scqsfp(s_cplpq_mxqual), s_cplpq_soqsfp(&
         s_cplpq_mxqual), &
         s_cplpq_soqofp(s_cplpq_mxqual), s_cplpq_soqocx(s_cplpq_mxqual), &
         s_cplpq_soqfp(s_cplpq_mxqual), s_cplpq_soqcfp(s_cplpq_mxqual), s_cplpq_ioqfp(&
         s_cplpq_mxqual), &
         s_cplpq_aoqfp(s_cplpq_mxqual), s_cplpq_poqfp(s_cplpq_mxqual), &
         s_cplpq_poqcfp(s_cplpq_mxqual), s_cplpq_pqaddx(s_cplpq_mxqual), s_cplpq_pqadwx(&
         s_cplpq_mxqual), &
         s_cplpq_pqadpx(s_cplpq_mxqual), s_cplpq_isqofp(s_cplpq_mxqual)
   REAL, PUBLIC :: s_cplpq_delt, s_cplpq_delt60, s_cplpq_delt5, s_cplpq_snif(5), s_cplpq_pwif(5, 5)&
         , &
         s_cplpq_pwcf1(6, 5), s_cplpq_sdif(5), s_cplpq_sdcf1(2, 5), s_cplpq_lifac(4), &
         s_cplpq_pqif(s_cplpq_mxqual, 5), s_cplpq_sliqsp(s_cplpq_mxqual), s_cplpq_iliqc(&
         s_cplpq_mxqual), &
         s_cplpq_aliqc(s_cplpq_mxqual), s_cplpq_pqafxm(12, s_cplpq_mxqual), &
         s_cplpq_pqacnm(12, s_cplpq_mxqual), s_cplpq_potfwm(12, s_cplpq_mxqual), s_cplpq_potfsm(12, &
         s_cplpq_mxqual), s_cplpq_acqopm(12, s_cplpq_mxqual), s_cplpq_remqom(12, s_cplpq_mxqual), &
         s_cplpq_wsfac(s_cplpq_mxqual), s_cplpq_ioqcm(12, s_cplpq_mxqual), s_cplpq_aoqcm(12, &
         s_cplpq_mxqual), s_cplpq_sqo(s_cplpq_mxqual), s_cplpq_potfw(s_cplpq_mxqual), s_cplpq_potfs&
         (&
         s_cplpq_mxqual), s_cplpq_acqop(s_cplpq_mxqual), s_cplpq_remqop(s_cplpq_mxqual), &
         s_cplpq_ioqc(s_cplpq_mxqual), s_cplpq_aoqc(s_cplpq_mxqual), s_cplpq_soqsp(s_cplpq_mxqual), &
         s_cplpq_ioqce(s_cplpq_mxqual), s_cplpq_aoqce(s_cplpq_mxqual), s_cplpq_pqcf1(s_cplpq_mxqual&
         , 5), &
         s_cplpq_pqcf2(s_cplpq_mxqual, 5), s_cplpq_soqs(s_cplpq_mxqual), s_cplpq_pqcf3(&
         s_cplpq_mxqual, 5), &
         s_cplpq_soqoc(s_cplpq_mxqual), s_cplpq_soqual(s_cplpq_mxqual), &
         s_cplpq_soqc(s_cplpq_mxqual), s_cplpq_pqcf4(s_cplpq_mxqual, 5), s_cplpq_pqcf5(&
         s_cplpq_mxqual, 5), &
         s_cplpq_poqual(s_cplpq_mxqual), s_cplpq_poqc(s_cplpq_mxqual), &
         s_cplpq_pqcf6(s_cplpq_mxqual, 5), s_cplpq_pqcf7(s_cplpq_mxqual, 5), s_cplpq_pqadep(&
         s_cplpq_mxqual), &
         s_cplpq_isqo(s_cplpq_mxqual)
   INTEGER, PUBLIC :: s_cplpq_dum1(3), s_cplpq_dum2(28), s_cplpq_dum3(170), s_cplpq_dum4, &
         s_cplpq_dum5, s_cplpq_dum6, s_cplpq_dum7(641), s_cplpq_dum8(162), s_cplpq_dum9(38), &
         s_cplpq_dum10(99), s_cplpq_dum11(11), s_cplpq_dum12(165), s_cplpq_dum13(82), &
         s_cplpq_dumper(14371)
   INTEGER, PUBLIC :: s_cplpq_asvec(12), s_cplpq_unit(7), s_cplpq_timfg(6), s_cplpq_datim(5)
   REAL, PUBLIC :: s_cplpq_prec, s_cplpq_surli, s_cplpq_ifwli, s_cplpq_agwli, s_cplpq_suro, &
         s_cplpq_ifwo, s_cplpq_agwo, s_cplpq_pero, s_cplpq_slsed, s_cplpq_wssd, s_cplpq_scrsd, &
         s_cplpq_sliqo(s_cplpq_mxqual), s_cplpq_washqs(s_cplpq_mxqual), s_cplpq_scrqs(&
         s_cplpq_mxqual), &
         s_cplpq_soqo(s_cplpq_mxqual), s_cplpq_ioqual(s_cplpq_mxqual), &
         s_cplpq_aoqual(s_cplpq_mxqual), s_cplpq_pqaddr(s_cplpq_mxqual), s_cplpq_pqadwt(&
         s_cplpq_mxqual)
   ! CPLPS.INC
   INTEGER, PUBLIC :: s_cplps_airtfg, s_cplps_snowfg, s_cplps_pwatfg, s_cplps_sedfg, s_cplps_pstfg, &
         s_cplps_pwgfg, s_cplps_pqalfg, s_cplps_mstlfg, s_cplps_pestfg, s_cplps_nitrfg, &
         s_cplps_phosfg, s_cplps_tracfg, s_cplps_agfg, s_cplps_pflag(12), s_cplps_bflag(12), &
         s_cplps_pivl, s_cplps_bivl, s_cplps_pyrend, s_cplps_byrend, s_cplps_perpfg, s_cplps_perbfg&
         , &
         s_cplps_uunits, s_cplps_iunits, s_cplps_ounits, s_cplps_punit(2), s_cplps_bunit(2), &
         s_cplps_messu, s_cplps_msgfl, s_cplps_lsno, s_cplps_lsid(5), s_cplps_nday(12), &
         s_cplps_ndays, s_cplps_dumw(2), s_cplps_hrfg, s_cplps_dayfg, s_cplps_stfg, s_cplps_edayfg, &
         s_cplps_emonfg, s_cplps_epyrfg, s_cplps_ebyrfg, s_cplps_yr, s_cplps_mon, s_cplps_day, &
         s_cplps_hr, s_cplps_min, s_cplps_ivl, s_cplps_ivl1, s_cplps_pivlno, s_cplps_bivlno, &
         s_cplps_nxtmon, s_cplps_spafp, s_cplps_spaknd, s_cplps_spivl, s_cplps_spopno, &
         s_cplps_spout, s_cplps_spnund, s_cplps_dumgen(13), s_cplps_wyfp, s_cplps_slifp, &
         s_cplps_ilifp, s_cplps_alifp, s_cplps_csnofg, s_cplps_sofp, s_cplps_iofp, s_cplps_aofp, &
         s_cplps_sltfp, s_cplps_ultfp, s_cplps_lgtfp, s_cplps_slitfp, s_cplps_ilitfp, &
         s_cplps_alitfp, s_cplps_sldofp, s_cplps_ildofp, s_cplps_aldofp, s_cplps_slcofp, &
         s_cplps_ilcofp, s_cplps_alcofp, s_cplps_idvfg, s_cplps_icvfg, s_cplps_gdvfg, s_cplps_gcvfg&
         , &
         s_cplps_sotfp, s_cplps_iotfp, s_cplps_aotfp, s_cplps_sodofp, s_cplps_socdfp, &
         s_cplps_iodofp, s_cplps_iocdfp, s_cplps_aodofp, s_cplps_aocdfp, s_cplps_sohtfp, &
         s_cplps_iohtfp, s_cplps_aohtfp, s_cplps_pohtfp, s_cplps_sodomx, s_cplps_socdmx, &
         s_cplps_iodomx, s_cplps_iocdmx, s_cplps_aodomx, s_cplps_aocdmx, s_cplps_podomx, &
         s_cplps_pocdmx
   REAL, PUBLIC :: s_cplps_delt, s_cplps_delt60, s_cplps_delt5, s_cplps_sncf1(5, 5), &
         s_cplps_pwif(5, 5), &
         s_cplps_pwcf1(6, 5), s_cplps_sltmp, s_cplps_ultmp, s_cplps_lgtmp, s_cplps_slitmp, &
         s_cplps_ilitmp, s_cplps_alitmp, s_cplps_slidox, s_cplps_ilidox, s_cplps_alidox, &
         s_cplps_slico2, s_cplps_ilico2, s_cplps_alico2, s_cplps_elevgc, s_cplps_idoxpm(12), &
         s_cplps_ico2pm(12), s_cplps_adoxpm(12), s_cplps_aco2pm(12), s_cplps_lifac(4), &
         s_cplps_sotmp, s_cplps_iotmp, s_cplps_aotmp, s_cplps_sodox, s_cplps_soco2, s_cplps_iodox, &
         s_cplps_ioco2, s_cplps_aodox, s_cplps_aoco2, s_cplps_idoxp, s_cplps_ico2p, s_cplps_adoxp, &
         s_cplps_aco2p, s_cplps_pgcf1(3, 5), s_cplps_poht, s_cplps_pgcf2(6, 5), s_cplps_podoxm, &
         s_cplps_poco2m
   INTEGER, PUBLIC :: s_cplps_dum1(165), s_cplps_dum2(14), s_cplps_dum3(2), s_cplps_dum4, &
         s_cplps_dum5, s_cplps_dum6, s_cplps_dum7(17), s_cplps_dum8(623), s_cplps_dum9(162), &
         s_cplps_dum10(247), s_cplps_dum11(8), s_cplps_dumper(16396)
   INTEGER, PUBLIC :: s_cplps_asvec(12), s_cplps_unit(7), s_cplps_timfg(6), s_cplps_datim(5), &
         s_cplps_pgpm1(4), s_cplps_pgst1x(3), s_cplps_pgst2x(6), s_cplps_pgcf1x(3), s_cplps_pgcf2x(&
         6)
   REAL, PUBLIC :: s_cplps_wyield, s_cplps_surli, s_cplps_ifwli, s_cplps_agwli, s_cplps_suro, &
         s_cplps_ifwo, s_cplps_agwo, s_cplps_pgst1(3), s_cplps_pgst2(6), s_cplps_soht, s_cplps_ioht&
         , &
         s_cplps_aoht, s_cplps_sodoxm, s_cplps_soco2m, s_cplps_iodoxm, s_cplps_ioco2m, &
         s_cplps_aodoxm, s_cplps_aoco2m
   ! CPLPW.INC
   INTEGER, PUBLIC :: s_cplpw_airtfg, s_cplpw_snowfg, s_cplpw_pwatfg, s_cplpw_sedfg, s_cplpw_pstfg, &
         s_cplpw_pwgfg, s_cplpw_pqalfg, s_cplpw_mstlfg, s_cplpw_pestfg, s_cplpw_nitrfg, &
         s_cplpw_phosfg, s_cplpw_tracfg, s_cplpw_agfg, s_cplpw_pflag(12), s_cplpw_bflag(12), &
         s_cplpw_pivl, s_cplpw_bivl, s_cplpw_pyrend, s_cplpw_byrend, s_cplpw_perpfg, s_cplpw_perbfg&
         , &
         s_cplpw_uunits, s_cplpw_iunits, s_cplpw_ounits, s_cplpw_punit(2), s_cplpw_bunit(2), &
         s_cplpw_messu, s_cplpw_msgfl, s_cplpw_lsno, s_cplpw_lsid(5), s_cplpw_nday(12), &
         s_cplpw_ndays, s_cplpw_dumw(2), s_cplpw_hrfg, s_cplpw_dayfg, s_cplpw_stfg, s_cplpw_edayfg, &
         s_cplpw_emonfg, s_cplpw_epyrfg, s_cplpw_ebyrfg, s_cplpw_yr, s_cplpw_mon, s_cplpw_day, &
         s_cplpw_hr, s_cplpw_min, s_cplpw_ivl, s_cplpw_ivl1, s_cplpw_pivlno, s_cplpw_bivlno, &
         s_cplpw_nxtmon, s_cplpw_spafp, s_cplpw_spaknd, s_cplpw_spivl, s_cplpw_spopno, &
         s_cplpw_spout, s_cplpw_spnund, s_cplpw_dumgen(13), s_cplpw_precfp, s_cplpw_airtfp, &
         s_cplpw_icefg, s_cplpw_pifp, s_cplpw_snocfp, s_cplpw_wyfp, s_cplpw_rnffp, s_cplpw_slifp, &
         s_cplpw_ulifp, s_cplpw_ilifp, s_cplpw_llifp, s_cplpw_alifp, s_cplpw_petifp, s_cplpw_cepcfp&
         (5), &
         s_cplpw_uzsnfp, s_cplpw_nsurfp, s_cplpw_infwfp, s_cplpw_ircfp, s_cplpw_lzemfp, &
         s_cplpw_irrifp, s_cplpw_csnofg, s_cplpw_rtopfg, s_cplpw_uzfg, s_cplpw_vcsfg, s_cplpw_vuzfg&
         , &
         s_cplpw_vnnfg, s_cplpw_vifwfg, s_cplpw_vircfg, s_cplpw_vlefg, s_cplpw_iffcfg, &
         s_cplpw_hwtfg, s_cplpw_irrgfg, s_cplpw_ifrdfg, s_cplpw_ncanpy, s_cplpw_nsrows, &
         s_cplpw_nscols, s_cplpw_ncrp, s_cplpw_crpdat(4, 3), s_cplpw_nsked, s_cplpw_szonfg, &
         s_cplpw_vcrdfg, s_cplpw_vawdfg, s_cplpw_iropfg, s_cplpw_irdate(5, 20), s_cplpw_irdura(20), &
         s_cplpw_irchno, s_cplpw_irosvk, s_cplpw_smsfg, s_cplpw_fsmsfg, s_cplpw_pwwcnt(1), &
         s_cplpw_pwecnt(2), s_cplpw_persfp, s_cplpw_cepsfp(5), s_cplpw_ssfp, s_cplpw_uzsfp, &
         s_cplpw_isfp, s_cplpw_lzsfp, s_cplpw_agwsfp, s_cplpw_tgwsfp, s_cplpw_gwelfp, &
         s_cplpw_gwvsfp, s_cplpw_infcfp, s_cplpw_petafp, s_cplpw_rpmfp, s_cplpw_rzwsfp, &
         s_cplpw_supyfp, s_cplpw_sofp, s_cplpw_iofp, s_cplpw_aofp
   INTEGER, PUBLIC :: s_cplpw_pofp, s_cplpw_igifp, s_cplpw_petfp, s_cplpw_cefp(5), s_cplpw_cetfp, &
         s_cplpw_cestfp, s_cplpw_cepofp(5), s_cplpw_sefp, s_cplpw_uefp, s_cplpw_lzetfp, &
         s_cplpw_aefp, s_cplpw_basefp, s_cplpw_taetfp, s_cplpw_iifp, s_cplpw_uzifp, s_cplpw_inffp, &
         s_cplpw_pcfp, s_cplpw_lzifp, s_cplpw_aifp, s_cplpw_surifp, s_cplpw_irdmfp, s_cplpw_irshfp, &
         s_cplpw_irdrfp(3), s_cplpw_irapfp(6), s_cplpw_lgtfp
   REAL, PUBLIC :: s_cplpw_delt, s_cplpw_delt60, s_cplpw_delt5, s_cplpw_preca, s_cplpw_airtmp, &
         s_cplpw_melev, s_cplpw_packi, s_cplpw_snocov, s_cplpw_sncf1(5, 5), s_cplpw_rainf, &
         s_cplpw_pwif(5, 5), s_cplpw_petinp, s_cplpw_pirif(5), s_cplpw_cannam(3, 5), s_cplpw_forest&
         , &
         s_cplpw_lzsn, s_cplpw_infilt, s_cplpw_lsur, s_cplpw_slsur, s_cplpw_kvary, s_cplpw_kgw, &
         s_cplpw_petmax, s_cplpw_petmin, s_cplpw_infexp, s_cplpw_infild, s_cplpw_deepfr, &
         s_cplpw_basetp, s_cplpw_agwetp, s_cplpw_fzg, s_cplpw_fzgl, s_cplpw_belv, s_cplpw_gwdatm, &
         s_cplpw_pcw, s_cplpw_pgw, s_cplpw_upgw, s_cplpw_srrc, s_cplpw_srexp, s_cplpw_ifwsc, &
         s_cplpw_delta, s_cplpw_uelfac, s_cplpw_lelfac, s_cplpw_selv, s_cplpw_uelv, s_cplpw_lelv, &
         s_cplpw_ulgws, s_cplpw_llgws, s_cplpw_bgws, s_cplpw_cepscm(12, 5), s_cplpw_uzsnm(12), &
         s_cplpw_nsurm(12), s_cplpw_intfwm(12), s_cplpw_uzra(10), s_cplpw_intgrl(10), s_cplpw_ircm(&
         12), &
         s_cplpw_lzetpm(12), s_cplpw_surtab(100), s_cplpw_soild(4), s_cplpw_slme, s_cplpw_slsm, &
         s_cplpw_ulsm, &
         s_cplpw_llsm, s_cplpw_alsm, s_cplpw_wiltpt(4), s_cplpw_fdcap(4), &
         s_cplpw_awc(4), s_cplpw_crpstg(4, 3), s_cplpw_crpawd(4, 3), s_cplpw_crprdp(2, 3), &
         s_cplpw_irafac, s_cplpw_ireff, s_cplpw_arzi, s_cplpw_wiltp, s_cplpw_fldcap, s_cplpw_crdep, &
         s_cplpw_irawd, s_cplpw_capris, s_cplpw_crdepm(12), s_cplpw_irawdm(12), s_cplpw_irrate(20), &
         s_cplpw_irrsrc(3, 3), s_cplpw_irrtgt(5), s_cplpw_ceps(5), s_cplpw_surs, s_cplpw_uzs, &
         s_cplpw_ifws, s_cplpw_lzs, s_cplpw_agws, s_cplpw_gwvs, s_cplpw_tgws, s_cplpw_gwel, &
         s_cplpw_inffac, s_cplpw_petadj, s_cplpw_pwst4(5), s_cplpw_cepsc(5), s_cplpw_uzsn, &
         s_cplpw_nsur, s_cplpw_intfw, s_cplpw_irc, s_cplpw_lzetp, s_cplpw_surss, s_cplpw_src, &
         s_cplpw_dec, s_cplpw_ifwk1, s_cplpw_ifwk2, s_cplpw_lzfrac, s_cplpw_rlzrat, s_cplpw_rparm, &
         s_cplpw_rzwsc, s_cplpw_rzws, s_cplpw_pwcf1(6, 5), s_cplpw_pwcf3(12, 5), &
         s_cplpw_pwcf5(6, 5), &
         s_cplpw_pwcf7(2, 5), s_cplpw_cepo(5), s_cplpw_suri, s_cplpw_irrcf1(2, 5), &
         s_cplpw_irrcf2(3, 5), s_cplpw_irrcf3(6, 5)
   REAL, PUBLIC :: s_cplpw_lgtmp
   INTEGER, PUBLIC :: s_cplpw_dum1, s_cplpw_dum2, s_cplpw_dum3(25), s_cplpw_dum4, s_cplpw_dum5(12), &
         s_cplpw_dum6(43), s_cplpw_dum7(33), s_cplpw_dum8(6), s_cplpw_dum9(22), s_cplpw_dum10(6), &
         s_cplpw_dum11(5), s_cplpw_dum12(10), s_cplpw_dum13(3), s_cplpw_dum14, s_cplpw_dum15(210), &
         s_cplpw_dum16(10), s_cplpw_dumper(16553)
   INTEGER, PUBLIC :: s_cplpw_asvec(12), s_cplpw_unit(7), s_cplpw_timfg(6), s_cplpw_datim(5), &
         s_cplpw_pwpm1(14), s_cplpw_irpm1(5)
   REAL, PUBLIC :: s_cplpw_wyield, s_cplpw_surli, s_cplpw_uzli, s_cplpw_ifwli, s_cplpw_lzli, &
         s_cplpw_agwli, s_cplpw_irrinp, s_cplpw_pwpm2(7), s_cplpw_pwpm3(7), s_cplpw_pwpm5(2), &
         s_cplpw_pwpm6(5), s_cplpw_pwpm7(6), s_cplpw_soilm(5), s_cplpw_irpm2(7), s_cplpw_pwst1(13), &
         s_cplpw_pwst3(2), s_cplpw_pers, s_cplpw_pwst5(10), s_cplpw_irst1(2), s_cplpw_supy, &
         s_cplpw_suro, s_cplpw_ifwo, s_cplpw_agwo, s_cplpw_pero, s_cplpw_igwi, s_cplpw_pet, &
         s_cplpw_cepe(5), s_cplpw_suret, s_cplpw_uzet, s_cplpw_lzet, s_cplpw_agwet, s_cplpw_baset, &
         s_cplpw_taet, s_cplpw_ifwi, s_cplpw_uzi, s_cplpw_infil, s_cplpw_perc, s_cplpw_lzi, &
         s_cplpw_agwi, s_cplpw_watin, s_cplpw_watdif, s_cplpw_irrdem, s_cplpw_irshrt, &
         s_cplpw_irdraw(3), s_cplpw_irrapp(6)
   ! CPLSE.INC
   INTEGER, PUBLIC :: s_cplse_airtfg, s_cplse_snowfg, s_cplse_pwatfg, s_cplse_sedfg, s_cplse_pstfg, &
         s_cplse_pwgfg, s_cplse_pqalfg, s_cplse_mstlfg, s_cplse_pestfg, s_cplse_nitrfg, &
         s_cplse_phosfg, s_cplse_tracfg, s_cplse_agfg, s_cplse_pflag(12), s_cplse_bflag(12), &
         s_cplse_pivl, s_cplse_bivl, s_cplse_pyrend, s_cplse_byrend, s_cplse_perpfg, s_cplse_perbfg&
         , &
         s_cplse_uunits, s_cplse_iunits, s_cplse_ounits, s_cplse_punit(2), s_cplse_bunit(2), &
         s_cplse_messu, s_cplse_msgfl, s_cplse_lsno, s_cplse_lsid(5), s_cplse_nday(12), &
         s_cplse_ndays, s_cplse_dumw(2), s_cplse_hrfg, s_cplse_dayfg, s_cplse_stfg, s_cplse_edayfg, &
         s_cplse_emonfg, s_cplse_epyrfg, s_cplse_ebyrfg, s_cplse_yr, s_cplse_mon, s_cplse_day, &
         s_cplse_hr, s_cplse_min, s_cplse_ivl, s_cplse_ivl1, s_cplse_pivlno, s_cplse_bivlno, &
         s_cplse_nxtmon, s_cplse_spafp, s_cplse_spaknd, s_cplse_spivl, s_cplse_spopno, &
         s_cplse_spout, s_cplse_spnund, s_cplse_dumgen(13), s_cplse_precfp, s_cplse_snocfp, &
         s_cplse_rnffp, s_cplse_csnofg, s_cplse_ncanpy, s_cplse_ssfp, s_cplse_sofp, s_cplse_slsdfp, &
         s_cplse_covmfp(5), s_cplse_crvfg, s_cplse_vsivfg, s_cplse_sdopfg, s_cplse_drydfg, &
         s_cplse_detsfp, s_cplse_stcfp, s_cplse_covrfp, s_cplse_wsdfp, s_cplse_csdfp, &
         s_cplse_sosdfp, s_cplse_detfp, s_cplse_nvsifp
   REAL, PUBLIC :: s_cplse_delt, s_cplse_delt60, s_cplse_delt5, s_cplse_preca, s_cplse_snocov, &
         s_cplse_rainf, s_cplse_surs, s_cplse_pwcf1(6, 5), s_cplse_sdif(5), s_cplse_smpf, &
         s_cplse_krer, s_cplse_jrer, s_cplse_affix, s_cplse_kser, s_cplse_jser, s_cplse_kger, &
         s_cplse_jger, s_cplse_coverm(12, 5), s_cplse_nvsim(12), s_cplse_dets, s_cplse_stcap, &
         s_cplse_cover(5), s_cplse_sdcf1(2, 5), s_cplse_sosed, s_cplse_sdcf3(2, 5)
   INTEGER, PUBLIC :: s_cplse_dum1, s_cplse_dum2, s_cplse_dum3(125), s_cplse_dum4(29), s_cplse_dum5&
         (40), &
         s_cplse_dum6(5), s_cplse_dum7(48), s_cplse_dum8(12), s_cplse_dum9(557), &
         s_cplse_dum10(40), s_cplse_dum11(11), s_cplse_dum12(162), s_cplse_dum13(41), &
         s_cplse_dumper(16644)
   INTEGER, PUBLIC :: s_cplse_asvec(12), s_cplse_unit(7), s_cplse_timfg(6), s_cplse_datim(5), &
         s_cplse_sedpm1(3)
   REAL, PUBLIC :: s_cplse_suro, s_cplse_slsed, s_cplse_wssd, s_cplse_scrsd, s_cplse_det, &
         s_cplse_nvsi
   ! CPLSN.INC
   INTEGER, PUBLIC :: s_cplsn_airtfg, s_cplsn_snowfg, s_cplsn_pwatfg, s_cplsn_sedfg, s_cplsn_pstfg, &
         s_cplsn_pwgfg, s_cplsn_pqalfg, s_cplsn_mstlfg, s_cplsn_pestfg, s_cplsn_nitrfg, &
         s_cplsn_phosfg, s_cplsn_tracfg, s_cplsn_agfg, s_cplsn_pflag(12), s_cplsn_bflag(12), &
         s_cplsn_pivl, s_cplsn_bivl, s_cplsn_pyrend, s_cplsn_byrend, s_cplsn_perpfg, s_cplsn_perbfg&
         , &
         s_cplsn_uunits, s_cplsn_iunits, s_cplsn_ounits, s_cplsn_punit(2), s_cplsn_bunit(2), &
         s_cplsn_messu, s_cplsn_msgfl, s_cplsn_lsno, s_cplsn_lsid(5), s_cplsn_nday(12), &
         s_cplsn_ndays, s_cplsn_dumw(2), s_cplsn_hrfg, s_cplsn_dayfg, s_cplsn_stfg, s_cplsn_edayfg, &
         s_cplsn_emonfg, s_cplsn_epyrfg, s_cplsn_ebyrfg, s_cplsn_yr, s_cplsn_mon, s_cplsn_day, &
         s_cplsn_hr, s_cplsn_min, s_cplsn_ivl, s_cplsn_ivl1, s_cplsn_pivlno, s_cplsn_bivlno, &
         s_cplsn_nxtmon, s_cplsn_spafp, s_cplsn_spaknd, s_cplsn_spivl, s_cplsn_spopno, &
         s_cplsn_spout, s_cplsn_spnund, s_cplsn_dumgen(13), s_cplsn_precfp, s_cplsn_airtfp, &
         s_cplsn_dtgfp, s_cplsn_winmfp, s_cplsn_solrfp, s_cplsn_ccfp, s_cplsn_icefg, s_cplsn_snopfg&
         , &
         s_cplsn_vkmfg, s_cplsn_dryfg, s_cplsn_iregfg, s_cplsn_snoffg, s_cplsn_rainfg, &
         s_cplsn_hr6fg, s_cplsn_snwcnt(1), s_cplsn_snecnt(2), s_cplsn_packfp, s_cplsn_pffp, &
         s_cplsn_pwfp, s_cplsn_pifp, s_cplsn_pdepfp, s_cplsn_covxfp, s_cplsn_nhtsfp, s_cplsn_xlnmfp&
         , &
         s_cplsn_rdpffp, s_cplsn_skycfp, s_cplsn_snocfp, s_cplsn_dullfp, s_cplsn_albfp, &
         s_cplsn_paktfp, s_cplsn_dewtfp, s_cplsn_snotfp, s_cplsn_snffp, s_cplsn_prnfp, &
         s_cplsn_snefp, s_cplsn_wyfp, s_cplsn_meltfp, s_cplsn_rnffp
   REAL, PUBLIC :: s_cplsn_delt, s_cplsn_delt60, s_cplsn_delt5, s_cplsn_airtmp, s_cplsn_snif(5), &
         s_cplsn_dtmpg, s_cplsn_winmov, s_cplsn_solrad, s_cplsn_svp(40), s_cplsn_lat, s_cplsn_melev&
         , &
         s_cplsn_shade, s_cplsn_snowcf, s_cplsn_covind, s_cplsn_kmelt, s_cplsn_tbase, &
         s_cplsn_rdcsn, s_cplsn_tsnow, s_cplsn_snoevp, s_cplsn_ccfact, s_cplsn_mwater, &
         s_cplsn_mgmelt, s_cplsn_kmeltm(12), s_cplsn_packf, s_cplsn_packw, s_cplsn_packi, &
         s_cplsn_pdepth, s_cplsn_covinx, s_cplsn_neghts, s_cplsn_xlnmlt, s_cplsn_rdenpf, &
         s_cplsn_skyclr, s_cplsn_snocov, s_cplsn_dull, s_cplsn_albedo, s_cplsn_paktmp, &
         s_cplsn_dewtmp, s_cplsn_snotmp, s_cplsn_snst4(5), s_cplsn_rdnsn, s_cplsn_mneghs, &
         s_cplsn_packwc, s_cplsn_neght, s_cplsn_gmeltr, s_cplsn_compct, s_cplsn_snowep, &
         s_cplsn_mostht, s_cplsn_vap, s_cplsn_sncf1(5, 5), s_cplsn_sncf2(2, 5), s_cplsn_rainf
   INTEGER, PUBLIC :: s_cplsn_dum1(3), s_cplsn_dum2(25), s_cplsn_dum3, s_cplsn_dumper(17681)
   INTEGER, PUBLIC :: s_cplsn_asvec(12), s_cplsn_unit(7), s_cplsn_timfg(6), s_cplsn_datim(5)
   REAL, PUBLIC :: s_cplsn_prec, s_cplsn_snpm1(7), s_cplsn_snpm2(6), s_cplsn_snst1(7), &
         s_cplsn_snst2(5), s_cplsn_snst3(3), s_cplsn_pack, s_cplsn_snowf, s_cplsn_prain, &
         s_cplsn_snowe, s_cplsn_wyield, s_cplsn_melt, s_cplsn_pakin, s_cplsn_pakdif
   ! CPLST.INC
   INTEGER, PUBLIC :: s_cplst_airtfg, s_cplst_snowfg, s_cplst_pwatfg, s_cplst_sedfg, s_cplst_pstfg, &
         s_cplst_pwgfg, s_cplst_pqalfg, s_cplst_mstlfg, s_cplst_pestfg, s_cplst_nitrfg, &
         s_cplst_phosfg, s_cplst_tracfg, s_cplst_agfg, s_cplst_pflag(12), s_cplst_bflag(12), &
         s_cplst_pivl, s_cplst_bivl, s_cplst_pyrend, s_cplst_byrend, s_cplst_perpfg, s_cplst_perbfg&
         , &
         s_cplst_uunits, s_cplst_iunits, s_cplst_ounits, s_cplst_punit(2), s_cplst_bunit(2), &
         s_cplst_messu, s_cplst_msgfl, s_cplst_lsno, s_cplst_lsid(5), s_cplst_nday(12), &
         s_cplst_ndays, s_cplst_dumw(2), s_cplst_hrfg, s_cplst_dayfg, s_cplst_stfg, s_cplst_edayfg, &
         s_cplst_emonfg, s_cplst_epyrfg, s_cplst_ebyrfg, s_cplst_yr, s_cplst_mon, s_cplst_day, &
         s_cplst_hr, s_cplst_min, s_cplst_ivl, s_cplst_ivl1, s_cplst_pivlno, s_cplst_bivlno, &
         s_cplst_nxtmon, s_cplst_spafp, s_cplst_spaknd, s_cplst_spivl, s_cplst_spopno, &
         s_cplst_spout, s_cplst_spnund, s_cplst_dumgen(13), s_cplst_airtfp, s_cplst_sltvfg, &
         s_cplst_ultvfg, s_cplst_lgtvfg, s_cplst_tsopfg, s_cplst_airtcx, s_cplst_sltfp, &
         s_cplst_ultfp, s_cplst_lgtfp
   REAL, PUBLIC :: s_cplst_delt, s_cplst_delt60, s_cplst_delt5, s_cplst_airtmp, s_cplst_airts, &
         s_cplst_asltm(12), s_cplst_bsltm(12), s_cplst_ultp1m(12), s_cplst_ultp2m(12), &
         s_cplst_lgtp1m(12), s_cplst_lgtp2m(12), s_cplst_airtc, s_cplst_sltmp, s_cplst_ultmp, &
         s_cplst_lgtmp, s_cplst_airtcs, s_cplst_aslt, s_cplst_bslt, s_cplst_ultp1, s_cplst_ultp2, &
         s_cplst_lgtp1, s_cplst_lgtp2
   INTEGER, PUBLIC :: s_cplst_dum1(29), s_cplst_dum2(1212), s_cplst_dumper(16553)
   INTEGER, PUBLIC :: s_cplst_asvec(12), s_cplst_unit(7), s_cplst_timfg(6), s_cplst_datim(5), &
         s_cplst_ptpm1(4), s_cplst_ptstfp(4)
   REAL, PUBLIC :: s_cplst_ptst1(4), s_cplst_ptst2(6)
   ! CPLTG.INC
   INTEGER, PUBLIC :: s_cpltg_plotfl, s_cpltg_npt, s_cpltg_nmn, s_cpltg_lablfg, s_cpltg_pyrend, &
         s_cpltg_ncurv, s_cpltg_typefg, s_cpltg_messu, s_cpltg_msgfl, s_cpltg_pltno, s_cpltg_spafp, &
         s_cpltg_spaknd, s_cpltg_spivl, s_cpltg_spopno, s_cpltg_spout, s_cpltg_spnund, s_cpltg_duma&
         (12), &
         s_cpltg_uunits, s_cpltg_title(10), s_cpltg_ylabl(5), s_cpltg_cuvdat(9, 99), &
         s_cpltg_nday(12), s_cpltg_pivl, s_cpltg_yr, s_cpltg_mon, s_cpltg_day, s_cpltg_hr, &
         s_cpltg_min, s_cpltg_ivl, s_cpltg_ivl1, s_cpltg_ndays, s_cpltg_pivlno, s_cpltg_stfg, &
         s_cpltg_pltflg, s_cpltg_ptfp(20), s_cpltg_mnfp(99), s_cpltg_pivltm, s_cpltg_currec
   REAL, PUBLIC :: s_cpltg_ymin, s_cpltg_ymax, s_cpltg_ivlin, s_cpltg_thresh, s_cpltg_delt, &
         s_cpltg_val(99)
   INTEGER, PUBLIC :: s_cpltg_dumplt(16816)
   INTEGER, PUBLIC :: s_cpltg_asvec(1), s_cpltg_pltinf(7), s_cpltg_code(1), s_cpltg_glabl(15), &
         s_cpltg_datim(5)
   REAL, PUBLIC :: s_cpltg_scale(4)
   ! CPLTR.INC
   INTEGER, PUBLIC :: s_cpltr_airtfg, s_cpltr_snowfg, s_cpltr_pwatfg, s_cpltr_sedfg, s_cpltr_pstfg, &
         s_cpltr_pwgfg, s_cpltr_pqalfg, s_cpltr_mstlfg, s_cpltr_pestfg, s_cpltr_nitrfg, &
         s_cpltr_phosfg, s_cpltr_tracfg, s_cpltr_agfg, s_cpltr_pflag(12), s_cpltr_bflag(12), &
         s_cpltr_pivl, s_cpltr_bivl, s_cpltr_pyrend, s_cpltr_byrend, s_cpltr_perpfg, s_cpltr_perbfg&
         , &
         s_cpltr_uunits, s_cpltr_iunits, s_cpltr_ounits, s_cpltr_punit(2), s_cpltr_bunit(2), &
         s_cpltr_messu, s_cpltr_msgfl, s_cpltr_lsno, s_cpltr_lsid(5), s_cpltr_nday(12), &
         s_cpltr_ndays, s_cpltr_dumw(2), s_cpltr_hrfg, s_cpltr_dayfg, s_cpltr_stfg, s_cpltr_edayfg, &
         s_cpltr_emonfg, s_cpltr_epyrfg, s_cpltr_ebyrfg, s_cpltr_yr, s_cpltr_mon, s_cpltr_day, &
         s_cpltr_hr, s_cpltr_min, s_cpltr_ivl, s_cpltr_ivl1, s_cpltr_pivlno, s_cpltr_bivlno, &
         s_cpltr_nxtmon, s_cpltr_spafp, s_cpltr_spaknd, s_cpltr_spivl, s_cpltr_spopno, &
         s_cpltr_spout, s_cpltr_spnund, s_cpltr_dumgen(13), s_cpltr_precfp, s_cpltr_mstfp(5), &
         s_cpltr_fracfp(8), s_cpltr_aggtfg, s_cpltr_litrsx(5), s_cpltr_traffp(2), s_cpltr_tracfp(2)&
         , &
         s_cpltr_tradfg(4), s_cpltr_trwcnt(1), s_cpltr_strsfp, s_cpltr_utrsfp, s_cpltr_itrsfp, &
         s_cpltr_ltrsfp, s_cpltr_atrsfp, s_cpltr_trsufp, s_cpltr_tstrfp(5), s_cpltr_sstrfp(3), &
         s_cpltr_potrfp, s_cpltr_traddx(2), s_cpltr_tradwx(2), s_cpltr_tradpx(2)
   REAL, PUBLIC :: s_cpltr_delt, s_cpltr_delt60, s_cpltr_delt5, s_cpltr_snif(5), s_cpltr_mst(5), &
         s_cpltr_frac(8), s_cpltr_trlif(5, 5), s_cpltr_tracid(5), s_cpltr_trafxm(12, 2), &
         s_cpltr_tracnm(12, 2), s_cpltr_strsu, s_cpltr_utrsu, s_cpltr_itrsu, s_cpltr_ltrsu, &
         s_cpltr_atrsu, s_cpltr_tottr(5), s_cpltr_trcfx1(5, 5), s_cpltr_trcfx2(3, 5), s_cpltr_potrs&
         , &
         s_cpltr_trcfx3(2, 5), s_cpltr_trcfx4(2, 5), s_cpltr_tradep(2)
   INTEGER, PUBLIC :: s_cpltr_dum1(3), s_cpltr_dum2(28), s_cpltr_dum3(3484), s_cpltr_dum4(505), &
         s_cpltr_dum5(3201), s_cpltr_dumper(10448)
   INTEGER, PUBLIC :: s_cpltr_asvec(12), s_cpltr_unit(7), s_cpltr_timfg(6), s_cpltr_datim(5)
   REAL, PUBLIC :: s_cpltr_prec, s_cpltr_litrs(5), s_cpltr_trst1(5), s_cpltr_trsu, s_cpltr_tstrs(5)&
         , &
         s_cpltr_sstrs(5), s_cpltr_traddr(2), s_cpltr_tradwt(2)
   ! CREPT.INC
   INTEGER, PUBLIC :: s_crept_maxsrc, s_crept_maxcon, s_crept_maxtim, s_crept_maxacc
   PARAMETER(s_crept_maxsrc=99)
   PARAMETER(s_crept_maxcon=50)
   PARAMETER(s_crept_maxtim=500)
   PARAMETER(s_crept_maxacc=10000)
   INTEGER, PUBLIC :: s_crept_title(15), s_crept_reptfl, s_crept_ncon, s_crept_nsrc, s_crept_formfg&
         , &
         s_crept_cwid, s_crept_pwid, s_crept_plin, s_crept_pcode, s_crept_pyrend, s_crept_reptno, &
         s_crept_msgfl, s_crept_messu, s_crept_ndays, s_crept_uunits, s_crept_nday(12), &
         s_crept_sdate(5), s_crept_trnkwd(7), s_crept_srched(5), s_crept_srctrc, s_crept_timhed(5), &
         s_crept_timtrc, s_crept_sttrfg, s_crept_srcid(5, s_crept_maxsrc), s_crept_conid(5, &
         s_crept_maxcon), s_crept_trncod(s_crept_maxcon), s_crept_sdig(s_crept_maxcon), &
         s_crept_decpla(s_crept_maxcon), s_crept_yr, s_crept_mon, s_crept_day, s_crept_hr, &
         s_crept_min, s_crept_ivl, s_crept_ivl1, s_crept_pivlno, s_crept_edayfg, s_crept_emonfg, &
         s_crept_epyrfg, s_crept_curtim, s_crept_mtim, s_crept_timlab(3, s_crept_maxtim), &
         s_crept_ifp(s_crept_maxcon, s_crept_maxsrc)
   REAL, PUBLIC :: s_crept_delt, s_crept_accum(s_crept_maxacc)
   INTEGER, PUBLIC :: s_crept_dumrep(575)
   INTEGER, PUBLIC :: s_crept_asvec(1), s_crept_rptinf(9), s_crept_datim(5)
   ! CRHAC.INC
   INTEGER, PUBLIC :: s_crhac_mxcons, s_crhac_mxgqal, s_crhac_mxgq2
   PARAMETER(s_crhac_mxcons=10)
   PARAMETER(s_crhac_mxgqal=7)
   PARAMETER(s_crhac_mxgq2=14)
   INTEGER, PUBLIC :: s_crhac_hydrfg, s_crhac_adfg, s_crhac_consfg, s_crhac_htfg, s_crhac_sedfg, &
         s_crhac_gqfg, s_crhac_oxfg, s_crhac_nutfg, s_crhac_plkfg, s_crhac_phfg, s_crhac_acidfg, &
         s_crhac_dumz(2), s_crhac_pflag(11), s_crhac_bflag(11), s_crhac_dumy(1), s_crhac_pivl, &
         s_crhac_bivl, s_crhac_pyrend, s_crhac_byrend, s_crhac_rchpfg, s_crhac_rchbfg, &
         s_crhac_uunits, s_crhac_iunits, s_crhac_ounits, s_crhac_punit(2), s_crhac_bunit(2), &
         s_crhac_messu, s_crhac_msgfl, s_crhac_rchno, s_crhac_rchid(5), s_crhac_nday(12), &
         s_crhac_ndays, s_crhac_lkfg, s_crhac_nexits, s_crhac_hrfg, s_crhac_dayfg, s_crhac_stfg, &
         s_crhac_edayfg, s_crhac_emonfg, s_crhac_epyrfg, s_crhac_ebyrfg, s_crhac_yr, s_crhac_mon, &
         s_crhac_day, s_crhac_hr, s_crhac_min, s_crhac_ivl, s_crhac_ivl1, s_crhac_pivlno, &
         s_crhac_bivlno, s_crhac_nxtmon, s_crhac_spafp, s_crhac_spaknd, s_crhac_spivl, &
         s_crhac_spopno, s_crhac_spout, s_crhac_spnund, s_crhac_dumgen(13), s_crhac_volfp, &
         s_crhac_avdfp, s_crhac_ncons, s_crhac_cnfp(s_crhac_mxcons), s_crhac_twfp, &
         s_crhac_ssedfp(4), &
         s_crhac_gqif1x(s_crhac_mxgqal), s_crhac_rcdqfp(s_crhac_mxgqal), s_crhac_gqif2x(3, &
         s_crhac_mxgqal), s_crhac_rcsqfp(4, s_crhac_mxgqal), s_crhac_tiqalx(s_crhac_mxgqal), &
         s_crhac_phvfp, s_crhac_rocfp, s_crhac_biofp(s_crhac_mxgqal), &
         s_crhac_gqaffp(s_crhac_mxgqal), &
         s_crhac_gqacfp(s_crhac_mxgqal), s_crhac_ngqual, s_crhac_tempfg, s_crhac_phflag, &
         s_crhac_roxfg, s_crhac_cldfg, s_crhac_sdfg, s_crhac_phytfg, s_crhac_lat, s_crhac_gqadfg(&
         s_crhac_mxgq2), s_crhac_gqpm2(7, s_crhac_mxgqal), s_crhac_daugfg(s_crhac_mxgqal), &
         s_crhac_gdaufg(6), s_crhac_qalfg(7, s_crhac_mxgqal), s_crhac_qalgfg(s_crhac_mxgqal), &
         s_crhac_gqalfg(7), s_crhac_ngq3, s_crhac_litfg, s_crhac_lset, s_crhac_gqecnt(8), &
         s_crhac_gqwcnt(s_crhac_mxgqal), s_crhac_dqfp(s_crhac_mxgqal), s_crhac_sqfp(6, &
         s_crhac_mxgqal), s_crhac_rdfp(s_crhac_mxgqal), s_crhac_rsfp(12, s_crhac_mxgqal), &
         s_crhac_rrfp(s_crhac_mxgqal)
   INTEGER, PUBLIC :: s_crhac_pdfp(s_crhac_mxgqal), s_crhac_ddfp(7, s_crhac_mxgqal), s_crhac_rodfp(&
         s_crhac_mxgqal), s_crhac_dsfp(4, s_crhac_mxgqal), s_crhac_rosfp(4, s_crhac_mxgqal), &
         s_crhac_troqfp(s_crhac_mxgqal), s_crhac_sqdfp(7, s_crhac_mxgqal), s_crhac_adfp(7, &
         s_crhac_mxgqal), s_crhac_odfp(mxexit, s_crhac_mxgqal), s_crhac_osfp(mxexit, 3, &
         s_crhac_mxgqal), s_crhac_tosfp(mxexit, s_crhac_mxgqal), s_crhac_toqfp(mxexit, &
         s_crhac_mxgqal), s_crhac_gqaddx(s_crhac_mxgqal), s_crhac_gqadwx(s_crhac_mxgqal), &
         s_crhac_gqadpx(s_crhac_mxgqal), s_crhac_acflag(14), s_crhac_numchm, s_crhac_numcon, &
         s_crhac_numgql, s_crhac_acname(7, 3), s_crhac_acecnt(10), s_crhac_acwcnt(5), &
         s_crhac_accnfp(7), s_crhac_acstfp(7), s_crhac_acinfp(7), s_crhac_rcacix(7), s_crhac_acf1fp&
         (7), &
         s_crhac_acf2fp(mxexit, 7), s_crhac_acfcfp(s_crhac_mxcons), s_crhac_acfgfp(s_crhac_mxgqal), &
         s_crhac_acphfp
   REAL, PUBLIC :: s_crhac_delt, s_crhac_delt60, s_crhac_delts, s_crhac_avdep, s_crhac_srovol, &
         s_crhac_erovol, s_crhac_sovol(mxexit), s_crhac_eovol(mxexit), s_crhac_cfpres, s_crhac_tw, &
         s_crhac_rsed(10), s_crhac_ssed(4), s_crhac_sdcf1(4, 5), s_crhac_sdcf2(4, 5), &
         s_crhac_sdcf3(mxexit, 4, 5), s_crhac_gqif1(s_crhac_mxgqal, 5), s_crhac_gqif2(4, &
         s_crhac_mxgqal, 5), &
         s_crhac_tiqal(s_crhac_mxgqal), s_crhac_phval, s_crhac_roc, s_crhac_bio(s_crhac_mxgqal), &
         s_crhac_gqid(5, s_crhac_mxgqal), s_crhac_qtyid(2, s_crhac_mxgqal), s_crhac_concid(&
         s_crhac_mxgqal), &
         s_crhac_conv(s_crhac_mxgqal), s_crhac_cinv(s_crhac_mxgqal), &
         s_crhac_gqafxm(12, s_crhac_mxgqal), s_crhac_gqacnm(12, s_crhac_mxgqal), s_crhac_tempm(12), &
         s_crhac_phvalm(12), s_crhac_hydpm(4, s_crhac_mxgqal), s_crhac_rocm(12), s_crhac_roxpm(2, &
         s_crhac_mxgqal), s_crhac_sdcncm(12), s_crhac_phym(12), s_crhac_cldm(12), s_crhac_alph(18), &
         s_crhac_gamm(18), s_crhac_del(18), s_crhac_lit(18, 4), s_crhac_photpm(20, s_crhac_mxgqal), &
         s_crhac_fact1, s_crhac_kcld(18), s_crhac_cfgas(s_crhac_mxgqal), s_crhac_biom(12, &
         s_crhac_mxgqal), s_crhac_biopm(2, s_crhac_mxgqal), s_crhac_genpm(2, s_crhac_mxgqal), &
         s_crhac_c(s_crhac_mxgqal, s_crhac_mxgqal, 6), s_crhac_adpm(6, 3, s_crhac_mxgqal), &
         s_crhac_addcpm(4, s_crhac_mxgqal), s_crhac_twat, s_crhac_phy, s_crhac_sdcnc, s_crhac_cld, &
         s_crhac_dqal(s_crhac_mxgqal), s_crhac_sqal(6, s_crhac_mxgqal), s_crhac_rdqal(&
         s_crhac_mxgqal), &
         s_crhac_rsqal(12, s_crhac_mxgqal), s_crhac_rrqal(s_crhac_mxgqal), &
         s_crhac_gqcf1(s_crhac_mxgqal, 5), s_crhac_gqcf2(7, s_crhac_mxgqal, 5), s_crhac_gqcf3(&
         s_crhac_mxgqal, &
         5), s_crhac_gqcf4(4, s_crhac_mxgqal, 5), s_crhac_gqcf5(4, s_crhac_mxgqal, &
         5), s_crhac_troqal(s_crhac_mxgqal)
   REAL, PUBLIC :: s_crhac_gqcf6(7, s_crhac_mxgqal, 5), s_crhac_gqcf7(7, s_crhac_mxgqal, 5), &
         s_crhac_gqcf8(mxexit, s_crhac_mxgqal, 5), s_crhac_gqcf9(mxexit, 3, s_crhac_mxgqal, 5), &
         s_crhac_tosqal(mxexit, s_crhac_mxgqal), s_crhac_toqal(mxexit, s_crhac_mxgqal), &
         s_crhac_gqcf10(s_crhac_mxgqal, 5), s_crhac_gqcf11(s_crhac_mxgqal, 5), s_crhac_gqadep(&
         s_crhac_mxgqal)&
         , s_crhac_acparm(7), s_crhac_acconc(7), s_crhac_acstor(7, 5), &
         s_crhac_acinfl(7, 5), s_crhac_acflx1(7, 5), s_crhac_acflx2(mxexit, 7, 5), s_crhac_acflxc(&
         s_crhac_mxcons, 5), s_crhac_acflxg(s_crhac_mxgqal, 5), s_crhac_acflx3(7, 5), s_crhac_acph, &
         s_crhac_acconv(7)
   REAL(KIND=REAL64), PUBLIC :: s_crhac_vol, s_crhac_vols, s_crhac_con(s_crhac_mxcons), &
         s_crhac_gqst(s_crhac_mxgqal, 5)
   INTEGER, PUBLIC :: s_crhac_dum1(3765), s_crhac_dum2(712), s_crhac_dum3(110), s_crhac_dum4(602), &
         s_crhac_dum5(8088), s_crhac_dum6(90), s_crhac_dum7(370), s_crhac_dum8(100), s_crhac_dum9(&
         553), &
         s_crhac_dum10(230), s_crhac_dum11, s_crhac_dum12(181), s_crhac_dum13(14), &
         s_crhac_dum14(4), s_crhac_dum15(8), s_crhac_dum16(20), s_crhac_dum17(2445), s_crhac_dumrch&
         (31407)
   INTEGER, PUBLIC :: s_crhac_asvec(11), s_crhac_unit(7), s_crhac_timfg(6), s_crhac_datim(5), &
         s_crhac_gqpm1(8)
   REAL, PUBLIC :: s_crhac_depscr(4), s_crhac_rosed(4), s_crhac_osed(mxexit, 4), s_crhac_idqal(&
         s_crhac_mxgqal&
         ), s_crhac_isqal(4, s_crhac_mxgqal), s_crhac_pdqal(s_crhac_mxgqal), &
         s_crhac_ddqal(7, s_crhac_mxgqal), s_crhac_rodqal(s_crhac_mxgqal), s_crhac_dsqal(4, &
         s_crhac_mxgqal), s_crhac_rosqal(4, s_crhac_mxgqal), s_crhac_sqdec(7, s_crhac_mxgqal), &
         s_crhac_adqal(7, s_crhac_mxgqal), s_crhac_odqal(mxexit, s_crhac_mxgqal), s_crhac_osqal(&
         mxexit, 3, &
         s_crhac_mxgqal), s_crhac_gqaddr(s_crhac_mxgqal), s_crhac_gqadwt(s_crhac_mxgqal)
   ! CRHAD.INC
   INTEGER, PUBLIC :: s_crhad_hydrfg, s_crhad_adfg, s_crhad_consfg, s_crhad_htfg, s_crhad_sedfg, &
         s_crhad_gqfg, s_crhad_oxfg, s_crhad_nutfg, s_crhad_plkfg, s_crhad_phfg, s_crhad_acidfg, &
         s_crhad_dumz(2), s_crhad_pflag(11), s_crhad_bflag(11), s_crhad_dumy(1), s_crhad_pivl, &
         s_crhad_bivl, s_crhad_pyrend, s_crhad_byrend, s_crhad_rchpfg, s_crhad_rchbfg, &
         s_crhad_uunits, s_crhad_iunits, s_crhad_ounits, s_crhad_punit(2), s_crhad_bunit(2), &
         s_crhad_messu, s_crhad_msgfl, s_crhad_rchno, s_crhad_rchid(5), s_crhad_nday(12), &
         s_crhad_ndays, s_crhad_lkfg, s_crhad_nexits, s_crhad_hrfg, s_crhad_dayfg, s_crhad_stfg, &
         s_crhad_edayfg, s_crhad_emonfg, s_crhad_epyrfg, s_crhad_ebyrfg, s_crhad_yr, s_crhad_mon, &
         s_crhad_day, s_crhad_hr, s_crhad_min, s_crhad_ivl, s_crhad_ivl1, s_crhad_pivlno, &
         s_crhad_bivlno, s_crhad_nxtmon, s_crhad_spafp, s_crhad_spaknd, s_crhad_spivl, &
         s_crhad_spopno, s_crhad_spout, s_crhad_spnund, s_crhad_dumgen(13), s_crhad_precfp, &
         s_crhad_volfp, s_crhad_ofp(mxexit)
   REAL, PUBLIC :: s_crhad_delt, s_crhad_delt60, s_crhad_delts, s_crhad_prec, s_crhad_ks, &
         s_crhad_ro, s_crhad_ros, s_crhad_o(mxexit), s_crhad_os(mxexit), s_crhad_crrat, &
         s_crhad_srovol, s_crhad_erovol, s_crhad_sovol(mxexit), s_crhad_eovol(mxexit)
   REAL(KIND=REAL64), PUBLIC :: s_crhad_vol, s_crhad_vols
   INTEGER, PUBLIC :: s_crhad_dum1(505), s_crhad_dum2(207), s_crhad_dum3(2015), s_crhad_dum4(1035), &
         s_crhad_dum5(720), s_crhad_dum6(101), s_crhad_dum7(711), s_crhad_dum8(500), s_crhad_dum9(&
         7464), &
         s_crhad_dumrch(40593)
   INTEGER, PUBLIC :: s_crhad_asvec(11), s_crhad_unit(7), s_crhad_timfg(6), s_crhad_datim(5)
   REAL, PUBLIC :: s_crhad_arovol(2), s_crhad_aovol(mxexit, 2)
   ! CRHCO.INC
   INTEGER, PUBLIC :: s_crhco_mxcons, s_crhco_mxcon2
   PARAMETER(s_crhco_mxcons=10)
   PARAMETER(s_crhco_mxcon2=20)
   INTEGER, PUBLIC :: s_crhco_hydrfg, s_crhco_adfg, s_crhco_consfg, s_crhco_htfg, s_crhco_sedfg, &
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
         s_crhco_volfp, s_crhco_safp, s_crhco_icnfp(s_crhco_mxcons), s_crhco_rccnfp(s_crhco_mxcons)&
         , &
         s_crhco_coaffp(s_crhco_mxcons), s_crhco_coacfp(s_crhco_mxcons), s_crhco_ncons, &
         s_crhco_coadfg(s_crhco_mxcon2), s_crhco_cnwcnt(s_crhco_mxcons), s_crhco_cnfp(&
         s_crhco_mxcons), &
         s_crhco_rocnfp(s_crhco_mxcons), s_crhco_ocnfp(mxexit, s_crhco_mxcons), &
         s_crhco_coaddx(s_crhco_mxcons), s_crhco_coadwx(s_crhco_mxcons), s_crhco_coadpx(&
         s_crhco_mxcons)
   REAL, PUBLIC :: s_crhco_delt, s_crhco_delt60, s_crhco_delts, s_crhco_prec, s_crhco_sarea, &
         s_crhco_srovol, s_crhco_erovol, s_crhco_sovol(mxexit), s_crhco_eovol(mxexit), s_crhco_cnif&
         (&
         s_crhco_mxcons, 5), s_crhco_conid(5, s_crhco_mxcons), s_crhco_cqtyid(2, s_crhco_mxcons), &
         s_crhco_cconcd(2, s_crhco_mxcons), s_crhco_cconv(s_crhco_mxcons), s_crhco_coafxm(12, &
         s_crhco_mxcons), s_crhco_coacnm(12, s_crhco_mxcons), s_crhco_cncf1(s_crhco_mxcons, 5), &
         s_crhco_cncf2(mxexit, s_crhco_mxcons, 5), s_crhco_cncf3(s_crhco_mxcons, 5), s_crhco_cncf4(&
         s_crhco_mxcons, 5), s_crhco_coadep(s_crhco_mxcons)
   REAL(KIND=REAL64), PUBLIC :: s_crhco_vol, s_crhco_vols, s_crhco_con(s_crhco_mxcons), &
         s_crhco_cnst(s_crhco_mxcons, 5)
   INTEGER, PUBLIC :: s_crhco_dum1(505), s_crhco_dum2(207), s_crhco_dum3(3051), s_crhco_dum4(715), &
         s_crhco_dum5(107), s_crhco_dum6(605), s_crhco_dum7(8085), s_crhco_dumrch(39502)
   INTEGER, PUBLIC :: s_crhco_asvec(11), s_crhco_unit(7), s_crhco_timfg(6), s_crhco_datim(5)
   REAL, PUBLIC :: s_crhco_icon(s_crhco_mxcons), s_crhco_rocon(s_crhco_mxcons), s_crhco_ocon(mxexit&
         , &
         s_crhco_mxcons), s_crhco_coaddr(s_crhco_mxcons), s_crhco_coadwt(s_crhco_mxcons)
   REAL(KIND=REAL64), PUBLIC :: s_crhco_rcon(s_crhco_mxcons)
   ! CRHGE.INC
   INTEGER, PUBLIC :: s_crhge_hydrfg, s_crhge_adfg, s_crhge_consfg, s_crhge_htfg, s_crhge_sedfg, &
         s_crhge_gqfg, s_crhge_oxfg, s_crhge_nutfg, s_crhge_plkfg, s_crhge_phfg, s_crhge_acidfg, &
         s_crhge_dumz(2), s_crhge_pflag(11), s_crhge_bflag(11), s_crhge_dumy(1), s_crhge_pivl, &
         s_crhge_bivl, s_crhge_pyrend, s_crhge_byrend, s_crhge_rchpfg, s_crhge_rchbfg, &
         s_crhge_uunits, s_crhge_iunits, s_crhge_ounits, s_crhge_punit(2), s_crhge_bunit(2), &
         s_crhge_messu, s_crhge_msgfl, s_crhge_rchno, s_crhge_rchid(5), s_crhge_nday(12), &
         s_crhge_ndays, s_crhge_lkfg, s_crhge_nexits, s_crhge_hrfg, s_crhge_dayfg, s_crhge_stfg, &
         s_crhge_edayfg, s_crhge_emonfg, s_crhge_epyrfg, s_crhge_ebyrfg, s_crhge_yr, s_crhge_mon, &
         s_crhge_day, s_crhge_hr, s_crhge_min, s_crhge_ivl, s_crhge_ivl1, s_crhge_pivlno, &
         s_crhge_bivlno, s_crhge_nxtmon, s_crhge_spafp, s_crhge_spaknd, s_crhge_spivl, &
         s_crhge_spopno, s_crhge_spout, s_crhge_spnund, s_crhge_dumgen(13)
   REAL, PUBLIC :: s_crhge_delt, s_crhge_delt60, s_crhge_delts
   INTEGER, PUBLIC :: s_crhge_dumrch(53889)
   INTEGER, PUBLIC :: s_crhge_asvec(11), s_crhge_unit(7), s_crhge_timfg(6), s_crhge_datim(5)
   ! CRHGQ.INC
   INTEGER, PUBLIC :: s_crhgq_mxgqal, s_crhgq_mxgq2
   PARAMETER(s_crhgq_mxgqal=7)
   PARAMETER(s_crhgq_mxgq2=14)
   INTEGER, PUBLIC :: s_crhgq_hydrfg, s_crhgq_adfg, s_crhgq_consfg, s_crhgq_htfg, s_crhgq_sedfg, &
         s_crhgq_gqfg, s_crhgq_oxfg, s_crhgq_nutfg, s_crhgq_plkfg, s_crhgq_phfg, s_crhgq_acidfg, &
         s_crhgq_dumz(2), s_crhgq_pflag(11), s_crhgq_bflag(11), s_crhgq_dumy(1), s_crhgq_pivl, &
         s_crhgq_bivl, s_crhgq_pyrend, s_crhgq_byrend, s_crhgq_rchpfg, s_crhgq_rchbfg, &
         s_crhgq_uunits, s_crhgq_iunits, s_crhgq_ounits, s_crhgq_punit(2), s_crhgq_bunit(2), &
         s_crhgq_messu, s_crhgq_msgfl, s_crhgq_rchno, s_crhgq_rchid(5), s_crhgq_nday(12), &
         s_crhgq_ndays, s_crhgq_lkfg, s_crhgq_nexits, s_crhgq_hrfg, s_crhgq_dayfg, s_crhgq_stfg, &
         s_crhgq_edayfg, s_crhgq_emonfg, s_crhgq_epyrfg, s_crhgq_ebyrfg, s_crhgq_yr, s_crhgq_mon, &
         s_crhgq_day, s_crhgq_hr, s_crhgq_min, s_crhgq_ivl, s_crhgq_ivl1, s_crhgq_pivlno, &
         s_crhgq_bivlno, s_crhgq_nxtmon, s_crhgq_spafp, s_crhgq_spaknd, s_crhgq_spivl, &
         s_crhgq_spopno, s_crhgq_spout, s_crhgq_spnund, s_crhgq_dumgen(13), s_crhgq_precfp, &
         s_crhgq_aux1fg, s_crhgq_aux2fg, s_crhgq_avdfp, s_crhgq_safp, s_crhgq_avvfp, s_crhgq_ccfp, &
         s_crhgq_wdfp, s_crhgq_twfp, s_crhgq_ssedfp(4), s_crhgq_gqif1x(s_crhgq_mxgqal), &
         s_crhgq_rcdqfp(s_crhgq_mxgqal), s_crhgq_gqif2x(3, s_crhgq_mxgqal), s_crhgq_rcsqfp(4, &
         s_crhgq_mxgqal), s_crhgq_tiqalx(s_crhgq_mxgqal), s_crhgq_phvfp, s_crhgq_rocfp, &
         s_crhgq_biofp(s_crhgq_mxgqal), s_crhgq_gqaffp(s_crhgq_mxgqal), s_crhgq_gqacfp(&
         s_crhgq_mxgqal), &
         s_crhgq_ngqual, s_crhgq_tempfg, s_crhgq_phflag, s_crhgq_roxfg, &
         s_crhgq_cldfg, s_crhgq_sdfg, s_crhgq_phytfg, s_crhgq_lat, s_crhgq_gqadfg(s_crhgq_mxgq2), &
         s_crhgq_gqpm2(7, s_crhgq_mxgqal), s_crhgq_daugfg(s_crhgq_mxgqal), s_crhgq_gdaufg(6), &
         s_crhgq_qalfg(7, s_crhgq_mxgqal), s_crhgq_qalgfg(s_crhgq_mxgqal), s_crhgq_gqalfg(7), &
         s_crhgq_ngq3, s_crhgq_litfg, s_crhgq_lset, s_crhgq_gqecnt(8), s_crhgq_gqwcnt(&
         s_crhgq_mxgqal), &
         s_crhgq_dqfp(s_crhgq_mxgqal), s_crhgq_sqfp(6, s_crhgq_mxgqal), &
         s_crhgq_rdfp(s_crhgq_mxgqal), s_crhgq_rsfp(12, s_crhgq_mxgqal)
   INTEGER, PUBLIC :: s_crhgq_rrfp(s_crhgq_mxgqal), s_crhgq_pdfp(s_crhgq_mxgqal), s_crhgq_ddfp(7, &
         s_crhgq_mxgqal), s_crhgq_rodfp(s_crhgq_mxgqal), s_crhgq_dsfp(4, s_crhgq_mxgqal), &
         s_crhgq_rosfp(4, s_crhgq_mxgqal), s_crhgq_troqfp(s_crhgq_mxgqal), s_crhgq_sqdfp(7, &
         s_crhgq_mxgqal), s_crhgq_adfp(7, s_crhgq_mxgqal), s_crhgq_odfp(mxexit, s_crhgq_mxgqal), &
         s_crhgq_osfp(mxexit, 3, s_crhgq_mxgqal), s_crhgq_tosfp(mxexit, s_crhgq_mxgqal), &
         s_crhgq_toqfp(mxexit, s_crhgq_mxgqal), s_crhgq_gqaddx(s_crhgq_mxgqal), s_crhgq_gqadwx(&
         s_crhgq_mxgqal&
         ), s_crhgq_gqadpx(s_crhgq_mxgqal), s_crhgq_reamfg, s_crhgq_dopfg, &
         s_crhgq_phyfg, s_crhgq_pyfp
   REAL, PUBLIC :: s_crhgq_delt, s_crhgq_delt60, s_crhgq_delts, s_crhgq_prec, s_crhgq_delth, &
         s_crhgq_len, s_crhgq_stcor, s_crhgq_avdep, s_crhgq_sarea, s_crhgq_avvel, s_crhgq_srovol, &
         s_crhgq_erovol, s_crhgq_sovol(MXEXIT), s_crhgq_eovol(MXEXIT), s_crhgq_cloud, s_crhgq_wind, &
         s_crhgq_elev, s_crhgq_cfsaex, s_crhgq_cfpres, s_crhgq_tw, s_crhgq_rsed(10), &
         s_crhgq_ssed(4), &
         s_crhgq_sdcf1(4, 5), s_crhgq_sdcf2(4, 5), s_crhgq_sdcf3(MXEXIT, 4, 5), &
         s_crhgq_gqif1(s_crhgq_mxgqal, 5), s_crhgq_gqif2(4, s_crhgq_mxgqal, 5), &
         s_crhgq_tiqal(s_crhgq_mxgqal), &
         s_crhgq_phval, s_crhgq_roc, s_crhgq_bio(s_crhgq_mxgqal), s_crhgq_gqid(5, s_crhgq_mxgqal), &
         s_crhgq_qtyid(2, s_crhgq_mxgqal), s_crhgq_concid(s_crhgq_mxgqal), s_crhgq_conv(&
         s_crhgq_mxgqal), &
         s_crhgq_cinv(s_crhgq_mxgqal), s_crhgq_gqafxm(12, s_crhgq_mxgqal), &
         s_crhgq_gqacnm(12, s_crhgq_mxgqal), s_crhgq_tempm(12), s_crhgq_phvalm(12), &
         s_crhgq_hydpm(4, s_crhgq_mxgqal), &
         s_crhgq_rocm(12), s_crhgq_roxpm(2, s_crhgq_mxgqal), s_crhgq_sdcncm(12), &
         s_crhgq_phym(12), s_crhgq_cldm(12), s_crhgq_alph(18), s_crhgq_gamm(18), s_crhgq_del(18), &
         s_crhgq_lit(18, 4), s_crhgq_photpm(20, s_crhgq_mxgqal), s_crhgq_fact1, s_crhgq_kcld(18), &
         s_crhgq_cfgas(s_crhgq_mxgqal), s_crhgq_biom(12, s_crhgq_mxgqal), s_crhgq_biopm(2, &
         s_crhgq_mxgqal), s_crhgq_genpm(2, s_crhgq_mxgqal), s_crhgq_c(s_crhgq_mxgqal, &
         s_crhgq_mxgqal, 6), s_crhgq_adpm(6, 3, s_crhgq_mxgqal), s_crhgq_addcpm(4, s_crhgq_mxgqal), &
         s_crhgq_twat, s_crhgq_phy, s_crhgq_sdcnc, s_crhgq_cld, s_crhgq_dqal(s_crhgq_mxgqal), &
         s_crhgq_sqal(6, s_crhgq_mxgqal), s_crhgq_rdqal(s_crhgq_mxgqal), s_crhgq_rsqal(12, &
         s_crhgq_mxgqal), s_crhgq_rrqal(s_crhgq_mxgqal), s_crhgq_gqcf1(s_crhgq_mxgqal, 5), &
         s_crhgq_gqcf2(7, s_crhgq_mxgqal, 5)
   REAL, PUBLIC :: s_crhgq_gqcf3(s_crhgq_mxgqal, 5), s_crhgq_gqcf4(4, s_crhgq_mxgqal, 5), &
         s_crhgq_gqcf5(4, s_crhgq_mxgqal, 5), s_crhgq_troqal(s_crhgq_mxgqal), s_crhgq_gqcf6(7, &
         s_crhgq_mxgqal, 5), s_crhgq_gqcf7(7, s_crhgq_mxgqal, 5), s_crhgq_gqcf8(mxexit, &
         s_crhgq_mxgqal, 5), s_crhgq_gqcf9(mxexit, 3, s_crhgq_mxgqal, 5), s_crhgq_tosqal(mxexit, &
         s_crhgq_mxgqal), s_crhgq_toqal(mxexit, s_crhgq_mxgqal), s_crhgq_gqcf10(s_crhgq_mxgqal, 5), &
         s_crhgq_gqcf11(s_crhgq_mxgqal, 5), s_crhgq_gqadep(s_crhgq_mxgqal), s_crhgq_cforea, &
         s_crhgq_reakt, s_crhgq_tcginv, s_crhgq_reak, s_crhgq_expred, s_crhgq_exprev, &
         s_crhgq_korea, &
         s_crhgq_phyto, s_crhgq_ph
   REAL(KIND=REAL64), PUBLIC :: s_crhgq_vol, s_crhgq_vols, s_crhgq_gqst(s_crhgq_mxgqal, 5)
   INTEGER, PUBLIC :: s_crhgq_dum1(505), s_crhgq_dum2(207), s_crhgq_dum3(1523), s_crhgq_dum4(505), &
         s_crhgq_dum5(1004), s_crhgq_dum6(14), s_crhgq_dum7(712), s_crhgq_dum8(2), &
         s_crhgq_dum9(709), &
         s_crhgq_dum10(2), s_crhgq_dum11(8084), s_crhgq_dum12(1097), s_crhgq_dum13(2), &
         s_crhgq_dum14(4), s_crhgq_dum15(2), s_crhgq_dum16(5), s_crhgq_dum17, s_crhgq_dum18(27), &
         s_crhgq_dum19(230), s_crhgq_dum20, s_crhgq_dum21(181), s_crhgq_dum22(14), s_crhgq_dum23(4)&
         , &
         s_crhgq_dum24(8), s_crhgq_dum25(20), s_crhgq_dum26(23), s_crhgq_dum27(4), s_crhgq_dum28(6)&
         , &
         s_crhgq_dum29(29), s_crhgq_dum30(1319), s_crhgq_dum31(229), s_crhgq_dum32(33), &
         s_crhgq_dum33(670), s_crhgq_dumrch(32089)
   INTEGER, PUBLIC :: s_crhgq_asvec(11), s_crhgq_unit(7), s_crhgq_timfg(6), s_crhgq_datim(5), &
         s_crhgq_gqpm1(8)
   REAL, PUBLIC :: s_crhgq_depscr(4), s_crhgq_rosed(4), s_crhgq_osed(mxexit, 4), s_crhgq_idqal(&
         s_crhgq_mxgqal&
         ), s_crhgq_isqal(4, s_crhgq_mxgqal), s_crhgq_pdqal(s_crhgq_mxgqal), &
         s_crhgq_ddqal(7, s_crhgq_mxgqal), s_crhgq_rodqal(s_crhgq_mxgqal), s_crhgq_dsqal(4, &
         s_crhgq_mxgqal), s_crhgq_rosqal(4, s_crhgq_mxgqal), s_crhgq_sqdec(7, s_crhgq_mxgqal), &
         s_crhgq_adqal(7, s_crhgq_mxgqal), s_crhgq_odqal(mxexit, s_crhgq_mxgqal), s_crhgq_osqal(&
         mxexit, 3, &
         s_crhgq_mxgqal), s_crhgq_gqaddr(s_crhgq_mxgqal), s_crhgq_gqadwt(s_crhgq_mxgqal), &
         s_crhgq_oxpm4(4)
   ! CRHHD.INC
   INTEGER, PUBLIC :: s_crhhd_hydrfg, s_crhhd_adfg, s_crhhd_consfg, s_crhhd_htfg, s_crhhd_sedfg, &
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
         s_crhhd_rcvfp, s_crhhd_civlfp(mxcat), s_crhhd_rccvfp(mxcat), s_crhhd_precfp, s_crhhd_pevfp&
         , &
         s_crhhd_colifp(mxexit), s_crhhd_odgtfp(mxexit), s_crhhd_codgtx(mxexit, mxcat), &
         s_crhhd_ncats, s_crhhd_vconfg, s_crhhd_aux1fg, s_crhhd_aux2fg, s_crhhd_aux3fg, &
         s_crhhd_odfvfg(mxexit), s_crhhd_odgtfg(mxexit), s_crhhd_funct(mxexit), s_crhhd_vzerpt, &
         s_crhhd_nrows, s_crhhd_ncols, s_crhhd_nodfv, s_crhhd_nodgt, s_crhhd_irexit, s_crhhd_cprec, &
         s_crhhd_cevap, s_crhhd_cfvol(mxexit), s_crhhd_ncogt, s_crhhd_cprecc(mxcusr), &
         s_crhhd_cevapc(mxcusr), s_crhhd_cevapp(mxcusr), s_crhhd_cfvolc(mxcusr, mxexit), &
         s_crhhd_cfvolp(mxcusr, mxexit), s_crhhd_cogtc(mxcusr), s_crhhd_cogte(mxcusr), &
         s_crhhd_dumirr, s_crhhd_rowpt, s_crhhd_hywcnt(2), s_crhhd_hyecnt(6), s_crhhd_dwhead, &
         s_crhhd_volfp, s_crhhd_cvolfp(mxcat)
   INTEGER, PUBLIC :: s_crhhd_cdfvfp(mxexit, mxcat), s_crhhd_depfp, s_crhhd_stagfp, s_crhhd_avdfp, &
         s_crhhd_twidfp, s_crhhd_hradfp, s_crhhd_safp, s_crhhd_avvfp, s_crhhd_avsfp, s_crhhd_ustfp, &
         s_crhhd_taufp, s_crhhd_rofp, s_crhhd_crofp(mxcat), s_crhhd_ofp(mxexit), s_crhhd_cofp(&
         mxexit, mxcat), &
         s_crhhd_prsfp, s_crhhd_vevfp, s_crhhd_rovfp, s_crhhd_crovfp(mxcat), &
         s_crhhd_ovfp(mxexit), s_crhhd_covfp(mxexit, mxcat), s_crhhd_rirdmx, s_crhhd_rirshx, &
         s_crhhd_dwunit, s_crhhd_dts, s_crhhd_nnode, s_crhhd_ncond, s_crhhd_nweir, s_crhhd_norif, &
         s_crhhd_idwfp(100), s_crhhd_idwqfp(100), s_crhhd_rowqfp, s_crhhd_cnode1(100), &
         s_crhhd_cnode2(100), s_crhhd_cshape(100), s_crhhd_wnode1(10), s_crhhd_wnode2(10), &
         s_crhhd_wtype(10), s_crhhd_wflap(10), s_crhhd_wec(10), s_crhhd_wshape(10), s_crhhd_dumdww(&
         20), &
         s_crhhd_onode1(10), s_crhhd_onode2(10), s_crhhd_otype(10), s_crhhd_oflap(10), &
         s_crhhd_oshape(10), s_crhhd_dumdwo(20), s_crhhd_dumdwq, s_crhhd_dwwqfg
   REAL, PUBLIC :: s_crhhd_delt, s_crhhd_delt60, s_crhhd_delts, s_crhhd_hyif(5), s_crhhd_hyifc(&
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
   REAL, PUBLIC :: s_crhhd_woff(10), s_crhhd_wcd(10), s_crhhd_wcd2(10), s_crhhd_wgeom1(10), &
         s_crhhd_wgeom2(10), s_crhhd_wgeom3(10), s_crhhd_wgeom4(10), s_crhhd_ooff(10), s_crhhd_ocd(&
         10), &
         s_crhhd_orat(10), s_crhhd_ogeom1(10), s_crhhd_ogeom2(10), s_crhhd_ogeom3(10), &
         s_crhhd_ogeom4(10), s_crhhd_dwwqnm(2), s_crhhd_dwwqun, s_crhhd_dwdeca, s_crhhd_ndwqin(100)
   REAL(KIND=REAL64), PUBLIC :: s_crhhd_irminv, s_crhhd_vol, s_crhhd_vols, s_crhhd_prevol(4), &
         s_crhhd_rirwdl, s_crhhd_cvol(mxcat)
   INTEGER, PUBLIC :: s_crhhd_dumrch(40606)
   INTEGER, PUBLIC :: s_crhhd_asvec(11), s_crhhd_unit(7), s_crhhd_timfg(6), s_crhhd_datim(5), &
         s_crhhd_hypm1(19), s_crhhd_categ(8), s_crhhd_hystx(5), s_crhhd_hycf1x(3)
   REAL, PUBLIC :: s_crhhd_ivol, s_crhhd_civol(mxcat), s_crhhd_hyst(5), s_crhhd_roflo(2), &
         s_crhhd_oflo(mxexit, 2), s_crhhd_prsupy, s_crhhd_volev, s_crhhd_rovol, s_crhhd_crovol(&
         mxcat), &
         s_crhhd_ovol(mxexit), s_crhhd_covol(mxexit, mxcat), s_crhhd_rirdem, s_crhhd_rirsht
   REAL(KIND=REAL64), PUBLIC :: s_crhhd_volume(2)
   ! CRHHT.INC
   INTEGER, PUBLIC :: s_crhht_hydrfg, s_crhht_adfg, s_crhht_consfg, s_crhht_htfg, s_crhht_sedfg, &
         s_crhht_gqfg, s_crhht_oxfg, s_crhht_nutfg, s_crhht_plkfg, s_crhht_phfg, s_crhht_acidfg, &
         s_crhht_dumz(2), s_crhht_pflag(11), s_crhht_bflag(11), s_crhht_dumy(1), s_crhht_pivl, &
         s_crhht_bivl, s_crhht_pyrend, s_crhht_byrend, s_crhht_rchpfg, s_crhht_rchbfg, &
         s_crhht_uunits, s_crhht_iunits, s_crhht_ounits, s_crhht_punit(2), s_crhht_bunit(2), &
         s_crhht_messu, s_crhht_msgfl, s_crhht_rchno, s_crhht_rchid(5), s_crhht_nday(12), &
         s_crhht_ndays, s_crhht_lkfg, s_crhht_nexits, s_crhht_hrfg, s_crhht_dayfg, s_crhht_stfg, &
         s_crhht_edayfg, s_crhht_emonfg, s_crhht_epyrfg, s_crhht_ebyrfg, s_crhht_yr, s_crhht_mon, &
         s_crhht_day, s_crhht_hr, s_crhht_min, s_crhht_ivl, s_crhht_ivl1, s_crhht_pivlno, &
         s_crhht_bivlno, s_crhht_nxtmon, s_crhht_spafp, s_crhht_spaknd, s_crhht_spivl, &
         s_crhht_spopno, s_crhht_spout, s_crhht_spnund, s_crhht_dumgen(13), s_crhht_precfp, &
         s_crhht_volfp, s_crhht_avdfp, s_crhht_ihtfp, s_crhht_rchtfp, s_crhht_solfp, s_crhht_ccfp, &
         s_crhht_dewfp, s_crhht_gatfp, s_crhht_wdfp, s_crhht_dsolfp, s_crhht_bedflg, s_crhht_tgflg, &
         s_crhht_tstop, s_crhht_shadfg, s_crhht_tgrndx, s_crhht_htwcnt, s_crhht_twfp, &
         s_crhht_airtfp, s_crhht_shdfp, s_crhht_athtfp, s_crhht_rohtfp, s_crhht_ohtfp(mxexit), &
         s_crhht_htcf4x(7)
   REAL, PUBLIC :: s_crhht_delt, s_crhht_delt60, s_crhht_delts, s_crhht_prec, s_crhht_avdep, &
         s_crhht_srovol, s_crhht_erovol, s_crhht_sovol(mxexit), s_crhht_eovol(mxexit), s_crhht_htif&
         (5), &
         s_crhht_solrad, s_crhht_cloud, s_crhht_dewtmp, s_crhht_gatmp, s_crhht_wind, &
         s_crhht_dsolar, s_crhht_elev, s_crhht_eldat, s_crhht_cfsaex, s_crhht_katrad, s_crhht_kcond&
         , &
         s_crhht_kevap, s_crhht_lapse(24), s_crhht_cfpres, s_crhht_muddep, s_crhht_kmud, &
         s_crhht_kgrnd, s_crhht_tgrndm(12), s_crhht_delh(100), s_crhht_tgrnd, s_crhht_deltt(100), &
         s_crhht_tmud, s_crhht_tmuddt, s_crhht_tw, s_crhht_airtmp, s_crhht_shdfac, s_crhht_htcf2(2, &
         5), s_crhht_htcf3(mxexit, 5), s_crhht_htcf4(7, 5)
   REAL(KIND=REAL64), PUBLIC :: s_crhht_vol, s_crhht_vols, s_crhht_htst(5)
   INTEGER, PUBLIC :: s_crhht_dum1(505), s_crhht_dum2(207), s_crhht_dum3(3051), s_crhht_dum4(712), &
         s_crhht_dum5(110), s_crhht_dum6(602), s_crhht_dum7(8088), s_crhht_dum8(1091), &
         s_crhht_dumrch(39128)
   INTEGER, PUBLIC :: s_crhht_asvec(11), s_crhht_unit(7), s_crhht_timfg(6), s_crhht_datim(5)
   REAL, PUBLIC :: s_crhht_iheat, s_crhht_htpm(6), s_crhht_htst2(2), s_crhht_htexch, s_crhht_roheat&
         , &
         s_crhht_oheat(mxexit), s_crhht_qtotal, s_crhht_qsolar, s_crhht_qlongw, s_crhht_qevap, &
         s_crhht_qcon, s_crhht_qprec, s_crhht_qbed
   REAL(KIND=REAL64), PUBLIC :: s_crhht_rheat
   ! CRHNU.INC
   INTEGER, PUBLIC :: s_crhnu_hydrfg, s_crhnu_adfg, s_crhnu_consfg, s_crhnu_htfg, s_crhnu_sedfg, &
         s_crhnu_gqfg, s_crhnu_oxfg, s_crhnu_nutfg, s_crhnu_plkfg, s_crhnu_phfg, s_crhnu_acidfg, &
         s_crhnu_dumz(2), s_crhnu_pflag(11), s_crhnu_bflag(11), s_crhnu_dumy(1), s_crhnu_pivl, &
         s_crhnu_bivl, s_crhnu_pyrend, s_crhnu_byrend, s_crhnu_rchpfg, s_crhnu_rchbfg, &
         s_crhnu_uunits, s_crhnu_iunits, s_crhnu_ounits, s_crhnu_punit(2), s_crhnu_bunit(2), &
         s_crhnu_messu, s_crhnu_msgfl, s_crhnu_rchno, s_crhnu_rchid(5), s_crhnu_nday(12), &
         s_crhnu_ndays, s_crhnu_lkfg, s_crhnu_nexits, s_crhnu_hrfg, s_crhnu_dayfg, s_crhnu_stfg, &
         s_crhnu_edayfg, s_crhnu_emonfg, s_crhnu_epyrfg, s_crhnu_ebyrfg, s_crhnu_yr, s_crhnu_mon, &
         s_crhnu_day, s_crhnu_hr, s_crhnu_min, s_crhnu_ivl, s_crhnu_ivl1, s_crhnu_pivlno, &
         s_crhnu_bivlno, s_crhnu_nxtmon, s_crhnu_spafp, s_crhnu_spaknd, s_crhnu_spivl, &
         s_crhnu_spopno, s_crhnu_spout, s_crhnu_spnund, s_crhnu_dumgen(13), s_crhnu_precfp, &
         s_crhnu_volfp, s_crhnu_safp, s_crhnu_wdfp, s_crhnu_twfp, s_crhnu_ssedfp(4), s_crhnu_phvfp, &
         s_crhnu_phflag, s_crhnu_benrfg, s_crhnu_nuif1x(4), s_crhnu_rcdnux(4), s_crhnu_nuif2x(3, 2)&
         , &
         s_crhnu_rcsnux(4, 2), s_crhnu_tnuifx(4), s_crhnu_nuaffp(3), s_crhnu_nuacfp(3), &
         s_crhnu_nuadfg(6), s_crhnu_tamfg, s_crhnu_no2fg, s_crhnu_po4fg, s_crhnu_amvfg, &
         s_crhnu_denfg, s_crhnu_adnhfg, s_crhnu_adpofg, s_crhnu_nuecnt(4), s_crhnu_nuwcnt(1), &
         s_crhnu_dnustx(6), s_crhnu_snh4x(3), s_crhnu_spo4x(3), s_crhnu_dnus2x(6), s_crhnu_rsnh4x(&
         12), &
         s_crhnu_rspo4x(12), s_crhnu_nustx(4), s_crhnu_nucf1x(4), s_crhnu_nucf2x(4, 2), &
         s_crhnu_tnuc1x(4), s_crhnu_nucf3x(4, 2), s_crhnu_nucf4x(7), s_crhnu_nucf5x(8), &
         s_crhnu_nucf6x(1), s_crhnu_nucf7x(6), s_crhnu_nucf8x(4, 2), s_crhnu_nucf9x(mxexit, 4), &
         s_crhnu_nuc10x(mxexit, 4, 2), s_crhnu_tnuc2x(mxexit, 4), s_crhnu_nuaddx(3), s_crhnu_nuadwx&
         (3), &
         s_crhnu_nuadpx(3)
   REAL, PUBLIC :: s_crhnu_delt, s_crhnu_delt60, s_crhnu_delts, s_crhnu_prec, s_crhnu_stcor, &
         s_crhnu_sarea, s_crhnu_srovol, s_crhnu_erovol, s_crhnu_sovol(mxexit), s_crhnu_eovol(mxexit&
         ), &
         s_crhnu_wind, s_crhnu_tw, s_crhnu_rsed(10), s_crhnu_ssed(4), s_crhnu_sdcf1(4, 5), &
         s_crhnu_sdcf2(4, 5), s_crhnu_sdcf3(mxexit, 4, 5), s_crhnu_phval, s_crhnu_phvalm(12), &
         s_crhnu_scrfac, s_crhnu_depcor, s_crhnu_avdepe, s_crhnu_dox, s_crhnu_bod, s_crhnu_korea, &
         s_crhnu_bodox, s_crhnu_oxcf3(9, 5), s_crhnu_oxcf4(8, 5), s_crhnu_nuif1(4, 5), &
         s_crhnu_nuif2(4, 2, 5), s_crhnu_tnuif(4), s_crhnu_nuafxm(12, 3), s_crhnu_nuacnm(12, 3), &
         s_crhnu_cvbn, s_crhnu_cvbo, s_crhnu_cvbp, s_crhnu_cvbpc, s_crhnu_cvbpn, s_crhnu_bpcntc, &
         s_crhnu_cvoc, s_crhnu_cvon, s_crhnu_cvop, s_crhnu_brtam(2), s_crhnu_brpo4(2), &
         s_crhnu_anaer, s_crhnu_bnh4(3), s_crhnu_bpo4(3), s_crhnu_ktam20, s_crhnu_kno220, &
         s_crhnu_tcnit, s_crhnu_kno320, s_crhnu_tcden, s_crhnu_denoxt, s_crhnu_expnvg, &
         s_crhnu_expnvl, s_crhnu_adnhpm(3), s_crhnu_adpopm(3), s_crhnu_no3, s_crhnu_tam, &
         s_crhnu_no2, s_crhnu_po4, s_crhnu_nh4, s_crhnu_nh3, s_crhnu_snh4(3), s_crhnu_spo4(3), &
         s_crhnu_rno3, s_crhnu_rtam, s_crhnu_rno2, s_crhnu_rpo4, s_crhnu_rnh4, s_crhnu_rnh3, &
         s_crhnu_rsnh4(12), s_crhnu_rspo4(12), s_crhnu_nust(4, 5), s_crhnu_nucf1(4, 5), &
         s_crhnu_nucf2(4, 2, 5), s_crhnu_tnucf1(4), s_crhnu_nucf3(4, 2, 5), s_crhnu_nucf4(7, 5), &
         s_crhnu_nucf5(8, 5), s_crhnu_nucf6(1, 5), s_crhnu_nucf7(6, 5), s_crhnu_nucf8(4, 2, 5), &
         s_crhnu_nucf9(mxexit, 4, 5), s_crhnu_nucf10(mxexit, 4, 2, 5), s_crhnu_tnucf2(mxexit, 4), &
         s_crhnu_decco2, s_crhnu_nucf11(3, 5), s_crhnu_nucf12(3, 5), s_crhnu_nuadep(3), s_crhnu_ph
   REAL(KIND=REAL64), PUBLIC :: s_crhnu_vol, s_crhnu_vols
   INTEGER, PUBLIC :: s_crhnu_dum1(505), s_crhnu_dum2(207), s_crhnu_dum3(3036), s_crhnu_dum4(14), &
         s_crhnu_dum5(715), s_crhnu_dum6(107), s_crhnu_dum7(605), s_crhnu_dum8(8085), s_crhnu_dum9(&
         1100), &
         s_crhnu_dum10(7), s_crhnu_dum11(266), s_crhnu_dum12, s_crhnu_dum13(181), &
         s_crhnu_dum14(14), s_crhnu_dum15(4), s_crhnu_dum16(8), s_crhnu_dum17(202), s_crhnu_dum18(&
         78), &
         s_crhnu_dum19(24), s_crhnu_dum20(395), s_crhnu_dum21(3721), s_crhnu_dum22(4), &
         s_crhnu_dum23(34), s_crhnu_dum24(26), s_crhnu_dum25(60), s_crhnu_dum26(17), s_crhnu_dum27(&
         1012), &
         s_crhnu_dumrch(32089)
   INTEGER, PUBLIC :: s_crhnu_asvec(11), s_crhnu_unit(7), s_crhnu_timfg(6), s_crhnu_datim(5), &
         s_crhnu_ino3fp, s_crhnu_itamfp, s_crhnu_ino2fp, s_crhnu_ipo4fp, s_crhnu_isnhfp(4), &
         s_crhnu_ispofp(4), s_crhnu_nupm1(7)
   REAL, PUBLIC :: s_crhnu_depscr(4), s_crhnu_rosed(4), s_crhnu_osed(mxexit, 4), s_crhnu_oxst(2), &
         s_crhnu_readox, s_crhnu_boddox, s_crhnu_bendox, s_crhnu_nitdox, s_crhnu_phydox, &
         s_crhnu_zoodox, s_crhnu_baldox, s_crhnu_totdox, s_crhnu_decbod, s_crhnu_bnrbod, &
         s_crhnu_snkbod, s_crhnu_denbod, s_crhnu_phybod, s_crhnu_zoobod, s_crhnu_balbod, &
         s_crhnu_totbod, s_crhnu_ino3, s_crhnu_itam, s_crhnu_ino2, s_crhnu_ipo4, s_crhnu_isnh4(4), &
         s_crhnu_ispo4(4), s_crhnu_nupm2(5), s_crhnu_nupm3(6), s_crhnu_nupm4(6), s_crhnu_nupm5(2), &
         s_crhnu_nuadpm(6), s_crhnu_dnust(6), s_crhnu_dnust2(6), s_crhnu_rrno3, s_crhnu_rrtam, &
         s_crhnu_rrno2, s_crhnu_rrpo4, s_crhnu_rono3, s_crhnu_rotam, s_crhnu_rono2, s_crhnu_ropo4, &
         s_crhnu_rosnh4(4), s_crhnu_rospo4(4), s_crhnu_dsnh4(4), s_crhnu_dspo4(4), s_crhnu_nitno3, &
         s_crhnu_denno3, s_crhnu_bodno3, s_crhnu_phyno3, s_crhnu_zoono3, s_crhnu_balno3, &
         s_crhnu_totno3, s_crhnu_nittam, s_crhnu_volnh3, s_crhnu_bnrtam, s_crhnu_bodtam, &
         s_crhnu_phytam, s_crhnu_zootam, s_crhnu_baltam, s_crhnu_tottam, s_crhnu_nitno2, &
         s_crhnu_bnrpo4, s_crhnu_bodpo4, s_crhnu_phypo4, s_crhnu_zoopo4, s_crhnu_balpo4, &
         s_crhnu_totpo4, s_crhnu_adnh4(4), s_crhnu_adpo4(4), s_crhnu_ono3(mxexit), s_crhnu_otam(&
         mxexit), &
         s_crhnu_ono2(mxexit), s_crhnu_opo4(mxexit), s_crhnu_osnh4(mxexit, 4), &
         s_crhnu_ospo4(mxexit, 4), s_crhnu_nuaddr(3), s_crhnu_nuadwt(3)
   ! CRHOX.INC
   INTEGER, PUBLIC :: s_crhox_hydrfg, s_crhox_adfg, s_crhox_consfg, s_crhox_htfg, s_crhox_sedfg, &
         s_crhox_gqfg, s_crhox_oxfg, s_crhox_nutfg, s_crhox_plkfg, s_crhox_phfg, s_crhox_acidfg, &
         s_crhox_dumz(2), s_crhox_pflag(11), s_crhox_bflag(11), s_crhox_dumy(1), s_crhox_pivl, &
         s_crhox_bivl, s_crhox_pyrend, s_crhox_byrend, s_crhox_rchpfg, s_crhox_rchbfg, &
         s_crhox_uunits, s_crhox_iunits, s_crhox_ounits, s_crhox_punit(2), s_crhox_bunit(2), &
         s_crhox_messu, s_crhox_msgfl, s_crhox_rchno, s_crhox_rchid(5), s_crhox_nday(12), &
         s_crhox_ndays, s_crhox_lkfg, s_crhox_nexits, s_crhox_hrfg, s_crhox_dayfg, s_crhox_stfg, &
         s_crhox_edayfg, s_crhox_emonfg, s_crhox_epyrfg, s_crhox_ebyrfg, s_crhox_yr, s_crhox_mon, &
         s_crhox_day, s_crhox_hr, s_crhox_min, s_crhox_ivl, s_crhox_ivl1, s_crhox_pivlno, &
         s_crhox_bivlno, s_crhox_nxtmon, s_crhox_spafp, s_crhox_spaknd, s_crhox_spivl, &
         s_crhox_spopno, s_crhox_spout, s_crhox_spnund, s_crhox_dumgen(13), s_crhox_precfp, &
         s_crhox_volfp, s_crhox_safp, s_crhox_gatfp, s_crhox_wdfp, s_crhox_twfp, s_crhox_gqalfg(7), &
         s_crhox_benrfg, s_crhox_oxifx(2), s_crhox_rcoxfp(2), s_crhox_reamfg, s_crhox_dopfg, &
         s_crhox_oxwcnt, s_crhox_dofp, s_crhox_bodfp, s_crhox_satfp, s_crhox_oxcf1x(2), &
         s_crhox_oxcf2x(mxexit, 2), s_crhox_oxcf3x(9), s_crhox_oxcf4x(8)
   REAL, PUBLIC :: s_crhox_delt, s_crhox_delt60, s_crhox_delts, s_crhox_prec, s_crhox_delth, &
         s_crhox_len, s_crhox_stcor, s_crhox_sarea, s_crhox_srovol, s_crhox_erovol, s_crhox_sovol(&
         MXEXIT), &
         s_crhox_eovol(MXEXIT), s_crhox_gatmp, s_crhox_wind, s_crhox_elev, s_crhox_cfpres, &
         s_crhox_tw, s_crhox_scrfac, s_crhox_depcor, s_crhox_avdepe, s_crhox_avvele, &
         s_crhox_oxif(2, 5), &
         s_crhox_kbod20, s_crhox_tcbod, s_crhox_kodset, s_crhox_supsat, s_crhox_cforea, &
         s_crhox_reakt, s_crhox_benod, s_crhox_tcben, s_crhox_expod, s_crhox_brbod(2), &
         s_crhox_exprel, s_crhox_tcginv, s_crhox_reak, s_crhox_expred, s_crhox_exprev, s_crhox_dox, &
         s_crhox_bod, s_crhox_oxst2(2, 5), s_crhox_satdo, s_crhox_oxcf1(2, 5), s_crhox_korea, &
         s_crhox_bodox, s_crhox_oxcf2(mxexit, 2, 5), s_crhox_oxcf3(9, 5), s_crhox_oxcf4(8, 5)
   REAL(KIND=REAL64), PUBLIC :: s_crhox_vol, s_crhox_vols
   INTEGER, PUBLIC :: s_crhox_dum1(505), s_crhox_dum2(207), s_crhox_dum3(2030), s_crhox_dum4(1004), &
         s_crhox_dum5(14), s_crhox_dum6(715), s_crhox_dum7(107), s_crhox_dum8(605), s_crhox_dum9(&
         8085), &
         s_crhox_dum10(1099), s_crhox_dum11(6), s_crhox_dum12(5), s_crhox_dum13(29), &
         s_crhox_dum14(230), s_crhox_dum15, s_crhox_dum16(809), s_crhox_dum17(3984), s_crhox_dum18(&
         4), &
         s_crhox_dumrch(34181)
   INTEGER, PUBLIC :: s_crhox_asvec(11), s_crhox_unit(7), s_crhox_timfg(6), s_crhox_datim(5), &
         s_crhox_idofp, s_crhox_iodfp, s_crhox_oxstx(2), s_crhox_rodofp, s_crhox_roodfp, &
         s_crhox_odofp(mxexit), s_crhox_oodfp(mxexit)
   REAL, PUBLIC :: s_crhox_idox, s_crhox_ibod, s_crhox_oxpm2(4), s_crhox_oxpm3(6), s_crhox_oxpm4(4)&
         , &
         s_crhox_oxst(2), s_crhox_rdox, s_crhox_rbod, s_crhox_rodox, s_crhox_robod, s_crhox_odox(&
         mxexit), &
         s_crhox_obod(mxexit), s_crhox_readox, s_crhox_boddox, s_crhox_bendox, &
         s_crhox_nitdox, s_crhox_phydox, s_crhox_zoodox, s_crhox_baldox, s_crhox_totdox, &
         s_crhox_prcdox, s_crhox_decbod, s_crhox_bnrbod, s_crhox_snkbod, s_crhox_denbod, &
         s_crhox_phybod, s_crhox_zoobod, s_crhox_balbod, s_crhox_totbod
   ! CRHPH.INC
   INTEGER, PUBLIC :: s_crhph_mxcons
   PARAMETER(s_crhph_mxcons=10)
   INTEGER, PUBLIC :: s_crhph_hydrfg, s_crhph_adfg, s_crhph_consfg, s_crhph_htfg, s_crhph_sedfg, &
         s_crhph_gqfg, s_crhph_oxfg, s_crhph_nutfg, s_crhph_plkfg, s_crhph_phfg, s_crhph_acidfg, &
         s_crhph_dumz(2), s_crhph_pflag(11), s_crhph_bflag(11), s_crhph_dumy(1), s_crhph_pivl, &
         s_crhph_bivl, s_crhph_pyrend, s_crhph_byrend, s_crhph_rchpfg, s_crhph_rchbfg, &
         s_crhph_uunits, s_crhph_iunits, s_crhph_ounits, s_crhph_punit(2), s_crhph_bunit(2), &
         s_crhph_messu, s_crhph_msgfl, s_crhph_rchno, s_crhph_rchid(5), s_crhph_nday(12), &
         s_crhph_ndays, s_crhph_lkfg, s_crhph_nexits, s_crhph_hrfg, s_crhph_dayfg, s_crhph_stfg, &
         s_crhph_edayfg, s_crhph_emonfg, s_crhph_epyrfg, s_crhph_ebyrfg, s_crhph_yr, s_crhph_mon, &
         s_crhph_day, s_crhph_hr, s_crhph_min, s_crhph_ivl, s_crhph_ivl1, s_crhph_pivlno, &
         s_crhph_bivlno, s_crhph_nxtmon, s_crhph_spafp, s_crhph_spaknd, s_crhph_spivl, &
         s_crhph_spopno, s_crhph_spout, s_crhph_spnund, s_crhph_dumgen(13), s_crhph_volfp, &
         s_crhph_ncons, s_crhph_cnfp(s_crhph_mxcons), s_crhph_twfp, s_crhph_benrfg, s_crhph_dofp, &
         s_crhph_decfg, s_crhph_phifx(2), s_crhph_rcphfp(2), s_crhph_phcnt, s_crhph_alkcon, &
         s_crhph_phecnt(2), s_crhph_phstx(3), s_crhph_satcfp, s_crhph_phcf1x(2), s_crhph_phcf2x(&
         mxexit, 2), &
         s_crhph_phcf3x(7)
   REAL, PUBLIC :: s_crhph_delt, s_crhph_delt60, s_crhph_delts, s_crhph_srovol, s_crhph_erovol, &
         s_crhph_sovol(mxexit), s_crhph_eovol(mxexit), s_crhph_cfpres, s_crhph_tw, s_crhph_scrfac, &
         s_crhph_depcor, s_crhph_avdepe, s_crhph_dox, s_crhph_korea, s_crhph_anaer, s_crhph_decco2, &
         s_crhph_pyco2, s_crhph_zoco2, s_crhph_baco2, s_crhph_phif(2, 5), s_crhph_cfcinv, &
         s_crhph_brco2(2), s_crhph_tic, s_crhph_co2, s_crhph_ph, s_crhph_satco2, &
         s_crhph_phcf1(2, 5), &
         s_crhph_phcf2(mxexit, 2, 5), s_crhph_phcf3(7, 5)
   REAL(KIND=REAL64), PUBLIC :: s_crhph_vol, s_crhph_vols, s_crhph_con(s_crhph_mxcons)
   INTEGER, PUBLIC :: s_crhph_dum1(3765), s_crhph_dum2(823), s_crhph_dum3(8691), s_crhph_dum4(90), &
         s_crhph_dum5(370), s_crhph_dum6(100), s_crhph_dum7(553), s_crhph_dum8(230), s_crhph_dum9, &
         s_crhph_dum10(4800), s_crhph_dum11(4), s_crhph_dum12(34), s_crhph_dum13(12), s_crhph_dum14&
         (14), &
         s_crhph_dum15(357), s_crhph_dum16(707), s_crhph_dum17(258), s_crhph_dum18(796), &
         s_crhph_dum19(107), s_crhph_dumrch(31970)
   INTEGER, PUBLIC :: s_crhph_asvec(11), s_crhph_unit(7), s_crhph_timfg(6), s_crhph_datim(5), &
         s_crhph_oxstx(2), s_crhph_iicfp, s_crhph_icdfp, s_crhph_phpm1(2), s_crhph_icfp, &
         s_crhph_cdfp, s_crhph_phfp, s_crhph_roicfp, s_crhph_rocdfp, s_crhph_oicfp(mxexit), &
         s_crhph_ocdfp(mxexit)
   REAL, PUBLIC :: s_crhph_oxst(2), s_crhph_itic, s_crhph_ico2, s_crhph_phpm2(3), s_crhph_phst(3), &
         s_crhph_rotic, s_crhph_roco2, s_crhph_otic(mxexit), s_crhph_oco2(mxexit), s_crhph_bodco2, &
         s_crhph_phyco2, s_crhph_zooco2, s_crhph_balco2, s_crhph_benco2, s_crhph_invco2, &
         s_crhph_totco2
   ! CRHPL.INC
   INTEGER, PUBLIC :: s_crhpl_hydrfg, s_crhpl_adfg, s_crhpl_consfg, s_crhpl_htfg, s_crhpl_sedfg, &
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
   INTEGER, PUBLIC :: s_crhpl_pkc10x(5)
   REAL, PUBLIC :: s_crhpl_delt, s_crhpl_delt60, s_crhpl_delts, s_crhpl_prec, s_crhpl_stcor, &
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
   REAL, PUBLIC :: s_crhpl_mbalgr(4), s_crhpl_tcbalg(4), s_crhpl_cmmnb(4), s_crhpl_cmmpb(4), &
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
   REAL(KIND=REAL64), PUBLIC :: s_crhpl_vol, s_crhpl_vols
   INTEGER, PUBLIC :: s_crhpl_dum1(505), s_crhpl_dum2(207), s_crhpl_dum3(3036), s_crhpl_dum4(14), &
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
   INTEGER, PUBLIC :: s_crhpl_asvec(11), s_crhpl_unit(7), s_crhpl_timfg(6), s_crhpl_datim(5), &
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
   REAL, PUBLIC :: s_crhpl_ibod, s_crhpl_oxst(2), s_crhpl_robod, s_crhpl_obod(mxexit), &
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
   REAL, PUBLIC :: s_crhpl_otorc(mxexit), s_crhpl_ototn(mxexit), s_crhpl_ototp(mxexit), &
         s_crhpl_pladdr(3), s_crhpl_pladwt(3), s_crhpl_snkphy, s_crhpl_zoophy, s_crhpl_dthphy, &
         s_crhpl_grophy, s_crhpl_totphy, s_crhpl_grozoo, s_crhpl_dthzoo, s_crhpl_totzoo, &
         s_crhpl_flxbal(3, 4), s_crhpl_grotba, s_crhpl_dthtba, s_crhpl_tottba, s_crhpl_snkorn, &
         s_crhpl_phyorn, s_crhpl_zooorn, s_crhpl_balorn, s_crhpl_totorn, s_crhpl_snkorp, &
         s_crhpl_phyorp, s_crhpl_zooorp, s_crhpl_balorp, s_crhpl_totorp, s_crhpl_snkorc, &
         s_crhpl_phyorc, s_crhpl_zooorc, s_crhpl_balorc, s_crhpl_totorc, s_crhpl_phst(3), &
         s_crhpl_bodco2, s_crhpl_phyco2, s_crhpl_zooco2, s_crhpl_balco2, s_crhpl_benco2, &
         s_crhpl_invco2, s_crhpl_totco2
   ! CRHRQ.INC
   INTEGER, PUBLIC :: s_crhrq_hydrfg, s_crhrq_adfg, s_crhrq_consfg, s_crhrq_htfg, s_crhrq_sedfg, &
         s_crhrq_gqfg, s_crhrq_oxfg, s_crhrq_nutfg, s_crhrq_plkfg, s_crhrq_phfg, s_crhrq_acidfg, &
         s_crhrq_dumz(2), s_crhrq_pflag(11), s_crhrq_bflag(11), s_crhrq_dumy(1), s_crhrq_pivl, &
         s_crhrq_bivl, s_crhrq_pyrend, s_crhrq_byrend, s_crhrq_rchpfg, s_crhrq_rchbfg, &
         s_crhrq_uunits, s_crhrq_iunits, s_crhrq_ounits, s_crhrq_punit(2), s_crhrq_bunit(2), &
         s_crhrq_messu, s_crhrq_msgfl, s_crhrq_rchno, s_crhrq_rchid(5), s_crhrq_nday(12), &
         s_crhrq_ndays, s_crhrq_lkfg, s_crhrq_nexits, s_crhrq_hrfg, s_crhrq_dayfg, s_crhrq_stfg, &
         s_crhrq_edayfg, s_crhrq_emonfg, s_crhrq_epyrfg, s_crhrq_ebyrfg, s_crhrq_yr, s_crhrq_mon, &
         s_crhrq_day, s_crhrq_hr, s_crhrq_min, s_crhrq_ivl, s_crhrq_ivl1, s_crhrq_pivlno, &
         s_crhrq_bivlno, s_crhrq_nxtmon, s_crhrq_spafp, s_crhrq_spaknd, s_crhrq_spivl, &
         s_crhrq_spopno, s_crhrq_spout, s_crhrq_spnund, s_crhrq_dumgen(13), s_crhrq_volfp, &
         s_crhrq_avdfp, s_crhrq_avvfp, s_crhrq_twfp, s_crhrq_benrfg, s_crhrq_tamfg, s_crhrq_no2fg, &
         s_crhrq_po4fg, s_crhrq_amvfg, s_crhrq_denfg, s_crhrq_adnhfg, s_crhrq_adpofg
   REAL, PUBLIC :: s_crhrq_delt, s_crhrq_delt60, s_crhrq_delts, s_crhrq_avdep, s_crhrq_avvel, &
         s_crhrq_tw, s_crhrq_scrvel, s_crhrq_scrmul, s_crhrq_rqflid(2), s_crhrq_scrfac, &
         s_crhrq_depcor, s_crhrq_avdepe, s_crhrq_avvele, s_crhrq_supsat, s_crhrq_dox, s_crhrq_bod, &
         s_crhrq_oxst2(2, 5), s_crhrq_satdo, s_crhrq_oxcf3(9, 5), s_crhrq_no3, s_crhrq_tam, &
         s_crhrq_no2, s_crhrq_po4, s_crhrq_nh4, s_crhrq_nh3, s_crhrq_rno3, s_crhrq_rtam, &
         s_crhrq_rno2, s_crhrq_rpo4, s_crhrq_rnh4, s_crhrq_rnh3, s_crhrq_rsnh4(12), s_crhrq_rspo4(&
         12), &
         s_crhrq_nust(4, 5)
   REAL(KIND=REAL64), PUBLIC :: s_crhrq_vol, s_crhrq_vols
   INTEGER, PUBLIC :: s_crhrq_dum1(3765), s_crhrq_dum2(712), s_crhrq_dum3(3), s_crhrq_dum4(106), &
         s_crhrq_dum5(602), s_crhrq_dum6(3), s_crhrq_dum7(9471), s_crhrq_dum8, s_crhrq_dum9(4800), &
         s_crhrq_dum10(19), s_crhrq_dum11(13), s_crhrq_dum12(77), s_crhrq_dum13(159), s_crhrq_dum14&
         (111), &
         s_crhrq_dum15(6), s_crhrq_dumrch(33899)
   INTEGER, PUBLIC :: s_crhrq_asvec(11), s_crhrq_unit(7), s_crhrq_timfg(6), s_crhrq_datim(5), &
         s_crhrq_nupm1(7)
   REAL, PUBLIC :: s_crhrq_scrpm(2), s_crhrq_oxst(2), s_crhrq_rdox, s_crhrq_rbod, s_crhrq_readox, &
         s_crhrq_boddox, s_crhrq_bendox, s_crhrq_nitdox, s_crhrq_phydox, s_crhrq_zoodox, &
         s_crhrq_baldox, s_crhrq_totdox, s_crhrq_dnust(6), s_crhrq_dnust2(6), s_crhrq_rrno3, &
         s_crhrq_rrtam, s_crhrq_rrno2, s_crhrq_rrpo4
   ! CRHSE.INC
   INTEGER, PUBLIC :: s_crhse_hydrfg, s_crhse_adfg, s_crhse_consfg, s_crhse_htfg, s_crhse_sedfg, &
         s_crhse_gqfg, s_crhse_oxfg, s_crhse_nutfg, s_crhse_plkfg, s_crhse_phfg, s_crhse_acidfg, &
         s_crhse_dumz(2), s_crhse_pflag(11), s_crhse_bflag(11), s_crhse_dumy(1), s_crhse_pivl, &
         s_crhse_bivl, s_crhse_pyrend, s_crhse_byrend, s_crhse_rchpfg, s_crhse_rchbfg, &
         s_crhse_uunits, s_crhse_iunits, s_crhse_ounits, s_crhse_punit(2), s_crhse_bunit(2), &
         s_crhse_messu, s_crhse_msgfl, s_crhse_rchno, s_crhse_rchid(5), s_crhse_nday(12), &
         s_crhse_ndays, s_crhse_lkfg, s_crhse_nexits, s_crhse_hrfg, s_crhse_dayfg, s_crhse_stfg, &
         s_crhse_edayfg, s_crhse_emonfg, s_crhse_epyrfg, s_crhse_ebyrfg, s_crhse_yr, s_crhse_mon, &
         s_crhse_day, s_crhse_hr, s_crhse_min, s_crhse_ivl, s_crhse_ivl1, s_crhse_pivlno, &
         s_crhse_bivlno, s_crhse_nxtmon, s_crhse_spafp, s_crhse_spaknd, s_crhse_spivl, &
         s_crhse_spopno, s_crhse_spout, s_crhse_spnund, s_crhse_dumgen(13), s_crhse_aux3fg, &
         s_crhse_volfp, s_crhse_avdfp, s_crhse_twidfp, s_crhse_hradfp, s_crhse_avvfp, s_crhse_taufp&
         , &
         s_crhse_rofp, s_crhse_twfp, s_crhse_sdiffp(3), s_crhse_rcsdfp(4), s_crhse_sandfg, &
         s_crhse_sdwct1(2, 3), s_crhse_sdwct2(2), s_crhse_sdecnt(3), s_crhse_dumrsd, s_crhse_rsedfp&
         (10), &
         s_crhse_ssedfp(4), s_crhse_tsedfp(3), s_crhse_bddpfp, s_crhse_depsfp(4), &
         s_crhse_rosdfp(4), s_crhse_osedfp(mxexit, 4)
   REAL, PUBLIC :: s_crhse_delt, s_crhse_delt60, s_crhse_delts, s_crhse_delth, s_crhse_db50, &
         s_crhse_len, s_crhse_stcor, s_crhse_slope, s_crhse_avdep, s_crhse_twid, s_crhse_hrad, &
         s_crhse_avvel, s_crhse_tau, s_crhse_ro, s_crhse_srovol, s_crhse_erovol, s_crhse_sovol(&
         MXEXIT), &
         s_crhse_eovol(MXEXIT), s_crhse_tw, s_crhse_sdif(4, 5), s_crhse_sdpm(6, 3), &
         s_crhse_bedwid, s_crhse_bedwrn, s_crhse_por, s_crhse_db50e, s_crhse_db50m, s_crhse_wsande, &
         s_crhse_rsed(10), s_crhse_ssed(4), s_crhse_tsed(3), s_crhse_beddep, s_crhse_sdcf1(4, 5), &
         s_crhse_sdcf2(4, 5), s_crhse_sdcf3(MXEXIT, 4, 5)
   REAL(KIND=REAL64), PUBLIC :: s_crhse_vol, s_crhse_vols, s_crhse_sdst(3, 5)
   INTEGER, PUBLIC :: s_crhse_dum1(2239), s_crhse_dum2(504), s_crhse_dum3(1003), s_crhse_dum4(13), &
         s_crhse_dum5(712), s_crhse_dum6, s_crhse_dum7(2), s_crhse_dum8(102), s_crhse_dum9(602), &
         s_crhse_dum10, s_crhse_dum11(2), s_crhse_dum12(8080), s_crhse_dum13(1375), s_crhse_dum14, &
         s_crhse_dum15(87), s_crhse_dumrch(38830)
   INTEGER, PUBLIC :: s_crhse_asvec(11), s_crhse_unit(7), s_crhse_timfg(6), s_crhse_datim(5)
   REAL, PUBLIC :: s_crhse_ised(4), s_crhse_sdgpm(3), s_crhse_depscr(4), s_crhse_rosed(4), &
         s_crhse_osed(mxexit, 4)
   REAL(KIND=REAL64), PUBLIC :: s_crhse_rssed(3)
   ! CRHSH.INC
   INTEGER, PUBLIC :: s_crhsh_mxsp, s_crhsh_mxpl
   PARAMETER(s_crhsh_mxsp=250)
   PARAMETER(s_crhsh_mxpl=10)
   INTEGER, PUBLIC :: s_crhsh_hydrfg, s_crhsh_adfg, s_crhsh_consfg, s_crhsh_htfg, s_crhsh_sedfg, &
         s_crhsh_gqfg, s_crhsh_oxfg, s_crhsh_nutfg, s_crhsh_plkfg, s_crhsh_phfg, s_crhsh_acidfg, &
         s_crhsh_dumz(2), s_crhsh_pflag(11), s_crhsh_bflag(11), s_crhsh_dumy(1), s_crhsh_pivl, &
         s_crhsh_bivl, s_crhsh_pyrend, s_crhsh_byrend, s_crhsh_rchpfg, s_crhsh_rchbfg, &
         s_crhsh_uunits, s_crhsh_iunits, s_crhsh_ounits, s_crhsh_punit(2), s_crhsh_bunit(2), &
         s_crhsh_messu, s_crhsh_msgfl, s_crhsh_rchno, s_crhsh_rchid(5), s_crhsh_nday(12), &
         s_crhsh_ndays, s_crhsh_lkfg, s_crhsh_nexits, s_crhsh_hrfg, s_crhsh_dayfg, s_crhsh_stfg, &
         s_crhsh_edayfg, s_crhsh_emonfg, s_crhsh_epyrfg, s_crhsh_ebyrfg, s_crhsh_yr, s_crhsh_mon, &
         s_crhsh_day, s_crhsh_hr, s_crhsh_min, s_crhsh_ivl, s_crhsh_ivl1, s_crhsh_pivlno, &
         s_crhsh_bivlno, s_crhsh_nxtmon, s_crhsh_spafp, s_crhsh_spaknd, s_crhsh_spivl, &
         s_crhsh_spopno, s_crhsh_spout, s_crhsh_spnund, s_crhsh_dumgen(13), s_crhsh_topfl, &
         s_crhsh_vegfl, s_crhsh_nssp, s_crhsh_tsa(s_crhsh_mxsp, 12), s_crhsh_disl(s_crhsh_mxsp, &
         s_crhsh_mxpl), s_crhsh_disr(s_crhsh_mxsp, s_crhsh_mxpl), s_crhsh_widl(s_crhsh_mxsp, &
         s_crhsh_mxpl), s_crhsh_widr(s_crhsh_mxsp, s_crhsh_mxpl), s_crhsh_habsl(s_crhsh_mxsp, &
         s_crhsh_mxpl), s_crhsh_habsr(s_crhsh_mxsp, s_crhsh_mxpl), s_crhsh_hdeml(s_crhsh_mxsp, &
         s_crhsh_mxpl), s_crhsh_hdemr(s_crhsh_mxsp, s_crhsh_mxpl), s_crhsh_nvpl(s_crhsh_mxsp), &
         s_crhsh_nvpr(s_crhsh_mxsp), s_crhsh_jday
   REAL, PUBLIC :: s_crhsh_delt, s_crhsh_delt60, s_crhsh_delts, s_crhsh_twid, s_crhsh_solrad, &
         s_crhsh_dsolar, s_crhsh_shdfac, s_crhsh_latdeg, s_crhsh_londeg, s_crhsh_lonstd, &
         s_crhsh_denl(s_crhsh_mxsp, s_crhsh_mxpl), s_crhsh_denr(s_crhsh_mxsp, s_crhsh_mxpl), &
         s_crhsh_latrad, s_crhsh_so(s_crhsh_mxsp), s_crhsh_tsal(s_crhsh_mxsp), s_crhsh_tsar(&
         s_crhsh_mxsp), &
         s_crhsh_skop(s_crhsh_mxsp), s_crhsh_vsal(s_crhsh_mxsp), s_crhsh_vsar(s_crhsh_mxsp), &
         s_crhsh_dlt1, &
         s_crhsh_dec, s_crhsh_hfdlt, s_crhsh_df
   INTEGER, PUBLIC :: s_crhsh_dum1(4482), s_crhsh_dum2(9909), s_crhsh_dum3(4), s_crhsh_dum4(277), &
         s_crhsh_dum5(7806), s_crhsh_dumrch(1395)
   INTEGER, PUBLIC :: s_crhsh_asvec(11), s_crhsh_unit(7), s_crhsh_timfg(6), s_crhsh_datim(5)
   ! CTSLX.INC
   INTEGER, PUBLIC :: s_ctslx_dum0(375)
   INTEGER, PUBLIC :: s_ctslx_dsdsno, s_ctslx_lblsz, s_ctslx_dsfrec, s_ctslx_dslrec, s_ctslx_vofrwd&
         , &
         s_ctslx_voyear, s_ctslx_lastyr, s_ctslx_dssec, s_ctslx_baseyr, s_ctslx_vokey, &
         s_ctslx_keys(100), s_ctslx_name(2), s_ctslx_units, s_ctslx_dscmpr, s_ctslx_yearor, &
         s_ctslx_obstim, s_ctslx_sta(2), s_ctslx_locatn(10), s_ctslx_gapcod, s_ctslx_dsdelt, &
         s_ctslx_nmems, s_ctslx_memnam(2, 20), s_ctslx_msub(20), s_ctslx_mkind(20), s_ctslx_fmt(20)&
         , &
         s_ctslx_duml(25), s_ctslx_dum1(289)
   REAL, PUBLIC :: s_ctslx_dslabl(256), s_ctslx_tbuff(545)
   INTEGER, PUBLIC :: s_ctslx_asvec(2)
   ! CWORK.INC
   INTEGER, PUBLIC :: s_cwork_asvec(maxosv), s_cwork_wrkspa(50, 200000)
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   ! CILAT.INC
   INTEGER, PUBLIC :: s_cilat_airtfg, s_cilat_snowfg, s_cilat_iwatfg, s_cilat_sldfg, s_cilat_iwgfg, &
         s_cilat_iqalfg, s_cilat_dumz(7), s_cilat_pflag(6), s_cilat_bflag(6), s_cilat_dumy(12), &
         s_cilat_pivl, s_cilat_bivl, s_cilat_pyrend, s_cilat_byrend, s_cilat_imppfg, s_cilat_impbfg&
         , &
         s_cilat_uunits, s_cilat_iunits, s_cilat_ounits, s_cilat_punit(2), s_cilat_bunit(2), &
         s_cilat_messu, s_cilat_msgfl, s_cilat_lsno, s_cilat_lsid(5), s_cilat_dumx(1), s_cilat_nday&
         (12), &
         s_cilat_ndays, s_cilat_dumw(2), s_cilat_hrfg, s_cilat_dayfg, s_cilat_stfg, &
         s_cilat_edayfg, s_cilat_emonfg, s_cilat_epyrfg, s_cilat_ebyrfg, s_cilat_yr, s_cilat_mon, &
         s_cilat_day, s_cilat_hr, s_cilat_min, s_cilat_ivl, s_cilat_ivl1, s_cilat_pivlno, &
         s_cilat_bivlno, s_cilat_nxtmon, s_cilat_spafp, s_cilat_spaknd, s_cilat_spivl, &
         s_cilat_spopno, s_cilat_spout, s_cilat_spnund, s_cilat_dumgen(13), s_cilat_gatfp, &
         s_cilat_precfp, s_cilat_airtfp
   REAL, PUBLIC :: s_cilat_delt, s_cilat_delt60, s_cilat_gatmp, s_cilat_preca, s_cilat_lapse(24), &
         s_cilat_eldat, s_cilat_airtmp, s_cilat_airts
   INTEGER, PUBLIC :: s_cilat_dumimp(17856)
   INTEGER, PUBLIC :: s_cilat_asvec(6), s_cilat_unit(7), s_cilat_timfg(6), s_cilat_datim(5)
   ! CILSN.INC
   INTEGER, PUBLIC :: s_cilsn_airtfg, s_cilsn_snowfg, s_cilsn_iwatfg, s_cilsn_sldfg, s_cilsn_iwgfg, &
         s_cilsn_iqalfg, s_cilsn_dumz(7), s_cilsn_pflag(6), s_cilsn_bflag(6), s_cilsn_dumy(12), &
         s_cilsn_pivl, s_cilsn_bivl, s_cilsn_pyrend, s_cilsn_byrend, s_cilsn_imppfg, s_cilsn_impbfg&
         , &
         s_cilsn_uunits, s_cilsn_iunits, s_cilsn_ounits, s_cilsn_punit(2), s_cilsn_bunit(2), &
         s_cilsn_messu, s_cilsn_msgfl, s_cilsn_lsno, s_cilsn_lsid(5), s_cilsn_dumx(1), s_cilsn_nday&
         (12), &
         s_cilsn_ndays, s_cilsn_dumw(2), s_cilsn_hrfg, s_cilsn_dayfg, s_cilsn_stfg, &
         s_cilsn_edayfg, s_cilsn_emonfg, s_cilsn_epyrfg, s_cilsn_ebyrfg, s_cilsn_yr, s_cilsn_mon, &
         s_cilsn_day, s_cilsn_hr, s_cilsn_min, s_cilsn_ivl, s_cilsn_ivl1, s_cilsn_pivlno, &
         s_cilsn_bivlno, s_cilsn_nxtmon, s_cilsn_spafp, s_cilsn_spaknd, s_cilsn_spivl, &
         s_cilsn_spopno, s_cilsn_spout, s_cilsn_spnund, s_cilsn_dumgen(13), s_cilsn_precfp, &
         s_cilsn_airtfp, s_cilsn_dtgfp, s_cilsn_winmfp, s_cilsn_solrfp, s_cilsn_ccfp, s_cilsn_icefg&
         , &
         s_cilsn_snopfg, s_cilsn_vkmfg, s_cilsn_dryfg, s_cilsn_iregfg, s_cilsn_snoffg, &
         s_cilsn_rainfg, s_cilsn_hr6fg, s_cilsn_snwcnt(1), s_cilsn_snecnt(2), s_cilsn_packfp, &
         s_cilsn_pffp, s_cilsn_pwfp, s_cilsn_pifp, s_cilsn_pdepfp, s_cilsn_covxfp, s_cilsn_nhtsfp, &
         s_cilsn_xlnmfp, s_cilsn_rdpffp, s_cilsn_skycfp, s_cilsn_snocfp, s_cilsn_dullfp, &
         s_cilsn_albfp, s_cilsn_paktfp, s_cilsn_dewtfp, s_cilsn_snotfp, s_cilsn_snffp, &
         s_cilsn_prnfp, s_cilsn_snefp, s_cilsn_wyfp, s_cilsn_meltfp, s_cilsn_rnffp
   REAL, PUBLIC :: s_cilsn_delt, s_cilsn_delt60, s_cilsn_airtmp, s_cilsn_snif(5), s_cilsn_dtmpg, &
         s_cilsn_winmov, s_cilsn_solrad, s_cilsn_svp(40), s_cilsn_lat, s_cilsn_melev, s_cilsn_shade&
         , &
         s_cilsn_snowcf, s_cilsn_covind, s_cilsn_kmelt, s_cilsn_tbase, s_cilsn_rdcsn, &
         s_cilsn_tsnow, s_cilsn_snoevp, s_cilsn_ccfact, s_cilsn_mwater, s_cilsn_mgmelt, &
         s_cilsn_kmeltm(12), s_cilsn_packf, s_cilsn_packw, s_cilsn_packi, s_cilsn_pdepth, &
         s_cilsn_covinx, s_cilsn_neghts, s_cilsn_xlnmlt, s_cilsn_rdenpf, s_cilsn_skyclr, &
         s_cilsn_snocov, s_cilsn_dull, s_cilsn_albedo, s_cilsn_paktmp, s_cilsn_dewtmp, &
         s_cilsn_snotmp, s_cilsn_snst4(5), s_cilsn_rdnsn, s_cilsn_mneghs, s_cilsn_packwc, &
         s_cilsn_neght, s_cilsn_gmeltr, s_cilsn_compct, s_cilsn_snowep, s_cilsn_mostht, s_cilsn_vap&
         , &
         s_cilsn_sncf1(5, 5), s_cilsn_sncf2(2, 5), s_cilsn_rainf
   INTEGER, PUBLIC :: s_cilsn_dum1(3), s_cilsn_dum2(25), s_cilsn_dum3, s_cilsn_dumimp(17681)
   INTEGER, PUBLIC :: s_cilsn_asvec(6), s_cilsn_unit(7), s_cilsn_timfg(6), s_cilsn_datim(5)
   REAL, PUBLIC :: s_cilsn_prec, s_cilsn_snpm1(7), s_cilsn_snpm2(6), s_cilsn_snst1(7), &
         s_cilsn_snst2(5), s_cilsn_snst3(3), s_cilsn_pack, s_cilsn_snowf, s_cilsn_prain, &
         s_cilsn_snowe, s_cilsn_wyield, s_cilsn_melt, s_cilsn_pakin, s_cilsn_pakdif
   ! CTSDD.INC
   INTEGER, PUBLIC :: s_ctsdd_dumx(16)
   INTEGER, PUBLIC :: s_ctsdd_asvec(1)
   ! CTSDE.INC
   INTEGER, PUBLIC :: s_ctsde_filesz, s_ctsde_tdfrec, s_ctsde_tdlrec, s_ctsde_freesp, s_ctsde_tdds, &
         s_ctsde_totds, s_ctsde_fds, s_ctsde_reclg, s_ctsde_tlblsz, s_ctsde_tdsize, s_ctsde_tsstyp, &
         s_ctsde_dummy, s_ctsde_dumx(4)
   INTEGER, PUBLIC :: s_ctsde_asvec(2)
   REAL, PUBLIC :: s_ctsde_tssdes(12)
   ! CTSDI.INC
   INTEGER, PUBLIC :: s_ctsdi_dumy(6)
   ! CTSDR.INC
   INTEGER, PUBLIC :: s_ctsdr_dsno, s_ctsdr_secure, s_ctsdr_frec, s_ctsdr_lrec, s_ctsdr_fpnt, &
         s_ctsdr_bpnt
   REAL, PUBLIC :: s_ctsdr_tdrec(6)
   INTEGER, PUBLIC :: s_ctsdr_tdreci(6)
   ! CTSLA.INC
   INTEGER, PUBLIC :: s_ctsla_dumz(256)
   ! CTSLB.INC
   INTEGER, PUBLIC :: s_ctslb_dsdsno, s_ctslb_lblsz, s_ctslb_dsfrec, s_ctslb_dslrec, s_ctslb_vofrwd&
         , &
         s_ctslb_voyear, s_ctslb_lastyr, s_ctslb_dssec, s_ctslb_baseyr, s_ctslb_vokey, &
         s_ctslb_keys(100), s_ctslb_name(2), s_ctslb_units, s_ctslb_dscmpr, s_ctslb_yearor, &
         s_ctslb_obstim, s_ctslb_sta(2), s_ctslb_locatn(10), s_ctslb_gapcod, s_ctslb_dsdelt, &
         s_ctslb_nmems, s_ctslb_memnam(2, 20), s_ctslb_msub(20), s_ctslb_mkind(20), s_ctslb_fmt(20)&
         , &
         s_ctslb_duml(25)
   REAL, PUBLIC :: s_ctslb_dslabl(256)
   ! CTSLR.INC
   INTEGER, PUBLIC :: s_ctslr_dsdsno, s_ctslr_lblsz, s_ctslr_dsfrec, s_ctslr_dslrec, s_ctslr_vofrwd&
         , &
         s_ctslr_voyear, s_ctslr_lastyr, s_ctslr_dssec, s_ctslr_baseyr, s_ctslr_vokey, &
         s_ctslr_keys(100), s_ctslr_name(2), s_ctslr_units, s_ctslr_dscmpr, s_ctslr_yearor, &
         s_ctslr_obstim, s_ctslr_sta(2), s_ctslr_locatn(10), s_ctslr_gapcod, s_ctslr_dsdelt, &
         s_ctslr_nmems, s_ctslr_memnam(2, 20), s_ctslr_msub(20), s_ctslr_mkind(20), s_ctslr_fmt(20)&
         , &
         s_ctslr_dumlab(289)
   REAL, PUBLIC :: s_ctslr_dslabl(256), s_ctslr_tbuff(545)
   ! TSS scratch view over the shared scratch storage.
   INTEGER, PUBLIC :: tss_amode, tss_ncomps, tss_volcod, tss_file, tss_deltat, tss_frec, tss_lrec, &
         tss_compr
   INTEGER, PUBLIC :: tss_totcom, tss_fmtcls, tss_begyr, tss_tendr, tss_lgap, tss_tgap, tss_ltrnfg, &
         tss_votsb
   INTEGER, PUBLIC :: tss_volfrm, tss_votfrm, tss_bcwbti, tss_bcwnov, tss_inpstr, tss_endf, &
         tss_year, tss_mo
   INTEGER, PUBLIC :: tss_day, tss_lpyrfg, tss_nrem, tss_tyrend, tss_frmtim, tss_tzero, tss_tlast, &
         tss_ucnt
   INTEGER, PUBLIC :: tss_zcnt, tss_vopadr(20), tss_offset(20), tss_stkind(20), tss_sttran(20), &
         tss_inmode(20)
   INTEGER, PUBLIC :: tss_inpdat(6), tss_svol(2), tss_snum, tss_sgrpn(2), tss_smemn(2), tss_smemsb(&
         2)
   INTEGER, PUBLIC :: tss_tvol(2), tss_tnum, tss_tgrpn(2), tss_tmemn(2), tss_tmemsb(2), tss_dummf, &
         tss_dumfil
   INTEGER, PUBLIC :: tss_seqfl, tss_txold, tss_txnew, tss_txvar, tss_ratio, tss_suitfg, tss_testfg&
         , tss_uflag
   INTEGER, PUBLIC :: tss_zflag, tss_dumext(13), tss_msgfl, tss_messu, tss_knt, tss_dumerr(36), &
         tss_tssfl
   INTEGER, PUBLIC :: tss_badr, tss_blen, tss_cwf, tss_forflg, tss_bmtflg, tss_extf, tss_reclt, &
         tss_trcno
   INTEGER, PUBLIC :: tss_vobuff, tss_endbuf
   REAL, PUBLIC :: tss_gapval, tss_a(20), tss_b(20), tss_pvar(20), tss_aratio, tss_xold(20), &
         tss_xnew(20)
   REAL, PUBLIC :: tss_xvar(20), tss_xzero(20), tss_xlast(20), tss_rratio, tss_undef, tss_tbuff(545)
   INTEGER, PUBLIC :: tss_bcw, tss_crdno, tss_crdseq(3), tss_instr(220), tss_oldoff, &
         & tss_asvec(2), tss_qlfg, tss_aggrfg, tss_ctypi(2)
   REAL, PUBLIC :: tss_crdval(545)
   EQUIVALENCE &
         & (ipad(1), hspf_scratch_storage(1)), (pad(1), hspf_scratch_storage(1)), (dppad(1), &
         hspf_scratch_storage(1))
   EQUIVALENCE &
         (s_cbmpr_bmpid, hspf_scratch_storage(1)), (s_cbmpr_bmptyp, hspf_scratch_storage(6)), &
         (s_cbmpr_ncons, hspf_scratch_storage(7)), (s_cbmpr_ngqual, hspf_scratch_storage(8)), &
         (s_cbmpr_ncats, hspf_scratch_storage(9)), (s_cbmpr_nacid, hspf_scratch_storage(10)), &
         (s_cbmpr_pflag, hspf_scratch_storage(11)), (s_cbmpr_bflag, hspf_scratch_storage(21)), &
         (s_cbmpr_pivl, hspf_scratch_storage(31)), (s_cbmpr_bivl, hspf_scratch_storage(32)), &
         (s_cbmpr_pyrend, hspf_scratch_storage(33)), (s_cbmpr_byrend, hspf_scratch_storage(34)), &
         (s_cbmpr_bmppfg, hspf_scratch_storage(35)), (s_cbmpr_bmpbfg, hspf_scratch_storage(36)), &
         (s_cbmpr_messu, hspf_scratch_storage(37)), (s_cbmpr_msgfl, hspf_scratch_storage(38)), &
         (s_cbmpr_bmpno, hspf_scratch_storage(39)), (s_cbmpr_duma, hspf_scratch_storage(40)), &
         (s_cbmpr_uunits, hspf_scratch_storage(42)), (s_cbmpr_iunits, hspf_scratch_storage(43)), &
         (s_cbmpr_ounits, hspf_scratch_storage(44)), (s_cbmpr_punit, hspf_scratch_storage(45)), &
         (s_cbmpr_bunit, hspf_scratch_storage(47)), (s_cbmpr_nday, hspf_scratch_storage(49)), &
         (s_cbmpr_delt, hspf_scratch_storage(61)), (s_cbmpr_ndays, hspf_scratch_storage(62)), &
         (s_cbmpr_hrfg, hspf_scratch_storage(63)), (s_cbmpr_dayfg, hspf_scratch_storage(64)), &
         (s_cbmpr_stfg, hspf_scratch_storage(65)), (s_cbmpr_edayfg, hspf_scratch_storage(66)), &
         (s_cbmpr_emonfg, hspf_scratch_storage(67)), (s_cbmpr_epyrfg, hspf_scratch_storage(68)), &
         (s_cbmpr_ebyrfg, hspf_scratch_storage(69)), (s_cbmpr_yr, hspf_scratch_storage(70)), &
         (s_cbmpr_mon, hspf_scratch_storage(71)), (s_cbmpr_day, hspf_scratch_storage(72)), &
         (s_cbmpr_hr, hspf_scratch_storage(73)), (s_cbmpr_min, hspf_scratch_storage(74)), &
         (s_cbmpr_ivl, hspf_scratch_storage(75)), (s_cbmpr_ivl1, hspf_scratch_storage(76)), &
         (s_cbmpr_pivlno, hspf_scratch_storage(77)), (s_cbmpr_bivlno, hspf_scratch_storage(78)), &
         (s_cbmpr_nxtmon, hspf_scratch_storage(79)), (s_cbmpr_spafp, hspf_scratch_storage(80)), &
         (s_cbmpr_spaknd, hspf_scratch_storage(81)), (s_cbmpr_spivl, hspf_scratch_storage(82)), &
         (s_cbmpr_spopno, hspf_scratch_storage(83)), (s_cbmpr_spout, hspf_scratch_storage(84)), &
         (s_cbmpr_spnund, hspf_scratch_storage(85)), (s_cbmpr_hyif, hspf_scratch_storage(86)), &
         (s_cbmpr_ivolfp, hspf_scratch_storage(91)), (s_cbmpr_rcvolx, hspf_scratch_storage(92)), &
         (s_cbmpr_hyifc, hspf_scratch_storage(93)), (s_cbmpr_civlfp, hspf_scratch_storage(593)), &
         (s_cbmpr_rccvfp, hspf_scratch_storage(693)), (s_cbmpr_volffg, hspf_scratch_storage(793)), &
         (s_cbmpr_volfrm, hspf_scratch_storage(794)), (s_cbmpr_volfrc, hspf_scratch_storage(806)), &
         (s_cbmpr_hyof, hspf_scratch_storage(807)), (s_cbmpr_rovfp, hspf_scratch_storage(812)), &
         (s_cbmpr_hyofc, hspf_scratch_storage(813)), (s_cbmpr_crovfp, hspf_scratch_storage(1313)), &
         (s_cbmpr_hyrf, hspf_scratch_storage(1413)), (s_cbmpr_rmvfp, hspf_scratch_storage(1418)), &
         (s_cbmpr_hyrfc, hspf_scratch_storage(1419)), (s_cbmpr_crmvfp, hspf_scratch_storage(1919)), &
         (s_cbmpr_cnif, hspf_scratch_storage(2019)), (s_cbmpr_icnfp, hspf_scratch_storage(2069)), &
         (s_cbmpr_rccnfp, hspf_scratch_storage(2079)), (s_cbmpr_conffg, hspf_scratch_storage(2089))&
         , &
         (s_cbmpr_confrm, hspf_scratch_storage(2099)), (s_cbmpr_conid, hspf_scratch_storage(2219)), &
         (s_cbmpr_cqtyid, hspf_scratch_storage(2269)), (s_cbmpr_confrc, hspf_scratch_storage(2289))&
         , &
         (s_cbmpr_cnof, hspf_scratch_storage(2299)), (s_cbmpr_rocnfp, hspf_scratch_storage(2349)), &
         (s_cbmpr_cnrf, hspf_scratch_storage(2359)), (s_cbmpr_rmcnfp, hspf_scratch_storage(2409)), &
         (s_cbmpr_htif, hspf_scratch_storage(2419)), (s_cbmpr_ihtfp, hspf_scratch_storage(2424)), &
         (s_cbmpr_rchtfp, hspf_scratch_storage(2425)), (s_cbmpr_htffg, hspf_scratch_storage(2426)), &
         (s_cbmpr_htfrm, hspf_scratch_storage(2427)), (s_cbmpr_htfrc, hspf_scratch_storage(2439)), &
         (s_cbmpr_htof, hspf_scratch_storage(2440)), (s_cbmpr_rohtfp, hspf_scratch_storage(2445)), &
         (s_cbmpr_htrf, hspf_scratch_storage(2446)), (s_cbmpr_rmhtfp, hspf_scratch_storage(2451)), &
         (s_cbmpr_sdif, hspf_scratch_storage(2452)), (s_cbmpr_isedfp, hspf_scratch_storage(2467)), &
         (s_cbmpr_rcsdfp, hspf_scratch_storage(2470)), (s_cbmpr_sedffg, hspf_scratch_storage(2473))&
         , &
         (s_cbmpr_sedfrm, hspf_scratch_storage(2476)), (s_cbmpr_sedfrc, hspf_scratch_storage(2512))&
         , &
         (s_cbmpr_sdof, hspf_scratch_storage(2515)), (s_cbmpr_rosdfp, hspf_scratch_storage(2530)), &
         (s_cbmpr_sdrf, hspf_scratch_storage(2533)), (s_cbmpr_rmsdfp, hspf_scratch_storage(2548)), &
         (s_cbmpr_gqdif, hspf_scratch_storage(2551)), (s_cbmpr_idqfp, hspf_scratch_storage(2566)), &
         (s_cbmpr_rcdqfp, hspf_scratch_storage(2569)), (s_cbmpr_gqsif, hspf_scratch_storage(2572)), &
         (s_cbmpr_isqfp, hspf_scratch_storage(2617)), (s_cbmpr_rcsqfp, hspf_scratch_storage(2626)), &
         (s_cbmpr_gqffg, hspf_scratch_storage(2635)), (s_cbmpr_gqdfrm, hspf_scratch_storage(2647)), &
         (s_cbmpr_gqsfrm, hspf_scratch_storage(2683)), (s_cbmpr_gqid, hspf_scratch_storage(2791)), &
         (s_cbmpr_gqtyid, hspf_scratch_storage(2806)), (s_cbmpr_gqdfrc, hspf_scratch_storage(2812))&
         , &
         (s_cbmpr_gqsfrc, hspf_scratch_storage(2815)), (s_cbmpr_gqdof, hspf_scratch_storage(2824)), &
         (s_cbmpr_rodqfp, hspf_scratch_storage(2839)), (s_cbmpr_gqsof, hspf_scratch_storage(2842)), &
         (s_cbmpr_rosqfp, hspf_scratch_storage(2887)), (s_cbmpr_gqdrf, hspf_scratch_storage(2896)), &
         (s_cbmpr_rmdqfp, hspf_scratch_storage(2911)), (s_cbmpr_gqsrf, hspf_scratch_storage(2914)), &
         (s_cbmpr_rmsqfp, hspf_scratch_storage(2959)), (s_cbmpr_oxif, hspf_scratch_storage(2968)), &
         (s_cbmpr_ioxfp, hspf_scratch_storage(2978)), (s_cbmpr_rcoxfp, hspf_scratch_storage(2980)), &
         (s_cbmpr_oxffg, hspf_scratch_storage(2982)), (s_cbmpr_oxfrm, hspf_scratch_storage(2984)), &
         (s_cbmpr_oxfrc, hspf_scratch_storage(3008)), (s_cbmpr_oxof, hspf_scratch_storage(3010)), &
         (s_cbmpr_rooxfp, hspf_scratch_storage(3020)), (s_cbmpr_oxrf, hspf_scratch_storage(3022)), &
         (s_cbmpr_rmoxfp, hspf_scratch_storage(3032)), (s_cbmpr_dnuif, hspf_scratch_storage(3034)), &
         (s_cbmpr_idnutx, hspf_scratch_storage(3054)), (s_cbmpr_rcdnux, hspf_scratch_storage(3058))&
         , &
         (s_cbmpr_snuif, hspf_scratch_storage(3062)), (s_cbmpr_isnutx, hspf_scratch_storage(3092)), &
         (s_cbmpr_rcsnux, hspf_scratch_storage(3098)), (s_cbmpr_nutffg, hspf_scratch_storage(3104))&
         , &
         (s_cbmpr_dnufrm, hspf_scratch_storage(3114)), (s_cbmpr_snufrm, hspf_scratch_storage(3162))&
         , &
         (s_cbmpr_dnufrc, hspf_scratch_storage(3234)), (s_cbmpr_snufrc, hspf_scratch_storage(3238))&
         , &
         (s_cbmpr_dnuof, hspf_scratch_storage(3244)), (s_cbmpr_rodnux, hspf_scratch_storage(3264)), &
         (s_cbmpr_snuof, hspf_scratch_storage(3268)), (s_cbmpr_rosnux, hspf_scratch_storage(3298)), &
         (s_cbmpr_dnurf, hspf_scratch_storage(3304)), (s_cbmpr_rmdnux, hspf_scratch_storage(3324)), &
         (s_cbmpr_snurf, hspf_scratch_storage(3328)), (s_cbmpr_rmsnux, hspf_scratch_storage(3358)), &
         (s_cbmpr_pkif, hspf_scratch_storage(3364)), (s_cbmpr_iplkfp, hspf_scratch_storage(3389)), &
         (s_cbmpr_rcpkfp, hspf_scratch_storage(3394)), (s_cbmpr_plkffg, hspf_scratch_storage(3399))&
         , &
         (s_cbmpr_plkfrm, hspf_scratch_storage(3404)), (s_cbmpr_plkfrc, hspf_scratch_storage(3464))&
         , &
         (s_cbmpr_pkof, hspf_scratch_storage(3469)), (s_cbmpr_roplkx, hspf_scratch_storage(3494)), &
         (s_cbmpr_pkrf, hspf_scratch_storage(3499)), (s_cbmpr_rmplkx, hspf_scratch_storage(3524)), &
         (s_cbmpr_phif, hspf_scratch_storage(3529)), (s_cbmpr_iphfp, hspf_scratch_storage(3539)), &
         (s_cbmpr_rcphfp, hspf_scratch_storage(3541)), (s_cbmpr_phffg, hspf_scratch_storage(3543)), &
         (s_cbmpr_phfrm, hspf_scratch_storage(3545)), (s_cbmpr_phfrc, hspf_scratch_storage(3569)), &
         (s_cbmpr_phof, hspf_scratch_storage(3571)), (s_cbmpr_rophfp, hspf_scratch_storage(3581)), &
         (s_cbmpr_phrf, hspf_scratch_storage(3583)), (s_cbmpr_rmphfp, hspf_scratch_storage(3593)), &
         (s_cbmpr_acif, hspf_scratch_storage(3595)), (s_cbmpr_iacidx, hspf_scratch_storage(3630)), &
         (s_cbmpr_rcacix, hspf_scratch_storage(3637)), (s_cbmpr_aciffg, hspf_scratch_storage(3644))&
         , &
         (s_cbmpr_acifrm, hspf_scratch_storage(3651)), (s_cbmpr_acifrc, hspf_scratch_storage(3735))&
         , &
         (s_cbmpr_acof, hspf_scratch_storage(3742)), (s_cbmpr_roacix, hspf_scratch_storage(3777)), &
         (s_cbmpr_acrf, hspf_scratch_storage(3784)), (s_cbmpr_rmacix, hspf_scratch_storage(3819)), &
         (s_cbmpr_dumbmp, hspf_scratch_storage(3826))
   EQUIVALENCE &
         (s_ccopy_copyno, hspf_scratch_storage(1)), (s_ccopy_npt, hspf_scratch_storage(2)), &
         (s_ccopy_nmn, hspf_scratch_storage(3)), (s_ccopy_messu, hspf_scratch_storage(4)), &
         (s_ccopy_delt, hspf_scratch_storage(5)), (s_ccopy_nday, hspf_scratch_storage(6)), &
         (s_ccopy_yr, hspf_scratch_storage(18)), (s_ccopy_mon, hspf_scratch_storage(19)), &
         (s_ccopy_day, hspf_scratch_storage(20)), (s_ccopy_hr, hspf_scratch_storage(21)), &
         (s_ccopy_min, hspf_scratch_storage(22)), (s_ccopy_ndays, hspf_scratch_storage(23)), &
         (s_ccopy_spafp, hspf_scratch_storage(24)), (s_ccopy_spaknd, hspf_scratch_storage(25)), &
         (s_ccopy_spivl, hspf_scratch_storage(26)), (s_ccopy_spopno, hspf_scratch_storage(27)), &
         (s_ccopy_spout, hspf_scratch_storage(28)), (s_ccopy_uunits, hspf_scratch_storage(29)), &
         (s_ccopy_iptfp, hspf_scratch_storage(30)), (s_ccopy_imnfp, hspf_scratch_storage(50)), &
         (s_ccopy_optfp, hspf_scratch_storage(70)), (s_ccopy_omnfp, hspf_scratch_storage(90)), &
         (s_ccopy_ptval, hspf_scratch_storage(110)), (s_ccopy_mnval, hspf_scratch_storage(130)), &
         (s_ccopy_spnund, hspf_scratch_storage(150)), (s_ccopy_dumcop, hspf_scratch_storage(151))
   EQUIVALENCE &
         (s_cdisp_title, hspf_scratch_storage(1)), (s_cdisp_tran, hspf_scratch_storage(8)), &
         (s_cdisp_pivl, hspf_scratch_storage(9)), (s_cdisp_digit1, hspf_scratch_storage(10)), &
         (s_cdisp_file1, hspf_scratch_storage(11)), (s_cdisp_pyrfg, hspf_scratch_storage(12)), &
         (s_cdisp_digit2, hspf_scratch_storage(13)), (s_cdisp_file2, hspf_scratch_storage(14)), &
         (s_cdisp_pyrend, hspf_scratch_storage(15)), (s_cdisp_duma, hspf_scratch_storage(16)), &
         (s_cdisp_uunits, hspf_scratch_storage(29)), (s_cdisp_pshfg, hspf_scratch_storage(30)), &
         (s_cdisp_pdelt, hspf_scratch_storage(31)), (s_cdisp_nivl, hspf_scratch_storage(32)), &
         (s_cdisp_dispno, hspf_scratch_storage(33)), (s_cdisp_nday, hspf_scratch_storage(34)), &
         (s_cdisp_trncod, hspf_scratch_storage(46)), (s_cdisp_msgfl, hspf_scratch_storage(47)), &
         (s_cdisp_messu, hspf_scratch_storage(48)), (s_cdisp_fmt1, hspf_scratch_storage(49)), &
         (s_cdisp_fmt2, hspf_scratch_storage(65)), (s_cdisp_fmt3, hspf_scratch_storage(95)), &
         (s_cdisp_fmt4, hspf_scratch_storage(125)), (s_cdisp_fmt5, hspf_scratch_storage(155)), &
         (s_cdisp_months, hspf_scratch_storage(185)), (s_cdisp_ivlday, hspf_scratch_storage(209)), &
         (s_cdisp_hrspan, hspf_scratch_storage(210)), (s_cdisp_daspan, hspf_scratch_storage(212)), &
         (s_cdisp_mnspan, hspf_scratch_storage(214)), (s_cdisp_blankr, hspf_scratch_storage(216)), &
         (s_cdisp_stval, hspf_scratch_storage(217)), (s_cdisp_delt, hspf_scratch_storage(218)), &
         (s_cdisp_a, hspf_scratch_storage(219)), (s_cdisp_b, hspf_scratch_storage(220)), &
         (s_cdisp_thrsh1, hspf_scratch_storage(221)), (s_cdisp_thrsh2, hspf_scratch_storage(222)), &
         (s_cdisp_data, hspf_scratch_storage(223)), (s_cdisp_dyval, hspf_scratch_storage(2083)), &
         (s_cdisp_yr, hspf_scratch_storage(2455)), (s_cdisp_mon, hspf_scratch_storage(2456)), &
         (s_cdisp_day, hspf_scratch_storage(2457)), (s_cdisp_hr, hspf_scratch_storage(2458)), &
         (s_cdisp_min, hspf_scratch_storage(2459)), (s_cdisp_ivl, hspf_scratch_storage(2460)), &
         (s_cdisp_ivl1, hspf_scratch_storage(2461)), (s_cdisp_ndays, hspf_scratch_storage(2462)), &
         (s_cdisp_pivlno, hspf_scratch_storage(2463)), (s_cdisp_nxtmon, hspf_scratch_storage(2464))&
         , &
         (s_cdisp_hrfg, hspf_scratch_storage(2465)), (s_cdisp_dayfg, hspf_scratch_storage(2466)), &
         (s_cdisp_edayfg, hspf_scratch_storage(2467)), (s_cdisp_emonfg, hspf_scratch_storage(2468))&
         , &
         (s_cdisp_epyrfg, hspf_scratch_storage(2469)), (s_cdisp_ifp, hspf_scratch_storage(2470)), &
         (s_cdisp_dumdis, hspf_scratch_storage(2471))
   EQUIVALENCE &
         (s_cdura_title, hspf_scratch_storage(1)), (s_cdura_ndur, hspf_scratch_storage(11)), &
         (s_cdura_nlev, hspf_scratch_storage(12)), (s_cdura_prfg, hspf_scratch_storage(13)), &
         (s_cdura_punit, hspf_scratch_storage(14)), (s_cdura_lcnum, hspf_scratch_storage(15)), &
         (s_cdura_lcout, hspf_scratch_storage(16)), (s_cdura_m, hspf_scratch_storage(17)), &
         (s_cdura_messu, hspf_scratch_storage(18)), (s_cdura_duma, hspf_scratch_storage(19)), &
         (s_cdura_uunits, hspf_scratch_storage(29)), (s_cdura_msgfl, hspf_scratch_storage(30)), &
         (s_cdura_pivl, hspf_scratch_storage(31)), (s_cdura_pyrend, hspf_scratch_storage(32)), &
         (s_cdura_durat, hspf_scratch_storage(33)), (s_cdura_level, hspf_scratch_storage(43)), &
         (s_cdura_durano, hspf_scratch_storage(65)), (s_cdura_delt, hspf_scratch_storage(66)), &
         (s_cdura_nday, hspf_scratch_storage(67)), (s_cdura_datims, hspf_scratch_storage(79)), &
         (s_cdura_datime, hspf_scratch_storage(84)), (s_cdura_yr, hspf_scratch_storage(89)), &
         (s_cdura_mon, hspf_scratch_storage(90)), (s_cdura_day, hspf_scratch_storage(91)), &
         (s_cdura_hr, hspf_scratch_storage(92)), (s_cdura_min, hspf_scratch_storage(93)), &
         (s_cdura_sesons, hspf_scratch_storage(94)), (s_cdura_sesone, hspf_scratch_storage(99)), &
         (s_cdura_ivl, hspf_scratch_storage(104)), (s_cdura_ivl1, hspf_scratch_storage(105)), &
         (s_cdura_ndays, hspf_scratch_storage(106)), (s_cdura_pivlno, hspf_scratch_storage(107)), &
         (s_cdura_sesfg, hspf_scratch_storage(108)), (s_cdura_dsfp, hspf_scratch_storage(109)), &
         (s_cdura_num, hspf_scratch_storage(110)), (s_cdura_sum, hspf_scratch_storage(111)), &
         (s_cdura_sumsq, hspf_scratch_storage(112)), (s_cdura_mean, hspf_scratch_storage(113)), &
         (s_cdura_max, hspf_scratch_storage(114)), (s_cdura_minim, hspf_scratch_storage(115)), &
         (s_cdura_laspos, hspf_scratch_storage(116)), (s_cdura_lasneg, hspf_scratch_storage(117)), &
         (s_cdura_curpos, hspf_scratch_storage(118)), (s_cdura_curneg, hspf_scratch_storage(119)), &
         (s_cdura_lgtpos, hspf_scratch_storage(120)), (s_cdura_lgtneg, hspf_scratch_storage(142)), &
         (s_cdura_lgtnw, hspf_scratch_storage(164)), (s_cdura_frqpos, hspf_scratch_storage(165)), &
         (s_cdura_frqneg, hspf_scratch_storage(385)), (s_cdura_frqnw, hspf_scratch_storage(605)), &
         (s_cdura_spos, hspf_scratch_storage(615)), (s_cdura_sneg, hspf_scratch_storage(835)), &
         (s_cdura_snw, hspf_scratch_storage(1055)), (s_cdura_sqpos, hspf_scratch_storage(1065)), &
         (s_cdura_sqneg, hspf_scratch_storage(1285)), (s_cdura_sqnw, hspf_scratch_storage(1505)), &
         (s_cdura_mpos, hspf_scratch_storage(1515)), (s_cdura_mneg, hspf_scratch_storage(1735)), &
         (s_cdura_mnw, hspf_scratch_storage(1955)), (s_cdura_ptpos, hspf_scratch_storage(1965)), &
         (s_cdura_ptneg, hspf_scratch_storage(2185)), (s_cdura_ptnw, hspf_scratch_storage(2405)), &
         (s_cdura_pt1pos, hspf_scratch_storage(2415)), (s_cdura_pt1neg, hspf_scratch_storage(2635))&
         , &
         (s_cdura_pt1nw, hspf_scratch_storage(2855)), (s_cdura_lctsct, hspf_scratch_storage(2865)), &
         (s_cdura_lctsto, hspf_scratch_storage(2915)), (s_cdura_lctiml, hspf_scratch_storage(2920))&
         , &
         (s_cdura_lclev, hspf_scratch_storage(2970)), (s_cdura_lcconc, hspf_scratch_storage(3020)), &
         (s_cdura_dumdur, hspf_scratch_storage(3070))
   EQUIVALENCE &
         (s_cgene_messu, hspf_scratch_storage(1)), (s_cgene_msgfl, hspf_scratch_storage(2)), &
         (s_cgene_genrno, hspf_scratch_storage(3)), (s_cgene_delt, hspf_scratch_storage(4)), &
         (s_cgene_nday, hspf_scratch_storage(5)), (s_cgene_yr, hspf_scratch_storage(17)), &
         (s_cgene_mon, hspf_scratch_storage(18)), (s_cgene_day, hspf_scratch_storage(19)), &
         (s_cgene_hr, hspf_scratch_storage(20)), (s_cgene_min, hspf_scratch_storage(21)), &
         (s_cgene_ndays, hspf_scratch_storage(22)), (s_cgene_spafp, hspf_scratch_storage(23)), &
         (s_cgene_spaknd, hspf_scratch_storage(24)), (s_cgene_spivl, hspf_scratch_storage(25)), &
         (s_cgene_spopno, hspf_scratch_storage(26)), (s_cgene_spout, hspf_scratch_storage(27)), &
         (s_cgene_spnund, hspf_scratch_storage(28)), (s_cgene_uunits, hspf_scratch_storage(29)), &
         (s_cgene_opcode, hspf_scratch_storage(30)), (s_cgene_nterms, hspf_scratch_storage(31)), &
         (s_cgene_k, hspf_scratch_storage(32)), (s_cgene_sum, hspf_scratch_storage(39)), &
         (s_cgene_ivl, hspf_scratch_storage(59)), (s_cgene_ivl1, hspf_scratch_storage(60)), &
         (s_cgene_nts, hspf_scratch_storage(61)), (s_cgene_dsfp1, hspf_scratch_storage(62)), &
         (s_cgene_dsfp2, hspf_scratch_storage(82)), (s_cgene_dsfp3, hspf_scratch_storage(102)), &
         (s_cgene_dumgen, hspf_scratch_storage(122))
   EQUIVALENCE &
         (s_cilge_airtfg, hspf_scratch_storage(1)), (s_cilge_snowfg, hspf_scratch_storage(2)), &
         (s_cilge_iwatfg, hspf_scratch_storage(3)), (s_cilge_sldfg, hspf_scratch_storage(4)), &
         (s_cilge_iwgfg, hspf_scratch_storage(5)), (s_cilge_iqalfg, hspf_scratch_storage(6)), &
         (s_cilge_dumz, hspf_scratch_storage(7)), (s_cilge_pflag, hspf_scratch_storage(14)), &
         (s_cilge_bflag, hspf_scratch_storage(20)), (s_cilge_dumy, hspf_scratch_storage(26)), &
         (s_cilge_pivl, hspf_scratch_storage(38)), (s_cilge_bivl, hspf_scratch_storage(39)), &
         (s_cilge_pyrend, hspf_scratch_storage(40)), (s_cilge_byrend, hspf_scratch_storage(41)), &
         (s_cilge_imppfg, hspf_scratch_storage(42)), (s_cilge_impbfg, hspf_scratch_storage(43)), &
         (s_cilge_uunits, hspf_scratch_storage(44)), (s_cilge_iunits, hspf_scratch_storage(45)), &
         (s_cilge_ounits, hspf_scratch_storage(46)), (s_cilge_punit, hspf_scratch_storage(47)), &
         (s_cilge_bunit, hspf_scratch_storage(49)), (s_cilge_messu, hspf_scratch_storage(51)), &
         (s_cilge_msgfl, hspf_scratch_storage(52)), (s_cilge_lsno, hspf_scratch_storage(53)), &
         (s_cilge_lsid, hspf_scratch_storage(54)), (s_cilge_delt, hspf_scratch_storage(59)), &
         (s_cilge_delt60, hspf_scratch_storage(60)), (s_cilge_dumx, hspf_scratch_storage(61)), &
         (s_cilge_nday, hspf_scratch_storage(62)), (s_cilge_ndays, hspf_scratch_storage(74)), &
         (s_cilge_dumw, hspf_scratch_storage(75)), (s_cilge_hrfg, hspf_scratch_storage(77)), &
         (s_cilge_dayfg, hspf_scratch_storage(78)), (s_cilge_stfg, hspf_scratch_storage(79)), &
         (s_cilge_edayfg, hspf_scratch_storage(80)), (s_cilge_emonfg, hspf_scratch_storage(81)), &
         (s_cilge_epyrfg, hspf_scratch_storage(82)), (s_cilge_ebyrfg, hspf_scratch_storage(83)), &
         (s_cilge_yr, hspf_scratch_storage(84)), (s_cilge_mon, hspf_scratch_storage(85)), &
         (s_cilge_day, hspf_scratch_storage(86)), (s_cilge_hr, hspf_scratch_storage(87)), &
         (s_cilge_min, hspf_scratch_storage(88)), (s_cilge_ivl, hspf_scratch_storage(89)), &
         (s_cilge_ivl1, hspf_scratch_storage(90)), (s_cilge_pivlno, hspf_scratch_storage(91)), &
         (s_cilge_bivlno, hspf_scratch_storage(92)), (s_cilge_nxtmon, hspf_scratch_storage(93)), &
         (s_cilge_spafp, hspf_scratch_storage(94)), (s_cilge_spaknd, hspf_scratch_storage(95)), &
         (s_cilge_spivl, hspf_scratch_storage(96)), (s_cilge_spopno, hspf_scratch_storage(97)), &
         (s_cilge_spout, hspf_scratch_storage(98)), (s_cilge_spnund, hspf_scratch_storage(99)), &
         (s_cilge_dumgen, hspf_scratch_storage(100)), (s_cilge_dumimp, hspf_scratch_storage(113))
   EQUIVALENCE &
         (s_cilig_airtfg, hspf_scratch_storage(1)), (s_cilig_snowfg, hspf_scratch_storage(2)), &
         (s_cilig_iwatfg, hspf_scratch_storage(3)), (s_cilig_sldfg, hspf_scratch_storage(4)), &
         (s_cilig_iwgfg, hspf_scratch_storage(5)), (s_cilig_iqalfg, hspf_scratch_storage(6)), &
         (s_cilig_dumz, hspf_scratch_storage(7)), (s_cilig_pflag, hspf_scratch_storage(14)), &
         (s_cilig_bflag, hspf_scratch_storage(20)), (s_cilig_dumy, hspf_scratch_storage(26)), &
         (s_cilig_pivl, hspf_scratch_storage(38)), (s_cilig_bivl, hspf_scratch_storage(39)), &
         (s_cilig_pyrend, hspf_scratch_storage(40)), (s_cilig_byrend, hspf_scratch_storage(41)), &
         (s_cilig_imppfg, hspf_scratch_storage(42)), (s_cilig_impbfg, hspf_scratch_storage(43)), &
         (s_cilig_uunits, hspf_scratch_storage(44)), (s_cilig_iunits, hspf_scratch_storage(45)), &
         (s_cilig_ounits, hspf_scratch_storage(46)), (s_cilig_punit, hspf_scratch_storage(47)), &
         (s_cilig_bunit, hspf_scratch_storage(49)), (s_cilig_messu, hspf_scratch_storage(51)), &
         (s_cilig_msgfl, hspf_scratch_storage(52)), (s_cilig_lsno, hspf_scratch_storage(53)), &
         (s_cilig_lsid, hspf_scratch_storage(54)), (s_cilig_delt, hspf_scratch_storage(59)), &
         (s_cilig_delt60, hspf_scratch_storage(60)), (s_cilig_dumx, hspf_scratch_storage(61)), &
         (s_cilig_nday, hspf_scratch_storage(62)), (s_cilig_ndays, hspf_scratch_storage(74)), &
         (s_cilig_dumw, hspf_scratch_storage(75)), (s_cilig_hrfg, hspf_scratch_storage(77)), &
         (s_cilig_dayfg, hspf_scratch_storage(78)), (s_cilig_stfg, hspf_scratch_storage(79)), &
         (s_cilig_edayfg, hspf_scratch_storage(80)), (s_cilig_emonfg, hspf_scratch_storage(81)), &
         (s_cilig_epyrfg, hspf_scratch_storage(82)), (s_cilig_ebyrfg, hspf_scratch_storage(83)), &
         (s_cilig_yr, hspf_scratch_storage(84)), (s_cilig_mon, hspf_scratch_storage(85)), &
         (s_cilig_day, hspf_scratch_storage(86)), (s_cilig_hr, hspf_scratch_storage(87)), &
         (s_cilig_min, hspf_scratch_storage(88)), (s_cilig_ivl, hspf_scratch_storage(89)), &
         (s_cilig_ivl1, hspf_scratch_storage(90)), (s_cilig_pivlno, hspf_scratch_storage(91)), &
         (s_cilig_bivlno, hspf_scratch_storage(92)), (s_cilig_nxtmon, hspf_scratch_storage(93)), &
         (s_cilig_spafp, hspf_scratch_storage(94)), (s_cilig_spaknd, hspf_scratch_storage(95)), &
         (s_cilig_spivl, hspf_scratch_storage(96)), (s_cilig_spopno, hspf_scratch_storage(97)), &
         (s_cilig_spout, hspf_scratch_storage(98)), (s_cilig_spnund, hspf_scratch_storage(99)), &
         (s_cilig_dumgen, hspf_scratch_storage(100)), (s_cilig_dum1, hspf_scratch_storage(113)), &
         (s_cilig_airtmp, hspf_scratch_storage(142)), (s_cilig_dum2, hspf_scratch_storage(143)), &
         (s_cilig_airtfp, hspf_scratch_storage(144)), (s_cilig_dum3, hspf_scratch_storage(145)), &
         (s_cilig_sncf1, hspf_scratch_storage(278)), (s_cilig_dum4, hspf_scratch_storage(303)), &
         (s_cilig_wyfp, hspf_scratch_storage(317)), (s_cilig_dum5, hspf_scratch_storage(318)), &
         (s_cilig_iwif, hspf_scratch_storage(320)), (s_cilig_dum6, hspf_scratch_storage(325)), &
         (s_cilig_slifp, hspf_scratch_storage(326)), (s_cilig_dum7, hspf_scratch_storage(327)), &
         (s_cilig_csnofg, hspf_scratch_storage(328)), (s_cilig_dum8, hspf_scratch_storage(329)), &
         (s_cilig_iwcf1, hspf_scratch_storage(380)), (s_cilig_dum9, hspf_scratch_storage(400)), &
         (s_cilig_sofp, hspf_scratch_storage(413)), (s_cilig_dum10, hspf_scratch_storage(414)), &
         (s_cilig_slitmp, hspf_scratch_storage(463)), (s_cilig_slidox, hspf_scratch_storage(464)), &
         (s_cilig_slico2, hspf_scratch_storage(465)), (s_cilig_slitfp, hspf_scratch_storage(466)), &
         (s_cilig_sldofp, hspf_scratch_storage(467)), (s_cilig_slcofp, hspf_scratch_storage(468)), &
         (s_cilig_wtfvfg, hspf_scratch_storage(469)), (s_cilig_elevgc, hspf_scratch_storage(470)), &
         (s_cilig_awtfm, hspf_scratch_storage(471)), (s_cilig_bwtfm, hspf_scratch_storage(483)), &
         (s_cilig_lifac, hspf_scratch_storage(495)), (s_cilig_airtc, hspf_scratch_storage(497)), &
         (s_cilig_sotmp, hspf_scratch_storage(498)), (s_cilig_sodox, hspf_scratch_storage(499)), &
         (s_cilig_soco2, hspf_scratch_storage(500)), (s_cilig_sotfp, hspf_scratch_storage(501)), &
         (s_cilig_sodofp, hspf_scratch_storage(502)), (s_cilig_socdfp, hspf_scratch_storage(503)), &
         (s_cilig_awtf, hspf_scratch_storage(504)), (s_cilig_bwtf, hspf_scratch_storage(505)), &
         (s_cilig_igcf1, hspf_scratch_storage(506)), (s_cilig_sohtfp, hspf_scratch_storage(521)), &
         (s_cilig_sodomx, hspf_scratch_storage(522)), (s_cilig_socdmx, hspf_scratch_storage(523)), &
         (s_cilig_dumimp, hspf_scratch_storage(524))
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
   EQUIVALENCE &
         (s_ciliw_airtfg, hspf_scratch_storage(1)), (s_ciliw_snowfg, hspf_scratch_storage(2)), &
         (s_ciliw_iwatfg, hspf_scratch_storage(3)), (s_ciliw_sldfg, hspf_scratch_storage(4)), &
         (s_ciliw_iwgfg, hspf_scratch_storage(5)), (s_ciliw_iqalfg, hspf_scratch_storage(6)), &
         (s_ciliw_dumz, hspf_scratch_storage(7)), (s_ciliw_pflag, hspf_scratch_storage(14)), &
         (s_ciliw_bflag, hspf_scratch_storage(20)), (s_ciliw_dumy, hspf_scratch_storage(26)), &
         (s_ciliw_pivl, hspf_scratch_storage(38)), (s_ciliw_bivl, hspf_scratch_storage(39)), &
         (s_ciliw_pyrend, hspf_scratch_storage(40)), (s_ciliw_byrend, hspf_scratch_storage(41)), &
         (s_ciliw_imppfg, hspf_scratch_storage(42)), (s_ciliw_impbfg, hspf_scratch_storage(43)), &
         (s_ciliw_uunits, hspf_scratch_storage(44)), (s_ciliw_iunits, hspf_scratch_storage(45)), &
         (s_ciliw_ounits, hspf_scratch_storage(46)), (s_ciliw_punit, hspf_scratch_storage(47)), &
         (s_ciliw_bunit, hspf_scratch_storage(49)), (s_ciliw_messu, hspf_scratch_storage(51)), &
         (s_ciliw_msgfl, hspf_scratch_storage(52)), (s_ciliw_lsno, hspf_scratch_storage(53)), &
         (s_ciliw_lsid, hspf_scratch_storage(54)), (s_ciliw_delt, hspf_scratch_storage(59)), &
         (s_ciliw_delt60, hspf_scratch_storage(60)), (s_ciliw_dumx, hspf_scratch_storage(61)), &
         (s_ciliw_nday, hspf_scratch_storage(62)), (s_ciliw_ndays, hspf_scratch_storage(74)), &
         (s_ciliw_dumw, hspf_scratch_storage(75)), (s_ciliw_hrfg, hspf_scratch_storage(77)), &
         (s_ciliw_dayfg, hspf_scratch_storage(78)), (s_ciliw_stfg, hspf_scratch_storage(79)), &
         (s_ciliw_edayfg, hspf_scratch_storage(80)), (s_ciliw_emonfg, hspf_scratch_storage(81)), &
         (s_ciliw_epyrfg, hspf_scratch_storage(82)), (s_ciliw_ebyrfg, hspf_scratch_storage(83)), &
         (s_ciliw_yr, hspf_scratch_storage(84)), (s_ciliw_mon, hspf_scratch_storage(85)), &
         (s_ciliw_day, hspf_scratch_storage(86)), (s_ciliw_hr, hspf_scratch_storage(87)), &
         (s_ciliw_min, hspf_scratch_storage(88)), (s_ciliw_ivl, hspf_scratch_storage(89)), &
         (s_ciliw_ivl1, hspf_scratch_storage(90)), (s_ciliw_pivlno, hspf_scratch_storage(91)), &
         (s_ciliw_bivlno, hspf_scratch_storage(92)), (s_ciliw_nxtmon, hspf_scratch_storage(93)), &
         (s_ciliw_spafp, hspf_scratch_storage(94)), (s_ciliw_spaknd, hspf_scratch_storage(95)), &
         (s_ciliw_spivl, hspf_scratch_storage(96)), (s_ciliw_spopno, hspf_scratch_storage(97)), &
         (s_ciliw_spout, hspf_scratch_storage(98)), (s_ciliw_spnund, hspf_scratch_storage(99)), &
         (s_ciliw_dumgen, hspf_scratch_storage(100)), (s_ciliw_dum1, hspf_scratch_storage(113)), &
         (s_ciliw_precfp, hspf_scratch_storage(116)), (s_ciliw_dum2, hspf_scratch_storage(117)), &
         (s_ciliw_airtmp, hspf_scratch_storage(142)), (s_ciliw_dum3, hspf_scratch_storage(143)), &
         (s_ciliw_airtfp, hspf_scratch_storage(144)), (s_ciliw_snif, hspf_scratch_storage(145)), &
         (s_ciliw_dum4, hspf_scratch_storage(150)), (s_ciliw_icefg, hspf_scratch_storage(157)), &
         (s_ciliw_dum5, hspf_scratch_storage(158)), (s_ciliw_packi, hspf_scratch_storage(235)), &
         (s_ciliw_dum6, hspf_scratch_storage(236)), (s_ciliw_snocov, hspf_scratch_storage(242)), &
         (s_ciliw_dum7, hspf_scratch_storage(243)), (s_ciliw_pifp, hspf_scratch_storage(265)), &
         (s_ciliw_dum8, hspf_scratch_storage(266)), (s_ciliw_snocfp, hspf_scratch_storage(272)), &
         (s_ciliw_dum9, hspf_scratch_storage(273)), (s_ciliw_sncf1, hspf_scratch_storage(278)), &
         (s_ciliw_dum10, hspf_scratch_storage(303)), (s_ciliw_rainf, hspf_scratch_storage(313)), &
         (s_ciliw_dum11, hspf_scratch_storage(314)), (s_ciliw_wyfp, hspf_scratch_storage(317)), &
         (s_ciliw_dum12, hspf_scratch_storage(318)), (s_ciliw_rnffp, hspf_scratch_storage(319)), &
         (s_ciliw_iwif, hspf_scratch_storage(320)), (s_ciliw_petinp, hspf_scratch_storage(325)), &
         (s_ciliw_slifp, hspf_scratch_storage(326)), (s_ciliw_petifp, hspf_scratch_storage(327)), &
         (s_ciliw_csnofg, hspf_scratch_storage(328)), (s_ciliw_rtopfg, hspf_scratch_storage(329)), &
         (s_ciliw_vrsfg, hspf_scratch_storage(330)), (s_ciliw_vnnfg, hspf_scratch_storage(331)), &
         (s_ciliw_rtlifg, hspf_scratch_storage(332)), (s_ciliw_lsur, hspf_scratch_storage(333)), &
         (s_ciliw_slsur, hspf_scratch_storage(334)), (s_ciliw_petmax, hspf_scratch_storage(335)), &
         (s_ciliw_petmin, hspf_scratch_storage(336)), (s_ciliw_retscm, hspf_scratch_storage(337)), &
         (s_ciliw_nsurm, hspf_scratch_storage(349)), (s_ciliw_smsfg, hspf_scratch_storage(361)), &
         (s_ciliw_fsmsfg, hspf_scratch_storage(362)), (s_ciliw_iwwcnt, hspf_scratch_storage(363)), &
         (s_ciliw_rets, hspf_scratch_storage(364)), (s_ciliw_surs, hspf_scratch_storage(365)), &
         (s_ciliw_iwst2, hspf_scratch_storage(366)), (s_ciliw_iwst3, hspf_scratch_storage(367)), &
         (s_ciliw_retsc, hspf_scratch_storage(372)), (s_ciliw_nsur, hspf_scratch_storage(373)), &
         (s_ciliw_src, hspf_scratch_storage(374)), (s_ciliw_dec, hspf_scratch_storage(375)), &
         (s_ciliw_impsfp, hspf_scratch_storage(376)), (s_ciliw_retsfp, hspf_scratch_storage(377)), &
         (s_ciliw_ssfp, hspf_scratch_storage(378)), (s_ciliw_petafp, hspf_scratch_storage(379)), &
         (s_ciliw_iwcf1, hspf_scratch_storage(380)), (s_ciliw_iwcf2, hspf_scratch_storage(400)), &
         (s_ciliw_reto, hspf_scratch_storage(410)), (s_ciliw_suri, hspf_scratch_storage(411)), &
         (s_ciliw_supyfp, hspf_scratch_storage(412)), (s_ciliw_sofp, hspf_scratch_storage(413)), &
         (s_ciliw_petfp, hspf_scratch_storage(414)), (s_ciliw_ievfp, hspf_scratch_storage(415)), &
         (s_ciliw_surifp, hspf_scratch_storage(416)), (s_ciliw_dumimp, hspf_scratch_storage(417))
   EQUIVALENCE &
         (s_cilsl_airtfg, hspf_scratch_storage(1)), (s_cilsl_snowfg, hspf_scratch_storage(2)), &
         (s_cilsl_iwatfg, hspf_scratch_storage(3)), (s_cilsl_sldfg, hspf_scratch_storage(4)), &
         (s_cilsl_iwgfg, hspf_scratch_storage(5)), (s_cilsl_iqalfg, hspf_scratch_storage(6)), &
         (s_cilsl_dumz, hspf_scratch_storage(7)), (s_cilsl_pflag, hspf_scratch_storage(14)), &
         (s_cilsl_bflag, hspf_scratch_storage(20)), (s_cilsl_dumy, hspf_scratch_storage(26)), &
         (s_cilsl_pivl, hspf_scratch_storage(38)), (s_cilsl_bivl, hspf_scratch_storage(39)), &
         (s_cilsl_pyrend, hspf_scratch_storage(40)), (s_cilsl_byrend, hspf_scratch_storage(41)), &
         (s_cilsl_imppfg, hspf_scratch_storage(42)), (s_cilsl_impbfg, hspf_scratch_storage(43)), &
         (s_cilsl_uunits, hspf_scratch_storage(44)), (s_cilsl_iunits, hspf_scratch_storage(45)), &
         (s_cilsl_ounits, hspf_scratch_storage(46)), (s_cilsl_punit, hspf_scratch_storage(47)), &
         (s_cilsl_bunit, hspf_scratch_storage(49)), (s_cilsl_messu, hspf_scratch_storage(51)), &
         (s_cilsl_msgfl, hspf_scratch_storage(52)), (s_cilsl_lsno, hspf_scratch_storage(53)), &
         (s_cilsl_lsid, hspf_scratch_storage(54)), (s_cilsl_delt, hspf_scratch_storage(59)), &
         (s_cilsl_delt60, hspf_scratch_storage(60)), (s_cilsl_dumx, hspf_scratch_storage(61)), &
         (s_cilsl_nday, hspf_scratch_storage(62)), (s_cilsl_ndays, hspf_scratch_storage(74)), &
         (s_cilsl_dumw, hspf_scratch_storage(75)), (s_cilsl_hrfg, hspf_scratch_storage(77)), &
         (s_cilsl_dayfg, hspf_scratch_storage(78)), (s_cilsl_stfg, hspf_scratch_storage(79)), &
         (s_cilsl_edayfg, hspf_scratch_storage(80)), (s_cilsl_emonfg, hspf_scratch_storage(81)), &
         (s_cilsl_epyrfg, hspf_scratch_storage(82)), (s_cilsl_ebyrfg, hspf_scratch_storage(83)), &
         (s_cilsl_yr, hspf_scratch_storage(84)), (s_cilsl_mon, hspf_scratch_storage(85)), &
         (s_cilsl_day, hspf_scratch_storage(86)), (s_cilsl_hr, hspf_scratch_storage(87)), &
         (s_cilsl_min, hspf_scratch_storage(88)), (s_cilsl_ivl, hspf_scratch_storage(89)), &
         (s_cilsl_ivl1, hspf_scratch_storage(90)), (s_cilsl_pivlno, hspf_scratch_storage(91)), &
         (s_cilsl_bivlno, hspf_scratch_storage(92)), (s_cilsl_nxtmon, hspf_scratch_storage(93)), &
         (s_cilsl_spafp, hspf_scratch_storage(94)), (s_cilsl_spaknd, hspf_scratch_storage(95)), &
         (s_cilsl_spivl, hspf_scratch_storage(96)), (s_cilsl_spopno, hspf_scratch_storage(97)), &
         (s_cilsl_spout, hspf_scratch_storage(98)), (s_cilsl_spnund, hspf_scratch_storage(99)), &
         (s_cilsl_dumgen, hspf_scratch_storage(100)), (s_cilsl_dum1, hspf_scratch_storage(113)), &
         (s_cilsl_precfp, hspf_scratch_storage(116)), (s_cilsl_dum2, hspf_scratch_storage(117)), &
         (s_cilsl_snif, hspf_scratch_storage(145)), (s_cilsl_dum3, hspf_scratch_storage(150)), &
         (s_cilsl_snocov, hspf_scratch_storage(242)), (s_cilsl_dum4, hspf_scratch_storage(243)), &
         (s_cilsl_snocfp, hspf_scratch_storage(272)), (s_cilsl_dum5, hspf_scratch_storage(273)), &
         (s_cilsl_rainf, hspf_scratch_storage(313)), (s_cilsl_dum6, hspf_scratch_storage(314)), &
         (s_cilsl_rnffp, hspf_scratch_storage(319)), (s_cilsl_dum7, hspf_scratch_storage(320)), &
         (s_cilsl_surs, hspf_scratch_storage(365)), (s_cilsl_dum8, hspf_scratch_storage(366)), &
         (s_cilsl_ssfp, hspf_scratch_storage(378)), (s_cilsl_dum9, hspf_scratch_storage(379)), &
         (s_cilsl_iwcf1, hspf_scratch_storage(380)), (s_cilsl_dum10, hspf_scratch_storage(400)), &
         (s_cilsl_sofp, hspf_scratch_storage(413)), (s_cilsl_dum11, hspf_scratch_storage(414)), &
         (s_cilsl_sldif, hspf_scratch_storage(417)), (s_cilsl_slsdfp, hspf_scratch_storage(422)), &
         (s_cilsl_vasdfg, hspf_scratch_storage(423)), (s_cilsl_vrsdfg, hspf_scratch_storage(424)), &
         (s_cilsl_sdopfg, hspf_scratch_storage(425)), (s_cilsl_accsdm, hspf_scratch_storage(426)), &
         (s_cilsl_remsdm, hspf_scratch_storage(438)), (s_cilsl_keim, hspf_scratch_storage(450)), &
         (s_cilsl_jeim, hspf_scratch_storage(451)), (s_cilsl_drydfg, hspf_scratch_storage(452)), &
         (s_cilsl_slds, hspf_scratch_storage(453)), (s_cilsl_sldsfp, hspf_scratch_storage(454)), &
         (s_cilsl_accsdp, hspf_scratch_storage(455)), (s_cilsl_remsdp, hspf_scratch_storage(456)), &
         (s_cilsl_sdcf1, hspf_scratch_storage(457)), (s_cilsl_sosdfp, hspf_scratch_storage(462)), &
         (s_cilsl_dumimp, hspf_scratch_storage(463))
   EQUIVALENCE &
         (s_cmdum_asvec, hspf_scratch_storage(1))
   EQUIVALENCE &
         (s_cmosv_osv, hspf_scratch_storage(1))
   EQUIVALENCE &
         (s_cmuts_mutfl, hspf_scratch_storage(1)), (s_cmuts_npt, hspf_scratch_storage(2)), &
         (s_cmuts_nmn, hspf_scratch_storage(3)), (s_cmuts_nlines, hspf_scratch_storage(4)), &
         (s_cmuts_missfg, hspf_scratch_storage(5)), (s_cmuts_ncurv, hspf_scratch_storage(6)), &
         (s_cmuts_messu, hspf_scratch_storage(7)), (s_cmuts_msgfl, hspf_scratch_storage(8)), &
         (s_cmuts_mutno, hspf_scratch_storage(9)), (s_cmuts_filval, hspf_scratch_storage(10)), &
         (s_cmuts_duma, hspf_scratch_storage(11)), (s_cmuts_uunits, hspf_scratch_storage(29)), &
         (s_cmuts_pivl, hspf_scratch_storage(30)), (s_cmuts_delt, hspf_scratch_storage(31)), &
         (s_cmuts_nday, hspf_scratch_storage(32)), (s_cmuts_yr, hspf_scratch_storage(44)), &
         (s_cmuts_mon, hspf_scratch_storage(45)), (s_cmuts_day, hspf_scratch_storage(46)), &
         (s_cmuts_hr, hspf_scratch_storage(47)), (s_cmuts_min, hspf_scratch_storage(48)), &
         (s_cmuts_ivl, hspf_scratch_storage(49)), (s_cmuts_ivl1, hspf_scratch_storage(50)), &
         (s_cmuts_ndays, hspf_scratch_storage(51)), (s_cmuts_pivlno, hspf_scratch_storage(52)), &
         (s_cmuts_stfg, hspf_scratch_storage(53)), (s_cmuts_val, hspf_scratch_storage(54)), &
         (s_cmuts_ptfp, hspf_scratch_storage(74)), (s_cmuts_mnfp, hspf_scratch_storage(94)), &
         (s_cmuts_dummut, hspf_scratch_storage(114))
   EQUIVALENCE &
         (s_cplat_airtfg, hspf_scratch_storage(1)), (s_cplat_snowfg, hspf_scratch_storage(2)), &
         (s_cplat_pwatfg, hspf_scratch_storage(3)), (s_cplat_sedfg, hspf_scratch_storage(4)), &
         (s_cplat_pstfg, hspf_scratch_storage(5)), (s_cplat_pwgfg, hspf_scratch_storage(6)), &
         (s_cplat_pqalfg, hspf_scratch_storage(7)), (s_cplat_mstlfg, hspf_scratch_storage(8)), &
         (s_cplat_pestfg, hspf_scratch_storage(9)), (s_cplat_nitrfg, hspf_scratch_storage(10)), &
         (s_cplat_phosfg, hspf_scratch_storage(11)), (s_cplat_tracfg, hspf_scratch_storage(12)), &
         (s_cplat_agfg, hspf_scratch_storage(13)), (s_cplat_pflag, hspf_scratch_storage(14)), &
         (s_cplat_bflag, hspf_scratch_storage(26)), (s_cplat_pivl, hspf_scratch_storage(38)), &
         (s_cplat_bivl, hspf_scratch_storage(39)), (s_cplat_pyrend, hspf_scratch_storage(40)), &
         (s_cplat_byrend, hspf_scratch_storage(41)), (s_cplat_perpfg, hspf_scratch_storage(42)), &
         (s_cplat_perbfg, hspf_scratch_storage(43)), (s_cplat_uunits, hspf_scratch_storage(44)), &
         (s_cplat_iunits, hspf_scratch_storage(45)), (s_cplat_ounits, hspf_scratch_storage(46)), &
         (s_cplat_punit, hspf_scratch_storage(47)), (s_cplat_bunit, hspf_scratch_storage(49)), &
         (s_cplat_messu, hspf_scratch_storage(51)), (s_cplat_msgfl, hspf_scratch_storage(52)), &
         (s_cplat_lsno, hspf_scratch_storage(53)), (s_cplat_lsid, hspf_scratch_storage(54)), &
         (s_cplat_delt, hspf_scratch_storage(59)), (s_cplat_delt60, hspf_scratch_storage(60)), &
         (s_cplat_delt5, hspf_scratch_storage(61)), (s_cplat_nday, hspf_scratch_storage(62)), &
         (s_cplat_ndays, hspf_scratch_storage(74)), (s_cplat_dumw, hspf_scratch_storage(75)), &
         (s_cplat_hrfg, hspf_scratch_storage(77)), (s_cplat_dayfg, hspf_scratch_storage(78)), &
         (s_cplat_stfg, hspf_scratch_storage(79)), (s_cplat_edayfg, hspf_scratch_storage(80)), &
         (s_cplat_emonfg, hspf_scratch_storage(81)), (s_cplat_epyrfg, hspf_scratch_storage(82)), &
         (s_cplat_ebyrfg, hspf_scratch_storage(83)), (s_cplat_yr, hspf_scratch_storage(84)), &
         (s_cplat_mon, hspf_scratch_storage(85)), (s_cplat_day, hspf_scratch_storage(86)), &
         (s_cplat_hr, hspf_scratch_storage(87)), (s_cplat_min, hspf_scratch_storage(88)), &
         (s_cplat_ivl, hspf_scratch_storage(89)), (s_cplat_ivl1, hspf_scratch_storage(90)), &
         (s_cplat_pivlno, hspf_scratch_storage(91)), (s_cplat_bivlno, hspf_scratch_storage(92)), &
         (s_cplat_nxtmon, hspf_scratch_storage(93)), (s_cplat_spafp, hspf_scratch_storage(94)), &
         (s_cplat_spaknd, hspf_scratch_storage(95)), (s_cplat_spivl, hspf_scratch_storage(96)), &
         (s_cplat_spopno, hspf_scratch_storage(97)), (s_cplat_spout, hspf_scratch_storage(98)), &
         (s_cplat_spnund, hspf_scratch_storage(99)), (s_cplat_dumgen, hspf_scratch_storage(100)), &
         (s_cplat_gatmp, hspf_scratch_storage(113)), (s_cplat_preca, hspf_scratch_storage(114)), &
         (s_cplat_gatfp, hspf_scratch_storage(115)), (s_cplat_precfp, hspf_scratch_storage(116)), &
         (s_cplat_lapse, hspf_scratch_storage(117)), (s_cplat_eldat, hspf_scratch_storage(141)), &
         (s_cplat_airtmp, hspf_scratch_storage(142)), (s_cplat_airts, hspf_scratch_storage(143)), &
         (s_cplat_airtfp, hspf_scratch_storage(144)), (s_cplat_dumper, hspf_scratch_storage(145))
   EQUIVALENCE &
         (s_cplms_airtfg, hspf_scratch_storage(1)), (s_cplms_snowfg, hspf_scratch_storage(2)), &
         (s_cplms_pwatfg, hspf_scratch_storage(3)), (s_cplms_sedfg, hspf_scratch_storage(4)), &
         (s_cplms_pstfg, hspf_scratch_storage(5)), (s_cplms_pwgfg, hspf_scratch_storage(6)), &
         (s_cplms_pqalfg, hspf_scratch_storage(7)), (s_cplms_mstlfg, hspf_scratch_storage(8)), &
         (s_cplms_pestfg, hspf_scratch_storage(9)), (s_cplms_nitrfg, hspf_scratch_storage(10)), &
         (s_cplms_phosfg, hspf_scratch_storage(11)), (s_cplms_tracfg, hspf_scratch_storage(12)), &
         (s_cplms_agfg, hspf_scratch_storage(13)), (s_cplms_pflag, hspf_scratch_storage(14)), &
         (s_cplms_bflag, hspf_scratch_storage(26)), (s_cplms_pivl, hspf_scratch_storage(38)), &
         (s_cplms_bivl, hspf_scratch_storage(39)), (s_cplms_pyrend, hspf_scratch_storage(40)), &
         (s_cplms_byrend, hspf_scratch_storage(41)), (s_cplms_perpfg, hspf_scratch_storage(42)), &
         (s_cplms_perbfg, hspf_scratch_storage(43)), (s_cplms_uunits, hspf_scratch_storage(44)), &
         (s_cplms_iunits, hspf_scratch_storage(45)), (s_cplms_ounits, hspf_scratch_storage(46)), &
         (s_cplms_punit, hspf_scratch_storage(47)), (s_cplms_bunit, hspf_scratch_storage(49)), &
         (s_cplms_messu, hspf_scratch_storage(51)), (s_cplms_msgfl, hspf_scratch_storage(52)), &
         (s_cplms_lsno, hspf_scratch_storage(53)), (s_cplms_lsid, hspf_scratch_storage(54)), &
         (s_cplms_delt, hspf_scratch_storage(59)), (s_cplms_delt60, hspf_scratch_storage(60)), &
         (s_cplms_delt5, hspf_scratch_storage(61)), (s_cplms_nday, hspf_scratch_storage(62)), &
         (s_cplms_ndays, hspf_scratch_storage(74)), (s_cplms_dumw, hspf_scratch_storage(75)), &
         (s_cplms_hrfg, hspf_scratch_storage(77)), (s_cplms_dayfg, hspf_scratch_storage(78)), &
         (s_cplms_stfg, hspf_scratch_storage(79)), (s_cplms_edayfg, hspf_scratch_storage(80)), &
         (s_cplms_emonfg, hspf_scratch_storage(81)), (s_cplms_epyrfg, hspf_scratch_storage(82)), &
         (s_cplms_ebyrfg, hspf_scratch_storage(83)), (s_cplms_yr, hspf_scratch_storage(84)), &
         (s_cplms_mon, hspf_scratch_storage(85)), (s_cplms_day, hspf_scratch_storage(86)), &
         (s_cplms_hr, hspf_scratch_storage(87)), (s_cplms_min, hspf_scratch_storage(88)), &
         (s_cplms_ivl, hspf_scratch_storage(89)), (s_cplms_ivl1, hspf_scratch_storage(90)), &
         (s_cplms_pivlno, hspf_scratch_storage(91)), (s_cplms_bivlno, hspf_scratch_storage(92)), &
         (s_cplms_nxtmon, hspf_scratch_storage(93)), (s_cplms_spafp, hspf_scratch_storage(94)), &
         (s_cplms_spaknd, hspf_scratch_storage(95)), (s_cplms_spivl, hspf_scratch_storage(96)), &
         (s_cplms_spopno, hspf_scratch_storage(97)), (s_cplms_spout, hspf_scratch_storage(98)), &
         (s_cplms_spnund, hspf_scratch_storage(99)), (s_cplms_dumgen, hspf_scratch_storage(100)), &
         (s_cplms_dum1, hspf_scratch_storage(113)), (s_cplms_vuzfg, hspf_scratch_storage(372)), &
         (s_cplms_dum2, hspf_scratch_storage(373)), (s_cplms_lzsn, hspf_scratch_storage(540)), &
         (s_cplms_dum3, hspf_scratch_storage(541)), (s_cplms_uzsnm, hspf_scratch_storage(632)), &
         (s_cplms_dum4, hspf_scratch_storage(644)), (s_cplms_surs, hspf_scratch_storage(939)), &
         (s_cplms_uzs, hspf_scratch_storage(940)), (s_cplms_ifws, hspf_scratch_storage(941)), &
         (s_cplms_lzs, hspf_scratch_storage(942)), (s_cplms_agws, hspf_scratch_storage(943)), &
         (s_cplms_dum5, hspf_scratch_storage(944)), (s_cplms_uzsn, hspf_scratch_storage(959)), &
         (s_cplms_dum6, hspf_scratch_storage(960)), (s_cplms_surss, hspf_scratch_storage(964)), &
         (s_cplms_dum7, hspf_scratch_storage(965)), (s_cplms_ssfp, hspf_scratch_storage(980)), &
         (s_cplms_uzsfp, hspf_scratch_storage(981)), (s_cplms_isfp, hspf_scratch_storage(982)), &
         (s_cplms_lzsfp, hspf_scratch_storage(983)), (s_cplms_agwsfp, hspf_scratch_storage(984)), &
         (s_cplms_dum8, hspf_scratch_storage(985)), (s_cplms_pwcf1, hspf_scratch_storage(992)), &
         (s_cplms_dum9, hspf_scratch_storage(1022)), (s_cplms_pwcf5, hspf_scratch_storage(1082)), &
         (s_cplms_dum10, hspf_scratch_storage(1112)), (s_cplms_suri, hspf_scratch_storage(1127)), &
         (s_cplms_dum11, hspf_scratch_storage(1128)), (s_cplms_sofp, hspf_scratch_storage(1184)), &
         (s_cplms_iofp, hspf_scratch_storage(1185)), (s_cplms_aofp, hspf_scratch_storage(1186)), &
         (s_cplms_dum12, hspf_scratch_storage(1187)), (s_cplms_igifp, hspf_scratch_storage(1188)), &
         (s_cplms_dum13, hspf_scratch_storage(1189)), (s_cplms_iifp, hspf_scratch_storage(1208)), &
         (s_cplms_uzifp, hspf_scratch_storage(1209)), (s_cplms_inffp, hspf_scratch_storage(1210)), &
         (s_cplms_pcfp, hspf_scratch_storage(1211)), (s_cplms_dum14, hspf_scratch_storage(1212)), &
         (s_cplms_aifp, hspf_scratch_storage(1213)), (s_cplms_surifp, hspf_scratch_storage(1214)), &
         (s_cplms_irdmfp, hspf_scratch_storage(1215)), (s_cplms_dum15, hspf_scratch_storage(1216)), &
         (s_cplms_cfinma, hspf_scratch_storage(3630)), (s_cplms_slmpf, hspf_scratch_storage(3631)), &
         (s_cplms_ulpf, hspf_scratch_storage(3632)), (s_cplms_llpf, hspf_scratch_storage(3633)), &
         (s_cplms_mst, hspf_scratch_storage(3634)), (s_cplms_frac, hspf_scratch_storage(3639)), &
         (s_cplms_mstfp, hspf_scratch_storage(3647)), (s_cplms_fracfp, hspf_scratch_storage(3652)), &
         (s_cplms_dumper, hspf_scratch_storage(3660))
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
   EQUIVALENCE &
         (s_cplpg_airtfg, hspf_scratch_storage(1)), (s_cplpg_snowfg, hspf_scratch_storage(2)), &
         (s_cplpg_pwatfg, hspf_scratch_storage(3)), (s_cplpg_sedfg, hspf_scratch_storage(4)), &
         (s_cplpg_pstfg, hspf_scratch_storage(5)), (s_cplpg_pwgfg, hspf_scratch_storage(6)), &
         (s_cplpg_pqalfg, hspf_scratch_storage(7)), (s_cplpg_mstlfg, hspf_scratch_storage(8)), &
         (s_cplpg_pestfg, hspf_scratch_storage(9)), (s_cplpg_nitrfg, hspf_scratch_storage(10)), &
         (s_cplpg_phosfg, hspf_scratch_storage(11)), (s_cplpg_tracfg, hspf_scratch_storage(12)), &
         (s_cplpg_agfg, hspf_scratch_storage(13)), (s_cplpg_pflag, hspf_scratch_storage(14)), &
         (s_cplpg_bflag, hspf_scratch_storage(26)), (s_cplpg_pivl, hspf_scratch_storage(38)), &
         (s_cplpg_bivl, hspf_scratch_storage(39)), (s_cplpg_pyrend, hspf_scratch_storage(40)), &
         (s_cplpg_byrend, hspf_scratch_storage(41)), (s_cplpg_perpfg, hspf_scratch_storage(42)), &
         (s_cplpg_perbfg, hspf_scratch_storage(43)), (s_cplpg_uunits, hspf_scratch_storage(44)), &
         (s_cplpg_iunits, hspf_scratch_storage(45)), (s_cplpg_ounits, hspf_scratch_storage(46)), &
         (s_cplpg_punit, hspf_scratch_storage(47)), (s_cplpg_bunit, hspf_scratch_storage(49)), &
         (s_cplpg_messu, hspf_scratch_storage(51)), (s_cplpg_msgfl, hspf_scratch_storage(52)), &
         (s_cplpg_lsno, hspf_scratch_storage(53)), (s_cplpg_lsid, hspf_scratch_storage(54)), &
         (s_cplpg_delt, hspf_scratch_storage(59)), (s_cplpg_delt60, hspf_scratch_storage(60)), &
         (s_cplpg_delt5, hspf_scratch_storage(61)), (s_cplpg_nday, hspf_scratch_storage(62)), &
         (s_cplpg_ndays, hspf_scratch_storage(74)), (s_cplpg_dumw, hspf_scratch_storage(75)), &
         (s_cplpg_hrfg, hspf_scratch_storage(77)), (s_cplpg_dayfg, hspf_scratch_storage(78)), &
         (s_cplpg_stfg, hspf_scratch_storage(79)), (s_cplpg_edayfg, hspf_scratch_storage(80)), &
         (s_cplpg_emonfg, hspf_scratch_storage(81)), (s_cplpg_epyrfg, hspf_scratch_storage(82)), &
         (s_cplpg_ebyrfg, hspf_scratch_storage(83)), (s_cplpg_yr, hspf_scratch_storage(84)), &
         (s_cplpg_mon, hspf_scratch_storage(85)), (s_cplpg_day, hspf_scratch_storage(86)), &
         (s_cplpg_hr, hspf_scratch_storage(87)), (s_cplpg_min, hspf_scratch_storage(88)), &
         (s_cplpg_ivl, hspf_scratch_storage(89)), (s_cplpg_ivl1, hspf_scratch_storage(90)), &
         (s_cplpg_pivlno, hspf_scratch_storage(91)), (s_cplpg_bivlno, hspf_scratch_storage(92)), &
         (s_cplpg_nxtmon, hspf_scratch_storage(93)), (s_cplpg_spafp, hspf_scratch_storage(94)), &
         (s_cplpg_spaknd, hspf_scratch_storage(95)), (s_cplpg_spivl, hspf_scratch_storage(96)), &
         (s_cplpg_spopno, hspf_scratch_storage(97)), (s_cplpg_spout, hspf_scratch_storage(98)), &
         (s_cplpg_spnund, hspf_scratch_storage(99)), (s_cplpg_dumgen, hspf_scratch_storage(100)), &
         (s_cplpg_dumper, hspf_scratch_storage(113))
   EQUIVALENCE &
         (s_cplph_airtfg, hspf_scratch_storage(1)), (s_cplph_snowfg, hspf_scratch_storage(2)), &
         (s_cplph_pwatfg, hspf_scratch_storage(3)), (s_cplph_sedfg, hspf_scratch_storage(4)), &
         (s_cplph_pstfg, hspf_scratch_storage(5)), (s_cplph_pwgfg, hspf_scratch_storage(6)), &
         (s_cplph_pqalfg, hspf_scratch_storage(7)), (s_cplph_mstlfg, hspf_scratch_storage(8)), &
         (s_cplph_pestfg, hspf_scratch_storage(9)), (s_cplph_nitrfg, hspf_scratch_storage(10)), &
         (s_cplph_phosfg, hspf_scratch_storage(11)), (s_cplph_tracfg, hspf_scratch_storage(12)), &
         (s_cplph_agfg, hspf_scratch_storage(13)), (s_cplph_pflag, hspf_scratch_storage(14)), &
         (s_cplph_bflag, hspf_scratch_storage(26)), (s_cplph_pivl, hspf_scratch_storage(38)), &
         (s_cplph_bivl, hspf_scratch_storage(39)), (s_cplph_pyrend, hspf_scratch_storage(40)), &
         (s_cplph_byrend, hspf_scratch_storage(41)), (s_cplph_perpfg, hspf_scratch_storage(42)), &
         (s_cplph_perbfg, hspf_scratch_storage(43)), (s_cplph_uunits, hspf_scratch_storage(44)), &
         (s_cplph_iunits, hspf_scratch_storage(45)), (s_cplph_ounits, hspf_scratch_storage(46)), &
         (s_cplph_punit, hspf_scratch_storage(47)), (s_cplph_bunit, hspf_scratch_storage(49)), &
         (s_cplph_messu, hspf_scratch_storage(51)), (s_cplph_msgfl, hspf_scratch_storage(52)), &
         (s_cplph_lsno, hspf_scratch_storage(53)), (s_cplph_lsid, hspf_scratch_storage(54)), &
         (s_cplph_delt, hspf_scratch_storage(59)), (s_cplph_delt60, hspf_scratch_storage(60)), &
         (s_cplph_delt5, hspf_scratch_storage(61)), (s_cplph_nday, hspf_scratch_storage(62)), &
         (s_cplph_ndays, hspf_scratch_storage(74)), (s_cplph_dumw, hspf_scratch_storage(75)), &
         (s_cplph_hrfg, hspf_scratch_storage(77)), (s_cplph_dayfg, hspf_scratch_storage(78)), &
         (s_cplph_stfg, hspf_scratch_storage(79)), (s_cplph_edayfg, hspf_scratch_storage(80)), &
         (s_cplph_emonfg, hspf_scratch_storage(81)), (s_cplph_epyrfg, hspf_scratch_storage(82)), &
         (s_cplph_ebyrfg, hspf_scratch_storage(83)), (s_cplph_yr, hspf_scratch_storage(84)), &
         (s_cplph_mon, hspf_scratch_storage(85)), (s_cplph_day, hspf_scratch_storage(86)), &
         (s_cplph_hr, hspf_scratch_storage(87)), (s_cplph_min, hspf_scratch_storage(88)), &
         (s_cplph_ivl, hspf_scratch_storage(89)), (s_cplph_ivl1, hspf_scratch_storage(90)), &
         (s_cplph_pivlno, hspf_scratch_storage(91)), (s_cplph_bivlno, hspf_scratch_storage(92)), &
         (s_cplph_nxtmon, hspf_scratch_storage(93)), (s_cplph_spafp, hspf_scratch_storage(94)), &
         (s_cplph_spaknd, hspf_scratch_storage(95)), (s_cplph_spivl, hspf_scratch_storage(96)), &
         (s_cplph_spopno, hspf_scratch_storage(97)), (s_cplph_spout, hspf_scratch_storage(98)), &
         (s_cplph_spnund, hspf_scratch_storage(99)), (s_cplph_dumgen, hspf_scratch_storage(100)), &
         (s_cplph_dum1, hspf_scratch_storage(113)), (s_cplph_precfp, hspf_scratch_storage(116)), &
         (s_cplph_dum2, hspf_scratch_storage(117)), (s_cplph_snif, hspf_scratch_storage(145)), &
         (s_cplph_dum3, hspf_scratch_storage(150)), (s_cplph_ncrp, hspf_scratch_storage(399)), &
         (s_cplph_crpdat, hspf_scratch_storage(400)), (s_cplph_dum4, hspf_scratch_storage(412)), &
         (s_cplph_soild, hspf_scratch_storage(812)), (s_cplph_slme, hspf_scratch_storage(816)), &
         (s_cplph_slsm, hspf_scratch_storage(817)), (s_cplph_ulsm, hspf_scratch_storage(818)), &
         (s_cplph_llsm, hspf_scratch_storage(819)), (s_cplph_alsm, hspf_scratch_storage(820)), &
         (s_cplph_wiltpt, hspf_scratch_storage(821)), (s_cplph_dum5, hspf_scratch_storage(825)), &
         (s_cplph_surs, hspf_scratch_storage(939)), (s_cplph_uzs, hspf_scratch_storage(940)), &
         (s_cplph_dum6, hspf_scratch_storage(941)), (s_cplph_lzs, hspf_scratch_storage(942)), &
         (s_cplph_agws, hspf_scratch_storage(943)), (s_cplph_dum7, hspf_scratch_storage(944)), &
         (s_cplph_sosed, hspf_scratch_storage(1341)), (s_cplph_dum8, hspf_scratch_storage(1342)), &
         (s_cplph_sosdfp, hspf_scratch_storage(1354)), (s_cplph_dum9, hspf_scratch_storage(1355)), &
         (s_cplph_sltmp, hspf_scratch_storage(1434)), (s_cplph_ultmp, hspf_scratch_storage(1435)), &
         (s_cplph_lgtmp, hspf_scratch_storage(1436)), (s_cplph_dum10, hspf_scratch_storage(1437)), &
         (s_cplph_sltfp, hspf_scratch_storage(1445)), (s_cplph_ultfp, hspf_scratch_storage(1446)), &
         (s_cplph_lgtfp, hspf_scratch_storage(1447)), (s_cplph_dum11, hspf_scratch_storage(1448)), &
         (s_cplph_mst, hspf_scratch_storage(3634)), (s_cplph_frac, hspf_scratch_storage(3639)), &
         (s_cplph_mstfp, hspf_scratch_storage(3647)), (s_cplph_fracfp, hspf_scratch_storage(3652)), &
         (s_cplph_dum12, hspf_scratch_storage(3660)), (s_cplph_aggtfg, hspf_scratch_storage(4165)), &
         (s_cplph_pswcnt, hspf_scratch_storage(4166)), (s_cplph_dum13, hspf_scratch_storage(4172)), &
         (s_cplph_nuptfg, hspf_scratch_storage(4952)), (s_cplph_dum14, hspf_scratch_storage(4953)), &
         (s_cplph_crpday, hspf_scratch_storage(4969)), (s_cplph_crpfrc, hspf_scratch_storage(5008))&
         , &
         (s_cplph_dum15, hspf_scratch_storage(5047)), (s_cplph_phoif, hspf_scratch_storage(6747)), &
         (s_cplph_phoifx, hspf_scratch_storage(6762)), (s_cplph_pholif, hspf_scratch_storage(6765))&
         , &
         (s_cplph_psdif, hspf_scratch_storage(6790)), (s_cplph_lip4sx, hspf_scratch_storage(6800)), &
         (s_cplph_lisdpx, hspf_scratch_storage(6805)), (s_cplph_phaffp, hspf_scratch_storage(6807))&
         , &
         (s_cplph_phacfp, hspf_scratch_storage(6811)), (s_cplph_vputfg, hspf_scratch_storage(6815))&
         , &
         (s_cplph_forpfg, hspf_scratch_storage(6816)), (s_cplph_itmaxp, hspf_scratch_storage(6817))&
         , &
         (s_cplph_bnump, hspf_scratch_storage(6818)), (s_cplph_cnump, hspf_scratch_storage(6819)), &
         (s_cplph_puptfg, hspf_scratch_storage(6820)), (s_cplph_phadfg, hspf_scratch_storage(6821))&
         , &
         (s_cplph_puptgt, hspf_scratch_storage(6829)), (s_cplph_pmxrat, hspf_scratch_storage(6830))&
         , &
         (s_cplph_phafxm, hspf_scratch_storage(6831)), (s_cplph_phacnm, hspf_scratch_storage(6879))&
         , &
         (s_cplph_skplpm, hspf_scratch_storage(6927)), (s_cplph_ukplpm, hspf_scratch_storage(6939))&
         , &
         (s_cplph_lkplpm, hspf_scratch_storage(6951)), (s_cplph_akplpm, hspf_scratch_storage(6963))&
         , &
         (s_cplph_puptfm, hspf_scratch_storage(6975)), (s_cplph_spuptm, hspf_scratch_storage(6987))&
         , &
         (s_cplph_upuptm, hspf_scratch_storage(6999)), (s_cplph_lpuptm, hspf_scratch_storage(7011))&
         , &
         (s_cplph_apuptm, hspf_scratch_storage(7023)), (s_cplph_gppm, hspf_scratch_storage(7035)), &
         (s_cplph_sppm, hspf_scratch_storage(7041)), (s_cplph_uppm, hspf_scratch_storage(7049)), &
         (s_cplph_lppm, hspf_scratch_storage(7057)), (s_cplph_appm, hspf_scratch_storage(7065)), &
         (s_cplph_bivlp, hspf_scratch_storage(7073)), (s_cplph_civlp, hspf_scratch_storage(7074)), &
         (s_cplph_pwcnt, hspf_scratch_storage(7075)), (s_cplph_pecnt, hspf_scratch_storage(7082)), &
         (s_cplph_sp, hspf_scratch_storage(7083)), (s_cplph_up, hspf_scratch_storage(7087)), &
         (s_cplph_ip, hspf_scratch_storage(7091)), (s_cplph_lp, hspf_scratch_storage(7092)), &
         (s_cplph_ap, hspf_scratch_storage(7096)), (s_cplph_tp, hspf_scratch_storage(7100)), &
         (s_cplph_tpho, hspf_scratch_storage(7104)), (s_cplph_totp, hspf_scratch_storage(7109)), &
         (s_cplph_spdfc, hspf_scratch_storage(7114)), (s_cplph_updfc, hspf_scratch_storage(7115)), &
         (s_cplph_lpdfc, hspf_scratch_storage(7116)), (s_cplph_apdfc, hspf_scratch_storage(7117)), &
         (s_cplph_tpdfc, hspf_scratch_storage(7118)), (s_cplph_spfp, hspf_scratch_storage(7119)), &
         (s_cplph_upfp, hspf_scratch_storage(7123)), (s_cplph_ipfp, hspf_scratch_storage(7127)), &
         (s_cplph_lpfp, hspf_scratch_storage(7128)), (s_cplph_apfp, hspf_scratch_storage(7132)), &
         (s_cplph_tpfp, hspf_scratch_storage(7136)), (s_cplph_tphfp, hspf_scratch_storage(7140)), &
         (s_cplph_tphofp, hspf_scratch_storage(7145)), (s_cplph_pdfctx, hspf_scratch_storage(7146))&
         , &
         (s_cplph_skplp, hspf_scratch_storage(7151)), (s_cplph_ukplp, hspf_scratch_storage(7152)), &
         (s_cplph_lkplp, hspf_scratch_storage(7153)), (s_cplph_akplp, hspf_scratch_storage(7154)), &
         (s_cplph_spuptg, hspf_scratch_storage(7155)), (s_cplph_upuptg, hspf_scratch_storage(7156))&
         , &
         (s_cplph_lpuptg, hspf_scratch_storage(7157)), (s_cplph_apuptg, hspf_scratch_storage(7158))&
         , &
         (s_cplph_puptgx, hspf_scratch_storage(7159)), (s_cplph_spputg, hspf_scratch_storage(7163))&
         , &
         (s_cplph_upputg, hspf_scratch_storage(7164)), (s_cplph_lpputg, hspf_scratch_storage(7165))&
         , &
         (s_cplph_apputg, hspf_scratch_storage(7166)), (s_cplph_sprxf, hspf_scratch_storage(7167)), &
         (s_cplph_uprxf, hspf_scratch_storage(7172)), (s_cplph_lprxf, hspf_scratch_storage(7177)), &
         (s_cplph_aprxf, hspf_scratch_storage(7182)), (s_cplph_pcfx1, hspf_scratch_storage(7187)), &
         (s_cplph_pcfx2, hspf_scratch_storage(7197)), (s_cplph_pcfx3, hspf_scratch_storage(7222)), &
         (s_cplph_pcfx4, hspf_scratch_storage(7237)), (s_cplph_pcfx5, hspf_scratch_storage(7262)), &
         (s_cplph_sosedp, hspf_scratch_storage(7287)), (s_cplph_pophos, hspf_scratch_storage(7288))&
         , &
         (s_cplph_pcfx6, hspf_scratch_storage(7289)), (s_cplph_pcfx7, hspf_scratch_storage(7309)), &
         (s_cplph_phadep, hspf_scratch_storage(7329)), (s_cplph_sdpfp, hspf_scratch_storage(7333)), &
         (s_cplph_tsp4sx, hspf_scratch_storage(7335)), (s_cplph_ssp4sx, hspf_scratch_storage(7340))&
         , &
         (s_cplph_p4imbx, hspf_scratch_storage(7343)), (s_cplph_orpmnx, hspf_scratch_storage(7348))&
         , &
         (s_cplph_osdpfp, hspf_scratch_storage(7353)), (s_cplph_popfp, hspf_scratch_storage(7354)), &
         (s_cplph_phaddx, hspf_scratch_storage(7355)), (s_cplph_phadwx, hspf_scratch_storage(7359))&
         , &
         (s_cplph_phadpx, hspf_scratch_storage(7363)), (s_cplph_dumper, hspf_scratch_storage(7367))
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
   EQUIVALENCE &
         (s_cplpw_airtfg, hspf_scratch_storage(1)), (s_cplpw_snowfg, hspf_scratch_storage(2)), &
         (s_cplpw_pwatfg, hspf_scratch_storage(3)), (s_cplpw_sedfg, hspf_scratch_storage(4)), &
         (s_cplpw_pstfg, hspf_scratch_storage(5)), (s_cplpw_pwgfg, hspf_scratch_storage(6)), &
         (s_cplpw_pqalfg, hspf_scratch_storage(7)), (s_cplpw_mstlfg, hspf_scratch_storage(8)), &
         (s_cplpw_pestfg, hspf_scratch_storage(9)), (s_cplpw_nitrfg, hspf_scratch_storage(10)), &
         (s_cplpw_phosfg, hspf_scratch_storage(11)), (s_cplpw_tracfg, hspf_scratch_storage(12)), &
         (s_cplpw_agfg, hspf_scratch_storage(13)), (s_cplpw_pflag, hspf_scratch_storage(14)), &
         (s_cplpw_bflag, hspf_scratch_storage(26)), (s_cplpw_pivl, hspf_scratch_storage(38)), &
         (s_cplpw_bivl, hspf_scratch_storage(39)), (s_cplpw_pyrend, hspf_scratch_storage(40)), &
         (s_cplpw_byrend, hspf_scratch_storage(41)), (s_cplpw_perpfg, hspf_scratch_storage(42)), &
         (s_cplpw_perbfg, hspf_scratch_storage(43)), (s_cplpw_uunits, hspf_scratch_storage(44)), &
         (s_cplpw_iunits, hspf_scratch_storage(45)), (s_cplpw_ounits, hspf_scratch_storage(46)), &
         (s_cplpw_punit, hspf_scratch_storage(47)), (s_cplpw_bunit, hspf_scratch_storage(49)), &
         (s_cplpw_messu, hspf_scratch_storage(51)), (s_cplpw_msgfl, hspf_scratch_storage(52)), &
         (s_cplpw_lsno, hspf_scratch_storage(53)), (s_cplpw_lsid, hspf_scratch_storage(54)), &
         (s_cplpw_delt, hspf_scratch_storage(59)), (s_cplpw_delt60, hspf_scratch_storage(60)), &
         (s_cplpw_delt5, hspf_scratch_storage(61)), (s_cplpw_nday, hspf_scratch_storage(62)), &
         (s_cplpw_ndays, hspf_scratch_storage(74)), (s_cplpw_dumw, hspf_scratch_storage(75)), &
         (s_cplpw_hrfg, hspf_scratch_storage(77)), (s_cplpw_dayfg, hspf_scratch_storage(78)), &
         (s_cplpw_stfg, hspf_scratch_storage(79)), (s_cplpw_edayfg, hspf_scratch_storage(80)), &
         (s_cplpw_emonfg, hspf_scratch_storage(81)), (s_cplpw_epyrfg, hspf_scratch_storage(82)), &
         (s_cplpw_ebyrfg, hspf_scratch_storage(83)), (s_cplpw_yr, hspf_scratch_storage(84)), &
         (s_cplpw_mon, hspf_scratch_storage(85)), (s_cplpw_day, hspf_scratch_storage(86)), &
         (s_cplpw_hr, hspf_scratch_storage(87)), (s_cplpw_min, hspf_scratch_storage(88)), &
         (s_cplpw_ivl, hspf_scratch_storage(89)), (s_cplpw_ivl1, hspf_scratch_storage(90)), &
         (s_cplpw_pivlno, hspf_scratch_storage(91)), (s_cplpw_bivlno, hspf_scratch_storage(92)), &
         (s_cplpw_nxtmon, hspf_scratch_storage(93)), (s_cplpw_spafp, hspf_scratch_storage(94)), &
         (s_cplpw_spaknd, hspf_scratch_storage(95)), (s_cplpw_spivl, hspf_scratch_storage(96)), &
         (s_cplpw_spopno, hspf_scratch_storage(97)), (s_cplpw_spout, hspf_scratch_storage(98)), &
         (s_cplpw_spnund, hspf_scratch_storage(99)), (s_cplpw_dumgen, hspf_scratch_storage(100)), &
         (s_cplpw_dum1, hspf_scratch_storage(113)), (s_cplpw_preca, hspf_scratch_storage(114)), &
         (s_cplpw_dum2, hspf_scratch_storage(115)), (s_cplpw_precfp, hspf_scratch_storage(116)), &
         (s_cplpw_dum3, hspf_scratch_storage(117)), (s_cplpw_airtmp, hspf_scratch_storage(142)), &
         (s_cplpw_dum4, hspf_scratch_storage(143)), (s_cplpw_airtfp, hspf_scratch_storage(144)), &
         (s_cplpw_dum5, hspf_scratch_storage(145)), (s_cplpw_icefg, hspf_scratch_storage(157)), &
         (s_cplpw_dum6, hspf_scratch_storage(158)), (s_cplpw_melev, hspf_scratch_storage(201)), &
         (s_cplpw_dum7, hspf_scratch_storage(202)), (s_cplpw_packi, hspf_scratch_storage(235)), &
         (s_cplpw_dum8, hspf_scratch_storage(236)), (s_cplpw_snocov, hspf_scratch_storage(242)), &
         (s_cplpw_dum9, hspf_scratch_storage(243)), (s_cplpw_pifp, hspf_scratch_storage(265)), &
         (s_cplpw_dum10, hspf_scratch_storage(266)), (s_cplpw_snocfp, hspf_scratch_storage(272)), &
         (s_cplpw_dum11, hspf_scratch_storage(273)), (s_cplpw_sncf1, hspf_scratch_storage(278)), &
         (s_cplpw_dum12, hspf_scratch_storage(303)), (s_cplpw_rainf, hspf_scratch_storage(313)), &
         (s_cplpw_dum13, hspf_scratch_storage(314)), (s_cplpw_wyfp, hspf_scratch_storage(317)), &
         (s_cplpw_dum14, hspf_scratch_storage(318)), (s_cplpw_rnffp, hspf_scratch_storage(319)), &
         (s_cplpw_pwif, hspf_scratch_storage(320)), (s_cplpw_petinp, hspf_scratch_storage(345)), &
         (s_cplpw_slifp, hspf_scratch_storage(346)), (s_cplpw_ulifp, hspf_scratch_storage(347)), &
         (s_cplpw_ilifp, hspf_scratch_storage(348)), (s_cplpw_llifp, hspf_scratch_storage(349)), &
         (s_cplpw_alifp, hspf_scratch_storage(350)), (s_cplpw_petifp, hspf_scratch_storage(351)), &
         (s_cplpw_cepcfp, hspf_scratch_storage(352)), (s_cplpw_uzsnfp, hspf_scratch_storage(357)), &
         (s_cplpw_nsurfp, hspf_scratch_storage(358)), (s_cplpw_infwfp, hspf_scratch_storage(359)), &
         (s_cplpw_ircfp, hspf_scratch_storage(360)), (s_cplpw_lzemfp, hspf_scratch_storage(361)), &
         (s_cplpw_pirif, hspf_scratch_storage(362)), (s_cplpw_irrifp, hspf_scratch_storage(367)), &
         (s_cplpw_csnofg, hspf_scratch_storage(368)), (s_cplpw_rtopfg, hspf_scratch_storage(369)), &
         (s_cplpw_uzfg, hspf_scratch_storage(370)), (s_cplpw_vcsfg, hspf_scratch_storage(371)), &
         (s_cplpw_vuzfg, hspf_scratch_storage(372)), (s_cplpw_vnnfg, hspf_scratch_storage(373)), &
         (s_cplpw_vifwfg, hspf_scratch_storage(374)), (s_cplpw_vircfg, hspf_scratch_storage(375)), &
         (s_cplpw_vlefg, hspf_scratch_storage(376)), (s_cplpw_iffcfg, hspf_scratch_storage(377)), &
         (s_cplpw_hwtfg, hspf_scratch_storage(378)), (s_cplpw_irrgfg, hspf_scratch_storage(379)), &
         (s_cplpw_ifrdfg, hspf_scratch_storage(380)), (s_cplpw_ncanpy, hspf_scratch_storage(381)), &
         (s_cplpw_cannam, hspf_scratch_storage(382)), (s_cplpw_nsrows, hspf_scratch_storage(397)), &
         (s_cplpw_nscols, hspf_scratch_storage(398)), (s_cplpw_ncrp, hspf_scratch_storage(399)), &
         (s_cplpw_crpdat, hspf_scratch_storage(400)), (s_cplpw_nsked, hspf_scratch_storage(412)), &
         (s_cplpw_szonfg, hspf_scratch_storage(413)), (s_cplpw_vcrdfg, hspf_scratch_storage(414)), &
         (s_cplpw_vawdfg, hspf_scratch_storage(415)), (s_cplpw_iropfg, hspf_scratch_storage(416)), &
         (s_cplpw_irdate, hspf_scratch_storage(417)), (s_cplpw_irdura, hspf_scratch_storage(517)), &
         (s_cplpw_irchno, hspf_scratch_storage(537)), (s_cplpw_irosvk, hspf_scratch_storage(538)), &
         (s_cplpw_forest, hspf_scratch_storage(539)), (s_cplpw_lzsn, hspf_scratch_storage(540)), &
         (s_cplpw_infilt, hspf_scratch_storage(541)), (s_cplpw_lsur, hspf_scratch_storage(542)), &
         (s_cplpw_slsur, hspf_scratch_storage(543)), (s_cplpw_kvary, hspf_scratch_storage(544)), &
         (s_cplpw_kgw, hspf_scratch_storage(545)), (s_cplpw_petmax, hspf_scratch_storage(546)), &
         (s_cplpw_petmin, hspf_scratch_storage(547)), (s_cplpw_infexp, hspf_scratch_storage(548)), &
         (s_cplpw_infild, hspf_scratch_storage(549)), (s_cplpw_deepfr, hspf_scratch_storage(550)), &
         (s_cplpw_basetp, hspf_scratch_storage(551)), (s_cplpw_agwetp, hspf_scratch_storage(552)), &
         (s_cplpw_fzg, hspf_scratch_storage(553)), (s_cplpw_fzgl, hspf_scratch_storage(554)), &
         (s_cplpw_belv, hspf_scratch_storage(555)), (s_cplpw_gwdatm, hspf_scratch_storage(556)), &
         (s_cplpw_pcw, hspf_scratch_storage(557)), (s_cplpw_pgw, hspf_scratch_storage(558)), &
         (s_cplpw_upgw, hspf_scratch_storage(559)), (s_cplpw_srrc, hspf_scratch_storage(560)), &
         (s_cplpw_srexp, hspf_scratch_storage(561)), (s_cplpw_ifwsc, hspf_scratch_storage(562)), &
         (s_cplpw_delta, hspf_scratch_storage(563)), (s_cplpw_uelfac, hspf_scratch_storage(564)), &
         (s_cplpw_lelfac, hspf_scratch_storage(565)), (s_cplpw_selv, hspf_scratch_storage(566)), &
         (s_cplpw_uelv, hspf_scratch_storage(567)), (s_cplpw_lelv, hspf_scratch_storage(568)), &
         (s_cplpw_ulgws, hspf_scratch_storage(569)), (s_cplpw_llgws, hspf_scratch_storage(570)), &
         (s_cplpw_bgws, hspf_scratch_storage(571)), (s_cplpw_cepscm, hspf_scratch_storage(572)), &
         (s_cplpw_uzsnm, hspf_scratch_storage(632)), (s_cplpw_nsurm, hspf_scratch_storage(644)), &
         (s_cplpw_intfwm, hspf_scratch_storage(656)), (s_cplpw_uzra, hspf_scratch_storage(668)), &
         (s_cplpw_intgrl, hspf_scratch_storage(678)), (s_cplpw_ircm, hspf_scratch_storage(688)), &
         (s_cplpw_lzetpm, hspf_scratch_storage(700)), (s_cplpw_surtab, hspf_scratch_storage(712)), &
         (s_cplpw_soild, hspf_scratch_storage(812)), (s_cplpw_slme, hspf_scratch_storage(816)), &
         (s_cplpw_slsm, hspf_scratch_storage(817)), (s_cplpw_ulsm, hspf_scratch_storage(818)), &
         (s_cplpw_llsm, hspf_scratch_storage(819)), (s_cplpw_alsm, hspf_scratch_storage(820)), &
         (s_cplpw_wiltpt, hspf_scratch_storage(821)), (s_cplpw_fdcap, hspf_scratch_storage(825)), &
         (s_cplpw_awc, hspf_scratch_storage(829)), (s_cplpw_crpstg, hspf_scratch_storage(833)), &
         (s_cplpw_crpawd, hspf_scratch_storage(845)), (s_cplpw_crprdp, hspf_scratch_storage(857)), &
         (s_cplpw_irafac, hspf_scratch_storage(863)), (s_cplpw_ireff, hspf_scratch_storage(864)), &
         (s_cplpw_arzi, hspf_scratch_storage(865)), (s_cplpw_wiltp, hspf_scratch_storage(866)), &
         (s_cplpw_fldcap, hspf_scratch_storage(867)), (s_cplpw_crdep, hspf_scratch_storage(868)), &
         (s_cplpw_irawd, hspf_scratch_storage(869)), (s_cplpw_capris, hspf_scratch_storage(870)), &
         (s_cplpw_crdepm, hspf_scratch_storage(871)), (s_cplpw_irawdm, hspf_scratch_storage(883)), &
         (s_cplpw_irrate, hspf_scratch_storage(895)), (s_cplpw_irrsrc, hspf_scratch_storage(915)), &
         (s_cplpw_irrtgt, hspf_scratch_storage(924)), (s_cplpw_smsfg, hspf_scratch_storage(929)), &
         (s_cplpw_fsmsfg, hspf_scratch_storage(930)), (s_cplpw_pwwcnt, hspf_scratch_storage(931)), &
         (s_cplpw_pwecnt, hspf_scratch_storage(932)), (s_cplpw_ceps, hspf_scratch_storage(934)), &
         (s_cplpw_surs, hspf_scratch_storage(939)), (s_cplpw_uzs, hspf_scratch_storage(940)), &
         (s_cplpw_ifws, hspf_scratch_storage(941)), (s_cplpw_lzs, hspf_scratch_storage(942)), &
         (s_cplpw_agws, hspf_scratch_storage(943)), (s_cplpw_gwvs, hspf_scratch_storage(944)), &
         (s_cplpw_tgws, hspf_scratch_storage(945)), (s_cplpw_gwel, hspf_scratch_storage(946)), &
         (s_cplpw_inffac, hspf_scratch_storage(947)), (s_cplpw_petadj, hspf_scratch_storage(948)), &
         (s_cplpw_pwst4, hspf_scratch_storage(949)), (s_cplpw_cepsc, hspf_scratch_storage(954)), &
         (s_cplpw_uzsn, hspf_scratch_storage(959)), (s_cplpw_nsur, hspf_scratch_storage(960)), &
         (s_cplpw_intfw, hspf_scratch_storage(961)), (s_cplpw_irc, hspf_scratch_storage(962)), &
         (s_cplpw_lzetp, hspf_scratch_storage(963)), (s_cplpw_surss, hspf_scratch_storage(964)), &
         (s_cplpw_src, hspf_scratch_storage(965)), (s_cplpw_dec, hspf_scratch_storage(966)), &
         (s_cplpw_ifwk1, hspf_scratch_storage(967)), (s_cplpw_ifwk2, hspf_scratch_storage(968)), &
         (s_cplpw_lzfrac, hspf_scratch_storage(969)), (s_cplpw_rlzrat, hspf_scratch_storage(970)), &
         (s_cplpw_rparm, hspf_scratch_storage(971)), (s_cplpw_rzwsc, hspf_scratch_storage(972)), &
         (s_cplpw_rzws, hspf_scratch_storage(973)), (s_cplpw_persfp, hspf_scratch_storage(974)), &
         (s_cplpw_cepsfp, hspf_scratch_storage(975)), (s_cplpw_ssfp, hspf_scratch_storage(980)), &
         (s_cplpw_uzsfp, hspf_scratch_storage(981)), (s_cplpw_isfp, hspf_scratch_storage(982)), &
         (s_cplpw_lzsfp, hspf_scratch_storage(983)), (s_cplpw_agwsfp, hspf_scratch_storage(984)), &
         (s_cplpw_tgwsfp, hspf_scratch_storage(985)), (s_cplpw_gwelfp, hspf_scratch_storage(986)), &
         (s_cplpw_gwvsfp, hspf_scratch_storage(987)), (s_cplpw_infcfp, hspf_scratch_storage(988)), &
         (s_cplpw_petafp, hspf_scratch_storage(989)), (s_cplpw_rpmfp, hspf_scratch_storage(990)), &
         (s_cplpw_rzwsfp, hspf_scratch_storage(991)), (s_cplpw_pwcf1, hspf_scratch_storage(992)), &
         (s_cplpw_pwcf3, hspf_scratch_storage(1022)), (s_cplpw_pwcf5, hspf_scratch_storage(1082)), &
         (s_cplpw_pwcf7, hspf_scratch_storage(1112)), (s_cplpw_cepo, hspf_scratch_storage(1122)), &
         (s_cplpw_suri, hspf_scratch_storage(1127)), (s_cplpw_irrcf1, hspf_scratch_storage(1128)), &
         (s_cplpw_irrcf2, hspf_scratch_storage(1138)), (s_cplpw_irrcf3, hspf_scratch_storage(1153))&
         , &
         (s_cplpw_supyfp, hspf_scratch_storage(1183)), (s_cplpw_sofp, hspf_scratch_storage(1184)), &
         (s_cplpw_iofp, hspf_scratch_storage(1185)), (s_cplpw_aofp, hspf_scratch_storage(1186)), &
         (s_cplpw_pofp, hspf_scratch_storage(1187)), (s_cplpw_igifp, hspf_scratch_storage(1188)), &
         (s_cplpw_petfp, hspf_scratch_storage(1189)), (s_cplpw_cefp, hspf_scratch_storage(1190)), &
         (s_cplpw_cetfp, hspf_scratch_storage(1195)), (s_cplpw_cestfp, hspf_scratch_storage(1196)), &
         (s_cplpw_cepofp, hspf_scratch_storage(1197)), (s_cplpw_sefp, hspf_scratch_storage(1202)), &
         (s_cplpw_uefp, hspf_scratch_storage(1203)), (s_cplpw_lzetfp, hspf_scratch_storage(1204)), &
         (s_cplpw_aefp, hspf_scratch_storage(1205)), (s_cplpw_basefp, hspf_scratch_storage(1206)), &
         (s_cplpw_taetfp, hspf_scratch_storage(1207)), (s_cplpw_iifp, hspf_scratch_storage(1208)), &
         (s_cplpw_uzifp, hspf_scratch_storage(1209)), (s_cplpw_inffp, hspf_scratch_storage(1210)), &
         (s_cplpw_pcfp, hspf_scratch_storage(1211)), (s_cplpw_lzifp, hspf_scratch_storage(1212)), &
         (s_cplpw_aifp, hspf_scratch_storage(1213)), (s_cplpw_surifp, hspf_scratch_storage(1214)), &
         (s_cplpw_irdmfp, hspf_scratch_storage(1215)), (s_cplpw_irshfp, hspf_scratch_storage(1216))&
         , &
         (s_cplpw_irdrfp, hspf_scratch_storage(1217)), (s_cplpw_irapfp, hspf_scratch_storage(1220))&
         , &
         (s_cplpw_dum15, hspf_scratch_storage(1226)), (s_cplpw_lgtmp, hspf_scratch_storage(1436)), &
         (s_cplpw_dum16, hspf_scratch_storage(1437)), (s_cplpw_lgtfp, hspf_scratch_storage(1447)), &
         (s_cplpw_dumper, hspf_scratch_storage(1448))
   EQUIVALENCE &
         (s_cplse_airtfg, hspf_scratch_storage(1)), (s_cplse_snowfg, hspf_scratch_storage(2)), &
         (s_cplse_pwatfg, hspf_scratch_storage(3)), (s_cplse_sedfg, hspf_scratch_storage(4)), &
         (s_cplse_pstfg, hspf_scratch_storage(5)), (s_cplse_pwgfg, hspf_scratch_storage(6)), &
         (s_cplse_pqalfg, hspf_scratch_storage(7)), (s_cplse_mstlfg, hspf_scratch_storage(8)), &
         (s_cplse_pestfg, hspf_scratch_storage(9)), (s_cplse_nitrfg, hspf_scratch_storage(10)), &
         (s_cplse_phosfg, hspf_scratch_storage(11)), (s_cplse_tracfg, hspf_scratch_storage(12)), &
         (s_cplse_agfg, hspf_scratch_storage(13)), (s_cplse_pflag, hspf_scratch_storage(14)), &
         (s_cplse_bflag, hspf_scratch_storage(26)), (s_cplse_pivl, hspf_scratch_storage(38)), &
         (s_cplse_bivl, hspf_scratch_storage(39)), (s_cplse_pyrend, hspf_scratch_storage(40)), &
         (s_cplse_byrend, hspf_scratch_storage(41)), (s_cplse_perpfg, hspf_scratch_storage(42)), &
         (s_cplse_perbfg, hspf_scratch_storage(43)), (s_cplse_uunits, hspf_scratch_storage(44)), &
         (s_cplse_iunits, hspf_scratch_storage(45)), (s_cplse_ounits, hspf_scratch_storage(46)), &
         (s_cplse_punit, hspf_scratch_storage(47)), (s_cplse_bunit, hspf_scratch_storage(49)), &
         (s_cplse_messu, hspf_scratch_storage(51)), (s_cplse_msgfl, hspf_scratch_storage(52)), &
         (s_cplse_lsno, hspf_scratch_storage(53)), (s_cplse_lsid, hspf_scratch_storage(54)), &
         (s_cplse_delt, hspf_scratch_storage(59)), (s_cplse_delt60, hspf_scratch_storage(60)), &
         (s_cplse_delt5, hspf_scratch_storage(61)), (s_cplse_nday, hspf_scratch_storage(62)), &
         (s_cplse_ndays, hspf_scratch_storage(74)), (s_cplse_dumw, hspf_scratch_storage(75)), &
         (s_cplse_hrfg, hspf_scratch_storage(77)), (s_cplse_dayfg, hspf_scratch_storage(78)), &
         (s_cplse_stfg, hspf_scratch_storage(79)), (s_cplse_edayfg, hspf_scratch_storage(80)), &
         (s_cplse_emonfg, hspf_scratch_storage(81)), (s_cplse_epyrfg, hspf_scratch_storage(82)), &
         (s_cplse_ebyrfg, hspf_scratch_storage(83)), (s_cplse_yr, hspf_scratch_storage(84)), &
         (s_cplse_mon, hspf_scratch_storage(85)), (s_cplse_day, hspf_scratch_storage(86)), &
         (s_cplse_hr, hspf_scratch_storage(87)), (s_cplse_min, hspf_scratch_storage(88)), &
         (s_cplse_ivl, hspf_scratch_storage(89)), (s_cplse_ivl1, hspf_scratch_storage(90)), &
         (s_cplse_pivlno, hspf_scratch_storage(91)), (s_cplse_bivlno, hspf_scratch_storage(92)), &
         (s_cplse_nxtmon, hspf_scratch_storage(93)), (s_cplse_spafp, hspf_scratch_storage(94)), &
         (s_cplse_spaknd, hspf_scratch_storage(95)), (s_cplse_spivl, hspf_scratch_storage(96)), &
         (s_cplse_spopno, hspf_scratch_storage(97)), (s_cplse_spout, hspf_scratch_storage(98)), &
         (s_cplse_spnund, hspf_scratch_storage(99)), (s_cplse_dumgen, hspf_scratch_storage(100)), &
         (s_cplse_dum1, hspf_scratch_storage(113)), (s_cplse_preca, hspf_scratch_storage(114)), &
         (s_cplse_dum2, hspf_scratch_storage(115)), (s_cplse_precfp, hspf_scratch_storage(116)), &
         (s_cplse_dum3, hspf_scratch_storage(117)), (s_cplse_snocov, hspf_scratch_storage(242)), &
         (s_cplse_dum4, hspf_scratch_storage(243)), (s_cplse_snocfp, hspf_scratch_storage(272)), &
         (s_cplse_dum5, hspf_scratch_storage(273)), (s_cplse_rainf, hspf_scratch_storage(313)), &
         (s_cplse_dum6, hspf_scratch_storage(314)), (s_cplse_rnffp, hspf_scratch_storage(319)), &
         (s_cplse_dum7, hspf_scratch_storage(320)), (s_cplse_csnofg, hspf_scratch_storage(368)), &
         (s_cplse_dum8, hspf_scratch_storage(369)), (s_cplse_ncanpy, hspf_scratch_storage(381)), &
         (s_cplse_dum9, hspf_scratch_storage(382)), (s_cplse_surs, hspf_scratch_storage(939)), &
         (s_cplse_dum10, hspf_scratch_storage(940)), (s_cplse_ssfp, hspf_scratch_storage(980)), &
         (s_cplse_dum11, hspf_scratch_storage(981)), (s_cplse_pwcf1, hspf_scratch_storage(992)), &
         (s_cplse_dum12, hspf_scratch_storage(1022)), (s_cplse_sofp, hspf_scratch_storage(1184)), &
         (s_cplse_dum13, hspf_scratch_storage(1185)), (s_cplse_sdif, hspf_scratch_storage(1226)), &
         (s_cplse_slsdfp, hspf_scratch_storage(1231)), (s_cplse_covmfp, hspf_scratch_storage(1232))&
         , &
         (s_cplse_crvfg, hspf_scratch_storage(1237)), (s_cplse_vsivfg, hspf_scratch_storage(1238)), &
         (s_cplse_sdopfg, hspf_scratch_storage(1239)), (s_cplse_smpf, hspf_scratch_storage(1240)), &
         (s_cplse_krer, hspf_scratch_storage(1241)), (s_cplse_jrer, hspf_scratch_storage(1242)), &
         (s_cplse_affix, hspf_scratch_storage(1243)), (s_cplse_kser, hspf_scratch_storage(1244)), &
         (s_cplse_jser, hspf_scratch_storage(1245)), (s_cplse_kger, hspf_scratch_storage(1246)), &
         (s_cplse_jger, hspf_scratch_storage(1247)), (s_cplse_coverm, hspf_scratch_storage(1248)), &
         (s_cplse_nvsim, hspf_scratch_storage(1308)), (s_cplse_drydfg, hspf_scratch_storage(1320)), &
         (s_cplse_dets, hspf_scratch_storage(1321)), (s_cplse_stcap, hspf_scratch_storage(1322)), &
         (s_cplse_cover, hspf_scratch_storage(1323)), (s_cplse_detsfp, hspf_scratch_storage(1328)), &
         (s_cplse_stcfp, hspf_scratch_storage(1329)), (s_cplse_covrfp, hspf_scratch_storage(1330)), &
         (s_cplse_sdcf1, hspf_scratch_storage(1331)), (s_cplse_sosed, hspf_scratch_storage(1341)), &
         (s_cplse_sdcf3, hspf_scratch_storage(1342)), (s_cplse_wsdfp, hspf_scratch_storage(1352)), &
         (s_cplse_csdfp, hspf_scratch_storage(1353)), (s_cplse_sosdfp, hspf_scratch_storage(1354)), &
         (s_cplse_detfp, hspf_scratch_storage(1355)), (s_cplse_nvsifp, hspf_scratch_storage(1356)), &
         (s_cplse_dumper, hspf_scratch_storage(1357))
   EQUIVALENCE &
         (s_cplsn_airtfg, hspf_scratch_storage(1)), (s_cplsn_snowfg, hspf_scratch_storage(2)), &
         (s_cplsn_pwatfg, hspf_scratch_storage(3)), (s_cplsn_sedfg, hspf_scratch_storage(4)), &
         (s_cplsn_pstfg, hspf_scratch_storage(5)), (s_cplsn_pwgfg, hspf_scratch_storage(6)), &
         (s_cplsn_pqalfg, hspf_scratch_storage(7)), (s_cplsn_mstlfg, hspf_scratch_storage(8)), &
         (s_cplsn_pestfg, hspf_scratch_storage(9)), (s_cplsn_nitrfg, hspf_scratch_storage(10)), &
         (s_cplsn_phosfg, hspf_scratch_storage(11)), (s_cplsn_tracfg, hspf_scratch_storage(12)), &
         (s_cplsn_agfg, hspf_scratch_storage(13)), (s_cplsn_pflag, hspf_scratch_storage(14)), &
         (s_cplsn_bflag, hspf_scratch_storage(26)), (s_cplsn_pivl, hspf_scratch_storage(38)), &
         (s_cplsn_bivl, hspf_scratch_storage(39)), (s_cplsn_pyrend, hspf_scratch_storage(40)), &
         (s_cplsn_byrend, hspf_scratch_storage(41)), (s_cplsn_perpfg, hspf_scratch_storage(42)), &
         (s_cplsn_perbfg, hspf_scratch_storage(43)), (s_cplsn_uunits, hspf_scratch_storage(44)), &
         (s_cplsn_iunits, hspf_scratch_storage(45)), (s_cplsn_ounits, hspf_scratch_storage(46)), &
         (s_cplsn_punit, hspf_scratch_storage(47)), (s_cplsn_bunit, hspf_scratch_storage(49)), &
         (s_cplsn_messu, hspf_scratch_storage(51)), (s_cplsn_msgfl, hspf_scratch_storage(52)), &
         (s_cplsn_lsno, hspf_scratch_storage(53)), (s_cplsn_lsid, hspf_scratch_storage(54)), &
         (s_cplsn_delt, hspf_scratch_storage(59)), (s_cplsn_delt60, hspf_scratch_storage(60)), &
         (s_cplsn_delt5, hspf_scratch_storage(61)), (s_cplsn_nday, hspf_scratch_storage(62)), &
         (s_cplsn_ndays, hspf_scratch_storage(74)), (s_cplsn_dumw, hspf_scratch_storage(75)), &
         (s_cplsn_hrfg, hspf_scratch_storage(77)), (s_cplsn_dayfg, hspf_scratch_storage(78)), &
         (s_cplsn_stfg, hspf_scratch_storage(79)), (s_cplsn_edayfg, hspf_scratch_storage(80)), &
         (s_cplsn_emonfg, hspf_scratch_storage(81)), (s_cplsn_epyrfg, hspf_scratch_storage(82)), &
         (s_cplsn_ebyrfg, hspf_scratch_storage(83)), (s_cplsn_yr, hspf_scratch_storage(84)), &
         (s_cplsn_mon, hspf_scratch_storage(85)), (s_cplsn_day, hspf_scratch_storage(86)), &
         (s_cplsn_hr, hspf_scratch_storage(87)), (s_cplsn_min, hspf_scratch_storage(88)), &
         (s_cplsn_ivl, hspf_scratch_storage(89)), (s_cplsn_ivl1, hspf_scratch_storage(90)), &
         (s_cplsn_pivlno, hspf_scratch_storage(91)), (s_cplsn_bivlno, hspf_scratch_storage(92)), &
         (s_cplsn_nxtmon, hspf_scratch_storage(93)), (s_cplsn_spafp, hspf_scratch_storage(94)), &
         (s_cplsn_spaknd, hspf_scratch_storage(95)), (s_cplsn_spivl, hspf_scratch_storage(96)), &
         (s_cplsn_spopno, hspf_scratch_storage(97)), (s_cplsn_spout, hspf_scratch_storage(98)), &
         (s_cplsn_spnund, hspf_scratch_storage(99)), (s_cplsn_dumgen, hspf_scratch_storage(100)), &
         (s_cplsn_dum1, hspf_scratch_storage(113)), (s_cplsn_precfp, hspf_scratch_storage(116)), &
         (s_cplsn_dum2, hspf_scratch_storage(117)), (s_cplsn_airtmp, hspf_scratch_storage(142)), &
         (s_cplsn_dum3, hspf_scratch_storage(143)), (s_cplsn_airtfp, hspf_scratch_storage(144)), &
         (s_cplsn_snif, hspf_scratch_storage(145)), (s_cplsn_dtmpg, hspf_scratch_storage(150)), &
         (s_cplsn_winmov, hspf_scratch_storage(151)), (s_cplsn_solrad, hspf_scratch_storage(152)), &
         (s_cplsn_dtgfp, hspf_scratch_storage(153)), (s_cplsn_winmfp, hspf_scratch_storage(154)), &
         (s_cplsn_solrfp, hspf_scratch_storage(155)), (s_cplsn_ccfp, hspf_scratch_storage(156)), &
         (s_cplsn_icefg, hspf_scratch_storage(157)), (s_cplsn_snopfg, hspf_scratch_storage(158)), &
         (s_cplsn_vkmfg, hspf_scratch_storage(159)), (s_cplsn_svp, hspf_scratch_storage(160)), &
         (s_cplsn_lat, hspf_scratch_storage(200)), (s_cplsn_melev, hspf_scratch_storage(201)), &
         (s_cplsn_shade, hspf_scratch_storage(202)), (s_cplsn_snowcf, hspf_scratch_storage(203)), &
         (s_cplsn_covind, hspf_scratch_storage(204)), (s_cplsn_kmelt, hspf_scratch_storage(205)), &
         (s_cplsn_tbase, hspf_scratch_storage(206)), (s_cplsn_rdcsn, hspf_scratch_storage(207)), &
         (s_cplsn_tsnow, hspf_scratch_storage(208)), (s_cplsn_snoevp, hspf_scratch_storage(209)), &
         (s_cplsn_ccfact, hspf_scratch_storage(210)), (s_cplsn_mwater, hspf_scratch_storage(211)), &
         (s_cplsn_mgmelt, hspf_scratch_storage(212)), (s_cplsn_kmeltm, hspf_scratch_storage(213)), &
         (s_cplsn_dryfg, hspf_scratch_storage(225)), (s_cplsn_iregfg, hspf_scratch_storage(226)), &
         (s_cplsn_snoffg, hspf_scratch_storage(227)), (s_cplsn_rainfg, hspf_scratch_storage(228)), &
         (s_cplsn_hr6fg, hspf_scratch_storage(229)), (s_cplsn_snwcnt, hspf_scratch_storage(230)), &
         (s_cplsn_snecnt, hspf_scratch_storage(231)), (s_cplsn_packf, hspf_scratch_storage(233)), &
         (s_cplsn_packw, hspf_scratch_storage(234)), (s_cplsn_packi, hspf_scratch_storage(235)), &
         (s_cplsn_pdepth, hspf_scratch_storage(236)), (s_cplsn_covinx, hspf_scratch_storage(237)), &
         (s_cplsn_neghts, hspf_scratch_storage(238)), (s_cplsn_xlnmlt, hspf_scratch_storage(239)), &
         (s_cplsn_rdenpf, hspf_scratch_storage(240)), (s_cplsn_skyclr, hspf_scratch_storage(241)), &
         (s_cplsn_snocov, hspf_scratch_storage(242)), (s_cplsn_dull, hspf_scratch_storage(243)), &
         (s_cplsn_albedo, hspf_scratch_storage(244)), (s_cplsn_paktmp, hspf_scratch_storage(245)), &
         (s_cplsn_dewtmp, hspf_scratch_storage(246)), (s_cplsn_snotmp, hspf_scratch_storage(247)), &
         (s_cplsn_snst4, hspf_scratch_storage(248)), (s_cplsn_rdnsn, hspf_scratch_storage(253)), &
         (s_cplsn_mneghs, hspf_scratch_storage(254)), (s_cplsn_packwc, hspf_scratch_storage(255)), &
         (s_cplsn_neght, hspf_scratch_storage(256)), (s_cplsn_gmeltr, hspf_scratch_storage(257)), &
         (s_cplsn_compct, hspf_scratch_storage(258)), (s_cplsn_snowep, hspf_scratch_storage(259)), &
         (s_cplsn_mostht, hspf_scratch_storage(260)), (s_cplsn_vap, hspf_scratch_storage(261)), &
         (s_cplsn_packfp, hspf_scratch_storage(262)), (s_cplsn_pffp, hspf_scratch_storage(263)), &
         (s_cplsn_pwfp, hspf_scratch_storage(264)), (s_cplsn_pifp, hspf_scratch_storage(265)), &
         (s_cplsn_pdepfp, hspf_scratch_storage(266)), (s_cplsn_covxfp, hspf_scratch_storage(267)), &
         (s_cplsn_nhtsfp, hspf_scratch_storage(268)), (s_cplsn_xlnmfp, hspf_scratch_storage(269)), &
         (s_cplsn_rdpffp, hspf_scratch_storage(270)), (s_cplsn_skycfp, hspf_scratch_storage(271)), &
         (s_cplsn_snocfp, hspf_scratch_storage(272)), (s_cplsn_dullfp, hspf_scratch_storage(273)), &
         (s_cplsn_albfp, hspf_scratch_storage(274)), (s_cplsn_paktfp, hspf_scratch_storage(275)), &
         (s_cplsn_dewtfp, hspf_scratch_storage(276)), (s_cplsn_snotfp, hspf_scratch_storage(277)), &
         (s_cplsn_sncf1, hspf_scratch_storage(278)), (s_cplsn_sncf2, hspf_scratch_storage(303)), &
         (s_cplsn_rainf, hspf_scratch_storage(313)), (s_cplsn_snffp, hspf_scratch_storage(314)), &
         (s_cplsn_prnfp, hspf_scratch_storage(315)), (s_cplsn_snefp, hspf_scratch_storage(316)), &
         (s_cplsn_wyfp, hspf_scratch_storage(317)), (s_cplsn_meltfp, hspf_scratch_storage(318)), &
         (s_cplsn_rnffp, hspf_scratch_storage(319)), (s_cplsn_dumper, hspf_scratch_storage(320))
   EQUIVALENCE &
         (s_cplst_airtfg, hspf_scratch_storage(1)), (s_cplst_snowfg, hspf_scratch_storage(2)), &
         (s_cplst_pwatfg, hspf_scratch_storage(3)), (s_cplst_sedfg, hspf_scratch_storage(4)), &
         (s_cplst_pstfg, hspf_scratch_storage(5)), (s_cplst_pwgfg, hspf_scratch_storage(6)), &
         (s_cplst_pqalfg, hspf_scratch_storage(7)), (s_cplst_mstlfg, hspf_scratch_storage(8)), &
         (s_cplst_pestfg, hspf_scratch_storage(9)), (s_cplst_nitrfg, hspf_scratch_storage(10)), &
         (s_cplst_phosfg, hspf_scratch_storage(11)), (s_cplst_tracfg, hspf_scratch_storage(12)), &
         (s_cplst_agfg, hspf_scratch_storage(13)), (s_cplst_pflag, hspf_scratch_storage(14)), &
         (s_cplst_bflag, hspf_scratch_storage(26)), (s_cplst_pivl, hspf_scratch_storage(38)), &
         (s_cplst_bivl, hspf_scratch_storage(39)), (s_cplst_pyrend, hspf_scratch_storage(40)), &
         (s_cplst_byrend, hspf_scratch_storage(41)), (s_cplst_perpfg, hspf_scratch_storage(42)), &
         (s_cplst_perbfg, hspf_scratch_storage(43)), (s_cplst_uunits, hspf_scratch_storage(44)), &
         (s_cplst_iunits, hspf_scratch_storage(45)), (s_cplst_ounits, hspf_scratch_storage(46)), &
         (s_cplst_punit, hspf_scratch_storage(47)), (s_cplst_bunit, hspf_scratch_storage(49)), &
         (s_cplst_messu, hspf_scratch_storage(51)), (s_cplst_msgfl, hspf_scratch_storage(52)), &
         (s_cplst_lsno, hspf_scratch_storage(53)), (s_cplst_lsid, hspf_scratch_storage(54)), &
         (s_cplst_delt, hspf_scratch_storage(59)), (s_cplst_delt60, hspf_scratch_storage(60)), &
         (s_cplst_delt5, hspf_scratch_storage(61)), (s_cplst_nday, hspf_scratch_storage(62)), &
         (s_cplst_ndays, hspf_scratch_storage(74)), (s_cplst_dumw, hspf_scratch_storage(75)), &
         (s_cplst_hrfg, hspf_scratch_storage(77)), (s_cplst_dayfg, hspf_scratch_storage(78)), &
         (s_cplst_stfg, hspf_scratch_storage(79)), (s_cplst_edayfg, hspf_scratch_storage(80)), &
         (s_cplst_emonfg, hspf_scratch_storage(81)), (s_cplst_epyrfg, hspf_scratch_storage(82)), &
         (s_cplst_ebyrfg, hspf_scratch_storage(83)), (s_cplst_yr, hspf_scratch_storage(84)), &
         (s_cplst_mon, hspf_scratch_storage(85)), (s_cplst_day, hspf_scratch_storage(86)), &
         (s_cplst_hr, hspf_scratch_storage(87)), (s_cplst_min, hspf_scratch_storage(88)), &
         (s_cplst_ivl, hspf_scratch_storage(89)), (s_cplst_ivl1, hspf_scratch_storage(90)), &
         (s_cplst_pivlno, hspf_scratch_storage(91)), (s_cplst_bivlno, hspf_scratch_storage(92)), &
         (s_cplst_nxtmon, hspf_scratch_storage(93)), (s_cplst_spafp, hspf_scratch_storage(94)), &
         (s_cplst_spaknd, hspf_scratch_storage(95)), (s_cplst_spivl, hspf_scratch_storage(96)), &
         (s_cplst_spopno, hspf_scratch_storage(97)), (s_cplst_spout, hspf_scratch_storage(98)), &
         (s_cplst_spnund, hspf_scratch_storage(99)), (s_cplst_dumgen, hspf_scratch_storage(100)), &
         (s_cplst_dum1, hspf_scratch_storage(113)), (s_cplst_airtmp, hspf_scratch_storage(142)), &
         (s_cplst_airts, hspf_scratch_storage(143)), (s_cplst_airtfp, hspf_scratch_storage(144)), &
         (s_cplst_dum2, hspf_scratch_storage(145)), (s_cplst_sltvfg, hspf_scratch_storage(1357)), &
         (s_cplst_ultvfg, hspf_scratch_storage(1358)), (s_cplst_lgtvfg, hspf_scratch_storage(1359))&
         , &
         (s_cplst_tsopfg, hspf_scratch_storage(1360)), (s_cplst_asltm, hspf_scratch_storage(1361)), &
         (s_cplst_bsltm, hspf_scratch_storage(1373)), (s_cplst_ultp1m, hspf_scratch_storage(1385)), &
         (s_cplst_ultp2m, hspf_scratch_storage(1397)), (s_cplst_lgtp1m, hspf_scratch_storage(1409))&
         , &
         (s_cplst_lgtp2m, hspf_scratch_storage(1421)), (s_cplst_airtc, hspf_scratch_storage(1433)), &
         (s_cplst_sltmp, hspf_scratch_storage(1434)), (s_cplst_ultmp, hspf_scratch_storage(1435)), &
         (s_cplst_lgtmp, hspf_scratch_storage(1436)), (s_cplst_airtcs, hspf_scratch_storage(1437)), &
         (s_cplst_aslt, hspf_scratch_storage(1438)), (s_cplst_bslt, hspf_scratch_storage(1439)), &
         (s_cplst_ultp1, hspf_scratch_storage(1440)), (s_cplst_ultp2, hspf_scratch_storage(1441)), &
         (s_cplst_lgtp1, hspf_scratch_storage(1442)), (s_cplst_lgtp2, hspf_scratch_storage(1443)), &
         (s_cplst_airtcx, hspf_scratch_storage(1444)), (s_cplst_sltfp, hspf_scratch_storage(1445)), &
         (s_cplst_ultfp, hspf_scratch_storage(1446)), (s_cplst_lgtfp, hspf_scratch_storage(1447)), &
         (s_cplst_dumper, hspf_scratch_storage(1448))
   EQUIVALENCE &
         (s_cpltg_plotfl, hspf_scratch_storage(1)), (s_cpltg_npt, hspf_scratch_storage(2)), &
         (s_cpltg_nmn, hspf_scratch_storage(3)), (s_cpltg_lablfg, hspf_scratch_storage(4)), &
         (s_cpltg_pyrend, hspf_scratch_storage(5)), (s_cpltg_ncurv, hspf_scratch_storage(6)), &
         (s_cpltg_typefg, hspf_scratch_storage(7)), (s_cpltg_messu, hspf_scratch_storage(8)), &
         (s_cpltg_msgfl, hspf_scratch_storage(9)), (s_cpltg_pltno, hspf_scratch_storage(10)), &
         (s_cpltg_spafp, hspf_scratch_storage(11)), (s_cpltg_spaknd, hspf_scratch_storage(12)), &
         (s_cpltg_spivl, hspf_scratch_storage(13)), (s_cpltg_spopno, hspf_scratch_storage(14)), &
         (s_cpltg_spout, hspf_scratch_storage(15)), (s_cpltg_spnund, hspf_scratch_storage(16)), &
         (s_cpltg_duma, hspf_scratch_storage(17)), (s_cpltg_uunits, hspf_scratch_storage(29)), &
         (s_cpltg_title, hspf_scratch_storage(30)), (s_cpltg_ylabl, hspf_scratch_storage(40)), &
         (s_cpltg_ymin, hspf_scratch_storage(45)), (s_cpltg_ymax, hspf_scratch_storage(46)), &
         (s_cpltg_ivlin, hspf_scratch_storage(47)), (s_cpltg_thresh, hspf_scratch_storage(48)), &
         (s_cpltg_cuvdat, hspf_scratch_storage(49)), (s_cpltg_delt, hspf_scratch_storage(940)), &
         (s_cpltg_nday, hspf_scratch_storage(941)), (s_cpltg_pivl, hspf_scratch_storage(953)), &
         (s_cpltg_val, hspf_scratch_storage(954)), (s_cpltg_yr, hspf_scratch_storage(1053)), &
         (s_cpltg_mon, hspf_scratch_storage(1054)), (s_cpltg_day, hspf_scratch_storage(1055)), &
         (s_cpltg_hr, hspf_scratch_storage(1056)), (s_cpltg_min, hspf_scratch_storage(1057)), &
         (s_cpltg_ivl, hspf_scratch_storage(1058)), (s_cpltg_ivl1, hspf_scratch_storage(1059)), &
         (s_cpltg_ndays, hspf_scratch_storage(1060)), (s_cpltg_pivlno, hspf_scratch_storage(1061)), &
         (s_cpltg_stfg, hspf_scratch_storage(1062)), (s_cpltg_pltflg, hspf_scratch_storage(1063)), &
         (s_cpltg_ptfp, hspf_scratch_storage(1064)), (s_cpltg_mnfp, hspf_scratch_storage(1084)), &
         (s_cpltg_pivltm, hspf_scratch_storage(1183)), (s_cpltg_currec, hspf_scratch_storage(1184))&
         , &
         (s_cpltg_dumplt, hspf_scratch_storage(1185))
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
   EQUIVALENCE &
         (s_crept_title, hspf_scratch_storage(1)), (s_crept_reptfl, hspf_scratch_storage(16)), &
         (s_crept_ncon, hspf_scratch_storage(17)), (s_crept_nsrc, hspf_scratch_storage(18)), &
         (s_crept_formfg, hspf_scratch_storage(19)), (s_crept_cwid, hspf_scratch_storage(20)), &
         (s_crept_pwid, hspf_scratch_storage(21)), (s_crept_plin, hspf_scratch_storage(22)), &
         (s_crept_pcode, hspf_scratch_storage(23)), (s_crept_pyrend, hspf_scratch_storage(24)), &
         (s_crept_reptno, hspf_scratch_storage(25)), (s_crept_msgfl, hspf_scratch_storage(26)), &
         (s_crept_messu, hspf_scratch_storage(27)), (s_crept_ndays, hspf_scratch_storage(28)), &
         (s_crept_uunits, hspf_scratch_storage(29)), (s_crept_nday, hspf_scratch_storage(30)), &
         (s_crept_sdate, hspf_scratch_storage(42)), (s_crept_trnkwd, hspf_scratch_storage(47)), &
         (s_crept_srched, hspf_scratch_storage(54)), (s_crept_srctrc, hspf_scratch_storage(59)), &
         (s_crept_timhed, hspf_scratch_storage(60)), (s_crept_timtrc, hspf_scratch_storage(65)), &
         (s_crept_sttrfg, hspf_scratch_storage(66)), (s_crept_srcid, hspf_scratch_storage(67)), &
         (s_crept_conid, hspf_scratch_storage(562)), (s_crept_trncod, hspf_scratch_storage(812)), &
         (s_crept_sdig, hspf_scratch_storage(862)), (s_crept_decpla, hspf_scratch_storage(912)), &
         (s_crept_delt, hspf_scratch_storage(962)), (s_crept_yr, hspf_scratch_storage(963)), &
         (s_crept_mon, hspf_scratch_storage(964)), (s_crept_day, hspf_scratch_storage(965)), &
         (s_crept_hr, hspf_scratch_storage(966)), (s_crept_min, hspf_scratch_storage(967)), &
         (s_crept_ivl, hspf_scratch_storage(968)), (s_crept_ivl1, hspf_scratch_storage(969)), &
         (s_crept_pivlno, hspf_scratch_storage(970)), (s_crept_edayfg, hspf_scratch_storage(971)), &
         (s_crept_emonfg, hspf_scratch_storage(972)), (s_crept_epyrfg, hspf_scratch_storage(973)), &
         (s_crept_curtim, hspf_scratch_storage(974)), (s_crept_mtim, hspf_scratch_storage(975)), &
         (s_crept_timlab, hspf_scratch_storage(976)), (s_crept_accum, hspf_scratch_storage(2476)), &
         (s_crept_ifp, hspf_scratch_storage(12476)), (s_crept_dumrep, hspf_scratch_storage(17426))
   EQUIVALENCE &
         (s_crhac_hydrfg, hspf_scratch_storage(1)), (s_crhac_adfg, hspf_scratch_storage(2)), &
         (s_crhac_consfg, hspf_scratch_storage(3)), (s_crhac_htfg, hspf_scratch_storage(4)), &
         (s_crhac_sedfg, hspf_scratch_storage(5)), (s_crhac_gqfg, hspf_scratch_storage(6)), &
         (s_crhac_oxfg, hspf_scratch_storage(7)), (s_crhac_nutfg, hspf_scratch_storage(8)), &
         (s_crhac_plkfg, hspf_scratch_storage(9)), (s_crhac_phfg, hspf_scratch_storage(10)), &
         (s_crhac_acidfg, hspf_scratch_storage(11)), (s_crhac_dumz, hspf_scratch_storage(12)), &
         (s_crhac_pflag, hspf_scratch_storage(14)), (s_crhac_bflag, hspf_scratch_storage(25)), &
         (s_crhac_dumy, hspf_scratch_storage(36)), (s_crhac_pivl, hspf_scratch_storage(37)), &
         (s_crhac_bivl, hspf_scratch_storage(38)), (s_crhac_pyrend, hspf_scratch_storage(39)), &
         (s_crhac_byrend, hspf_scratch_storage(40)), (s_crhac_rchpfg, hspf_scratch_storage(41)), &
         (s_crhac_rchbfg, hspf_scratch_storage(42)), (s_crhac_uunits, hspf_scratch_storage(43)), &
         (s_crhac_iunits, hspf_scratch_storage(44)), (s_crhac_ounits, hspf_scratch_storage(45)), &
         (s_crhac_punit, hspf_scratch_storage(46)), (s_crhac_bunit, hspf_scratch_storage(48)), &
         (s_crhac_messu, hspf_scratch_storage(50)), (s_crhac_msgfl, hspf_scratch_storage(51)), &
         (s_crhac_rchno, hspf_scratch_storage(52)), (s_crhac_rchid, hspf_scratch_storage(53)), &
         (s_crhac_delt, hspf_scratch_storage(58)), (s_crhac_delt60, hspf_scratch_storage(59)), &
         (s_crhac_delts, hspf_scratch_storage(60)), (s_crhac_nday, hspf_scratch_storage(61)), &
         (s_crhac_ndays, hspf_scratch_storage(73)), (s_crhac_lkfg, hspf_scratch_storage(74)), &
         (s_crhac_nexits, hspf_scratch_storage(75)), (s_crhac_hrfg, hspf_scratch_storage(76)), &
         (s_crhac_dayfg, hspf_scratch_storage(77)), (s_crhac_stfg, hspf_scratch_storage(78)), &
         (s_crhac_edayfg, hspf_scratch_storage(79)), (s_crhac_emonfg, hspf_scratch_storage(80)), &
         (s_crhac_epyrfg, hspf_scratch_storage(81)), (s_crhac_ebyrfg, hspf_scratch_storage(82)), &
         (s_crhac_yr, hspf_scratch_storage(83)), (s_crhac_mon, hspf_scratch_storage(84)), &
         (s_crhac_day, hspf_scratch_storage(85)), (s_crhac_hr, hspf_scratch_storage(86)), &
         (s_crhac_min, hspf_scratch_storage(87)), (s_crhac_ivl, hspf_scratch_storage(88)), &
         (s_crhac_ivl1, hspf_scratch_storage(89)), (s_crhac_pivlno, hspf_scratch_storage(90)), &
         (s_crhac_bivlno, hspf_scratch_storage(91)), (s_crhac_nxtmon, hspf_scratch_storage(92)), &
         (s_crhac_spafp, hspf_scratch_storage(93)), (s_crhac_spaknd, hspf_scratch_storage(94)), &
         (s_crhac_spivl, hspf_scratch_storage(95)), (s_crhac_spopno, hspf_scratch_storage(96)), &
         (s_crhac_spout, hspf_scratch_storage(97)), (s_crhac_spnund, hspf_scratch_storage(98)), &
         (s_crhac_dumgen, hspf_scratch_storage(99)), (s_crhac_dum1, hspf_scratch_storage(112)), &
         (s_crhac_vol, hspf_scratch_storage(3877)), (s_crhac_vols, hspf_scratch_storage(3879)), &
         (s_crhac_dum2, hspf_scratch_storage(3881)), (s_crhac_avdep, hspf_scratch_storage(4593)), &
         (s_crhac_dum3, hspf_scratch_storage(4594)), (s_crhac_volfp, hspf_scratch_storage(4704)), &
         (s_crhac_dum4, hspf_scratch_storage(4705)), (s_crhac_avdfp, hspf_scratch_storage(5307)), &
         (s_crhac_dum5, hspf_scratch_storage(5308)), (s_crhac_srovol, hspf_scratch_storage(13396)), &
         (s_crhac_erovol, hspf_scratch_storage(13397)), (s_crhac_sovol, hspf_scratch_storage(13398)&
         ), &
         (s_crhac_eovol, hspf_scratch_storage(13403)), (s_crhac_dum6, hspf_scratch_storage(13408)), &
         (s_crhac_ncons, hspf_scratch_storage(13498)), (s_crhac_dum7, hspf_scratch_storage(13499)), &
         (s_crhac_con, hspf_scratch_storage(13869)), (s_crhac_dum8, hspf_scratch_storage(13889)), &
         (s_crhac_cnfp, hspf_scratch_storage(13989)), (s_crhac_dum9, hspf_scratch_storage(13999)), &
         (s_crhac_cfpres, hspf_scratch_storage(14552)), (s_crhac_dum10, hspf_scratch_storage(14553)&
         ), &
         (s_crhac_tw, hspf_scratch_storage(14783)), (s_crhac_dum11, hspf_scratch_storage(14784)), &
         (s_crhac_twfp, hspf_scratch_storage(14785)), (s_crhac_dum12, hspf_scratch_storage(14786)), &
         (s_crhac_rsed, hspf_scratch_storage(14967)), (s_crhac_ssed, hspf_scratch_storage(14977)), &
         (s_crhac_dum13, hspf_scratch_storage(14981)), (s_crhac_ssedfp, hspf_scratch_storage(14995)&
         ), &
         (s_crhac_dum14, hspf_scratch_storage(14999)), (s_crhac_sdcf1, hspf_scratch_storage(15003))&
         , &
         (s_crhac_sdcf2, hspf_scratch_storage(15023)), (s_crhac_dum15, hspf_scratch_storage(15043))&
         , &
         (s_crhac_sdcf3, hspf_scratch_storage(15051)), (s_crhac_dum16, hspf_scratch_storage(15151))&
         , &
         (s_crhac_gqif1, hspf_scratch_storage(15171)), (s_crhac_gqif2, hspf_scratch_storage(15206))&
         , &
         (s_crhac_tiqal, hspf_scratch_storage(15346)), (s_crhac_phval, hspf_scratch_storage(15353))&
         , &
         (s_crhac_roc, hspf_scratch_storage(15354)), (s_crhac_bio, hspf_scratch_storage(15355)), &
         (s_crhac_gqif1x, hspf_scratch_storage(15362)), &
         (s_crhac_rcdqfp, hspf_scratch_storage(15369)), &
         (s_crhac_gqif2x, hspf_scratch_storage(15376)), &
         (s_crhac_rcsqfp, hspf_scratch_storage(15397)), &
         (s_crhac_tiqalx, hspf_scratch_storage(15425)), &
         (s_crhac_phvfp, hspf_scratch_storage(15432)), &
         (s_crhac_rocfp, hspf_scratch_storage(15433)), &
         (s_crhac_biofp, hspf_scratch_storage(15434)), &
         (s_crhac_gqaffp, hspf_scratch_storage(15441)), &
         (s_crhac_gqacfp, hspf_scratch_storage(15448)), &
         (s_crhac_ngqual, hspf_scratch_storage(15455)), &
         (s_crhac_tempfg, hspf_scratch_storage(15456)), &
         (s_crhac_phflag, hspf_scratch_storage(15457)), &
         (s_crhac_roxfg, hspf_scratch_storage(15458)), &
         (s_crhac_cldfg, hspf_scratch_storage(15459)), (s_crhac_sdfg, hspf_scratch_storage(15460)), &
         (s_crhac_phytfg, hspf_scratch_storage(15461)), (s_crhac_lat, hspf_scratch_storage(15462)), &
         (s_crhac_gqadfg, hspf_scratch_storage(15463)), &
         (s_crhac_gqpm2, hspf_scratch_storage(15477)), &
         (s_crhac_daugfg, hspf_scratch_storage(15526)), &
         (s_crhac_gdaufg, hspf_scratch_storage(15533)), &
         (s_crhac_qalfg, hspf_scratch_storage(15539)), &
         (s_crhac_qalgfg, hspf_scratch_storage(15588)), &
         (s_crhac_gqalfg, hspf_scratch_storage(15595)), &
         (s_crhac_ngq3, hspf_scratch_storage(15602)), &
         (s_crhac_gqid, hspf_scratch_storage(15603)), &
         (s_crhac_qtyid, hspf_scratch_storage(15638)), &
         (s_crhac_concid, hspf_scratch_storage(15652)), &
         (s_crhac_conv, hspf_scratch_storage(15659)), &
         (s_crhac_cinv, hspf_scratch_storage(15666)), &
         (s_crhac_gqafxm, hspf_scratch_storage(15673)), &
         (s_crhac_gqacnm, hspf_scratch_storage(15757)), &
         (s_crhac_tempm, hspf_scratch_storage(15841)), &
         (s_crhac_phvalm, hspf_scratch_storage(15853)), &
         (s_crhac_hydpm, hspf_scratch_storage(15865)), &
         (s_crhac_rocm, hspf_scratch_storage(15893)), &
         (s_crhac_roxpm, hspf_scratch_storage(15905)), &
         (s_crhac_sdcncm, hspf_scratch_storage(15919)), &
         (s_crhac_phym, hspf_scratch_storage(15931)), &
         (s_crhac_cldm, hspf_scratch_storage(15943)), (s_crhac_alph, hspf_scratch_storage(15955)), &
         (s_crhac_gamm, hspf_scratch_storage(15973)), (s_crhac_del, hspf_scratch_storage(15991)), &
         (s_crhac_lit, hspf_scratch_storage(16009)), (s_crhac_photpm, hspf_scratch_storage(16081)), &
         (s_crhac_fact1, hspf_scratch_storage(16221)), (s_crhac_kcld, hspf_scratch_storage(16222)), &
         (s_crhac_cfgas, hspf_scratch_storage(16240)), (s_crhac_biom, hspf_scratch_storage(16247)), &
         (s_crhac_biopm, hspf_scratch_storage(16331)), &
         (s_crhac_genpm, hspf_scratch_storage(16345)), &
         (s_crhac_c, hspf_scratch_storage(16359)), (s_crhac_adpm, hspf_scratch_storage(16653)), &
         (s_crhac_addcpm, hspf_scratch_storage(16779)), &
         (s_crhac_litfg, hspf_scratch_storage(16807)), &
         (s_crhac_lset, hspf_scratch_storage(16808)), &
         (s_crhac_gqecnt, hspf_scratch_storage(16809)), &
         (s_crhac_gqwcnt, hspf_scratch_storage(16817)), &
         (s_crhac_twat, hspf_scratch_storage(16824)), &
         (s_crhac_phy, hspf_scratch_storage(16825)), (s_crhac_sdcnc, hspf_scratch_storage(16826)), &
         (s_crhac_cld, hspf_scratch_storage(16827)), (s_crhac_dqal, hspf_scratch_storage(16828)), &
         (s_crhac_sqal, hspf_scratch_storage(16835)), (s_crhac_rdqal, hspf_scratch_storage(16877)), &
         (s_crhac_rsqal, hspf_scratch_storage(16884)), &
         (s_crhac_rrqal, hspf_scratch_storage(16968)), &
         (s_crhac_gqst, hspf_scratch_storage(16975)), (s_crhac_dqfp, hspf_scratch_storage(17045)), &
         (s_crhac_sqfp, hspf_scratch_storage(17052)), (s_crhac_rdfp, hspf_scratch_storage(17094)), &
         (s_crhac_rsfp, hspf_scratch_storage(17101)), (s_crhac_rrfp, hspf_scratch_storage(17185)), &
         (s_crhac_gqcf1, hspf_scratch_storage(17192)), &
         (s_crhac_gqcf2, hspf_scratch_storage(17227)), &
         (s_crhac_gqcf3, hspf_scratch_storage(17472)), &
         (s_crhac_gqcf4, hspf_scratch_storage(17507)), &
         (s_crhac_gqcf5, hspf_scratch_storage(17647)), &
         (s_crhac_troqal, hspf_scratch_storage(17787)), &
         (s_crhac_gqcf6, hspf_scratch_storage(17794)), &
         (s_crhac_gqcf7, hspf_scratch_storage(18039)), &
         (s_crhac_gqcf8, hspf_scratch_storage(18284)), &
         (s_crhac_gqcf9, hspf_scratch_storage(18459)), &
         (s_crhac_tosqal, hspf_scratch_storage(18984)), &
         (s_crhac_toqal, hspf_scratch_storage(19019)), &
         (s_crhac_gqcf10, hspf_scratch_storage(19054)), &
         (s_crhac_gqcf11, hspf_scratch_storage(19089)), &
         (s_crhac_gqadep, hspf_scratch_storage(19124)), &
         (s_crhac_pdfp, hspf_scratch_storage(19131)), &
         (s_crhac_ddfp, hspf_scratch_storage(19138)), (s_crhac_rodfp, hspf_scratch_storage(19187)), &
         (s_crhac_dsfp, hspf_scratch_storage(19194)), (s_crhac_rosfp, hspf_scratch_storage(19222)), &
         (s_crhac_troqfp, hspf_scratch_storage(19250)), &
         (s_crhac_sqdfp, hspf_scratch_storage(19257)), &
         (s_crhac_adfp, hspf_scratch_storage(19306)), (s_crhac_odfp, hspf_scratch_storage(19355)), &
         (s_crhac_osfp, hspf_scratch_storage(19390)), (s_crhac_tosfp, hspf_scratch_storage(19495)), &
         (s_crhac_toqfp, hspf_scratch_storage(19530)), (s_crhac_gqaddx, hspf_scratch_storage(19565)&
         ), &
         (s_crhac_gqadwx, hspf_scratch_storage(19572)), &
         (s_crhac_gqadpx, hspf_scratch_storage(19579)), &
         (s_crhac_dum17, hspf_scratch_storage(19586)), (s_crhac_acflag, hspf_scratch_storage(22031)&
         ), &
         (s_crhac_acparm, hspf_scratch_storage(22045)), &
         (s_crhac_numchm, hspf_scratch_storage(22052)), &
         (s_crhac_numcon, hspf_scratch_storage(22053)), &
         (s_crhac_numgql, hspf_scratch_storage(22054)), &
         (s_crhac_acname, hspf_scratch_storage(22055)), &
         (s_crhac_acecnt, hspf_scratch_storage(22076)), &
         (s_crhac_acwcnt, hspf_scratch_storage(22086)), &
         (s_crhac_acconc, hspf_scratch_storage(22091)), &
         (s_crhac_accnfp, hspf_scratch_storage(22098)), &
         (s_crhac_acstor, hspf_scratch_storage(22105)), &
         (s_crhac_acstfp, hspf_scratch_storage(22140)), &
         (s_crhac_acinfl, hspf_scratch_storage(22147)), &
         (s_crhac_acinfp, hspf_scratch_storage(22182)), &
         (s_crhac_rcacix, hspf_scratch_storage(22189)), &
         (s_crhac_acflx1, hspf_scratch_storage(22196)), &
         (s_crhac_acf1fp, hspf_scratch_storage(22231)), &
         (s_crhac_acflx2, hspf_scratch_storage(22238)), &
         (s_crhac_acf2fp, hspf_scratch_storage(22413)), &
         (s_crhac_acflxc, hspf_scratch_storage(22448)), &
         (s_crhac_acfcfp, hspf_scratch_storage(22498)), &
         (s_crhac_acflxg, hspf_scratch_storage(22508)), &
         (s_crhac_acfgfp, hspf_scratch_storage(22543)), &
         (s_crhac_acflx3, hspf_scratch_storage(22550)), &
         (s_crhac_acph, hspf_scratch_storage(22585)), &
         (s_crhac_acphfp, hspf_scratch_storage(22586)), &
         (s_crhac_acconv, hspf_scratch_storage(22587)), &
         (s_crhac_dumrch, hspf_scratch_storage(22594))
   EQUIVALENCE &
         (s_crhad_hydrfg, hspf_scratch_storage(1)), (s_crhad_adfg, hspf_scratch_storage(2)), &
         (s_crhad_consfg, hspf_scratch_storage(3)), (s_crhad_htfg, hspf_scratch_storage(4)), &
         (s_crhad_sedfg, hspf_scratch_storage(5)), (s_crhad_gqfg, hspf_scratch_storage(6)), &
         (s_crhad_oxfg, hspf_scratch_storage(7)), (s_crhad_nutfg, hspf_scratch_storage(8)), &
         (s_crhad_plkfg, hspf_scratch_storage(9)), (s_crhad_phfg, hspf_scratch_storage(10)), &
         (s_crhad_acidfg, hspf_scratch_storage(11)), (s_crhad_dumz, hspf_scratch_storage(12)), &
         (s_crhad_pflag, hspf_scratch_storage(14)), (s_crhad_bflag, hspf_scratch_storage(25)), &
         (s_crhad_dumy, hspf_scratch_storage(36)), (s_crhad_pivl, hspf_scratch_storage(37)), &
         (s_crhad_bivl, hspf_scratch_storage(38)), (s_crhad_pyrend, hspf_scratch_storage(39)), &
         (s_crhad_byrend, hspf_scratch_storage(40)), (s_crhad_rchpfg, hspf_scratch_storage(41)), &
         (s_crhad_rchbfg, hspf_scratch_storage(42)), (s_crhad_uunits, hspf_scratch_storage(43)), &
         (s_crhad_iunits, hspf_scratch_storage(44)), (s_crhad_ounits, hspf_scratch_storage(45)), &
         (s_crhad_punit, hspf_scratch_storage(46)), (s_crhad_bunit, hspf_scratch_storage(48)), &
         (s_crhad_messu, hspf_scratch_storage(50)), (s_crhad_msgfl, hspf_scratch_storage(51)), &
         (s_crhad_rchno, hspf_scratch_storage(52)), (s_crhad_rchid, hspf_scratch_storage(53)), &
         (s_crhad_delt, hspf_scratch_storage(58)), (s_crhad_delt60, hspf_scratch_storage(59)), &
         (s_crhad_delts, hspf_scratch_storage(60)), (s_crhad_nday, hspf_scratch_storage(61)), &
         (s_crhad_ndays, hspf_scratch_storage(73)), (s_crhad_lkfg, hspf_scratch_storage(74)), &
         (s_crhad_nexits, hspf_scratch_storage(75)), (s_crhad_hrfg, hspf_scratch_storage(76)), &
         (s_crhad_dayfg, hspf_scratch_storage(77)), (s_crhad_stfg, hspf_scratch_storage(78)), &
         (s_crhad_edayfg, hspf_scratch_storage(79)), (s_crhad_emonfg, hspf_scratch_storage(80)), &
         (s_crhad_epyrfg, hspf_scratch_storage(81)), (s_crhad_ebyrfg, hspf_scratch_storage(82)), &
         (s_crhad_yr, hspf_scratch_storage(83)), (s_crhad_mon, hspf_scratch_storage(84)), &
         (s_crhad_day, hspf_scratch_storage(85)), (s_crhad_hr, hspf_scratch_storage(86)), &
         (s_crhad_min, hspf_scratch_storage(87)), (s_crhad_ivl, hspf_scratch_storage(88)), &
         (s_crhad_ivl1, hspf_scratch_storage(89)), (s_crhad_pivlno, hspf_scratch_storage(90)), &
         (s_crhad_bivlno, hspf_scratch_storage(91)), (s_crhad_nxtmon, hspf_scratch_storage(92)), &
         (s_crhad_spafp, hspf_scratch_storage(93)), (s_crhad_spaknd, hspf_scratch_storage(94)), &
         (s_crhad_spivl, hspf_scratch_storage(95)), (s_crhad_spopno, hspf_scratch_storage(96)), &
         (s_crhad_spout, hspf_scratch_storage(97)), (s_crhad_spnund, hspf_scratch_storage(98)), &
         (s_crhad_dumgen, hspf_scratch_storage(99)), (s_crhad_dum1, hspf_scratch_storage(112)), &
         (s_crhad_prec, hspf_scratch_storage(617)), (s_crhad_dum2, hspf_scratch_storage(618)), &
         (s_crhad_precfp, hspf_scratch_storage(825)), (s_crhad_dum3, hspf_scratch_storage(826)), &
         (s_crhad_ks, hspf_scratch_storage(2841)), (s_crhad_dum4, hspf_scratch_storage(2842)), &
         (s_crhad_vol, hspf_scratch_storage(3877)), (s_crhad_vols, hspf_scratch_storage(3879)), &
         (s_crhad_dum5, hspf_scratch_storage(3881)), (s_crhad_ro, hspf_scratch_storage(4601)), &
         (s_crhad_ros, hspf_scratch_storage(4602)), (s_crhad_dum6, hspf_scratch_storage(4603)), &
         (s_crhad_volfp, hspf_scratch_storage(4704)), (s_crhad_dum7, hspf_scratch_storage(4705)), &
         (s_crhad_o, hspf_scratch_storage(5416)), (s_crhad_os, hspf_scratch_storage(5421)), &
         (s_crhad_dum8, hspf_scratch_storage(5426)), (s_crhad_ofp, hspf_scratch_storage(5926)), &
         (s_crhad_dum9, hspf_scratch_storage(5931)), (s_crhad_crrat, hspf_scratch_storage(13395)), &
         (s_crhad_srovol, hspf_scratch_storage(13396)), &
         (s_crhad_erovol, hspf_scratch_storage(13397)), &
         (s_crhad_sovol, hspf_scratch_storage(13398)), &
         (s_crhad_eovol, hspf_scratch_storage(13403)), &
         (s_crhad_dumrch, hspf_scratch_storage(13408))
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
   EQUIVALENCE &
         (s_crhge_hydrfg, hspf_scratch_storage(1)), (s_crhge_adfg, hspf_scratch_storage(2)), &
         (s_crhge_consfg, hspf_scratch_storage(3)), (s_crhge_htfg, hspf_scratch_storage(4)), &
         (s_crhge_sedfg, hspf_scratch_storage(5)), (s_crhge_gqfg, hspf_scratch_storage(6)), &
         (s_crhge_oxfg, hspf_scratch_storage(7)), (s_crhge_nutfg, hspf_scratch_storage(8)), &
         (s_crhge_plkfg, hspf_scratch_storage(9)), (s_crhge_phfg, hspf_scratch_storage(10)), &
         (s_crhge_acidfg, hspf_scratch_storage(11)), (s_crhge_dumz, hspf_scratch_storage(12)), &
         (s_crhge_pflag, hspf_scratch_storage(14)), (s_crhge_bflag, hspf_scratch_storage(25)), &
         (s_crhge_dumy, hspf_scratch_storage(36)), (s_crhge_pivl, hspf_scratch_storage(37)), &
         (s_crhge_bivl, hspf_scratch_storage(38)), (s_crhge_pyrend, hspf_scratch_storage(39)), &
         (s_crhge_byrend, hspf_scratch_storage(40)), (s_crhge_rchpfg, hspf_scratch_storage(41)), &
         (s_crhge_rchbfg, hspf_scratch_storage(42)), (s_crhge_uunits, hspf_scratch_storage(43)), &
         (s_crhge_iunits, hspf_scratch_storage(44)), (s_crhge_ounits, hspf_scratch_storage(45)), &
         (s_crhge_punit, hspf_scratch_storage(46)), (s_crhge_bunit, hspf_scratch_storage(48)), &
         (s_crhge_messu, hspf_scratch_storage(50)), (s_crhge_msgfl, hspf_scratch_storage(51)), &
         (s_crhge_rchno, hspf_scratch_storage(52)), (s_crhge_rchid, hspf_scratch_storage(53)), &
         (s_crhge_delt, hspf_scratch_storage(58)), (s_crhge_delt60, hspf_scratch_storage(59)), &
         (s_crhge_delts, hspf_scratch_storage(60)), (s_crhge_nday, hspf_scratch_storage(61)), &
         (s_crhge_ndays, hspf_scratch_storage(73)), (s_crhge_lkfg, hspf_scratch_storage(74)), &
         (s_crhge_nexits, hspf_scratch_storage(75)), (s_crhge_hrfg, hspf_scratch_storage(76)), &
         (s_crhge_dayfg, hspf_scratch_storage(77)), (s_crhge_stfg, hspf_scratch_storage(78)), &
         (s_crhge_edayfg, hspf_scratch_storage(79)), (s_crhge_emonfg, hspf_scratch_storage(80)), &
         (s_crhge_epyrfg, hspf_scratch_storage(81)), (s_crhge_ebyrfg, hspf_scratch_storage(82)), &
         (s_crhge_yr, hspf_scratch_storage(83)), (s_crhge_mon, hspf_scratch_storage(84)), &
         (s_crhge_day, hspf_scratch_storage(85)), (s_crhge_hr, hspf_scratch_storage(86)), &
         (s_crhge_min, hspf_scratch_storage(87)), (s_crhge_ivl, hspf_scratch_storage(88)), &
         (s_crhge_ivl1, hspf_scratch_storage(89)), (s_crhge_pivlno, hspf_scratch_storage(90)), &
         (s_crhge_bivlno, hspf_scratch_storage(91)), (s_crhge_nxtmon, hspf_scratch_storage(92)), &
         (s_crhge_spafp, hspf_scratch_storage(93)), (s_crhge_spaknd, hspf_scratch_storage(94)), &
         (s_crhge_spivl, hspf_scratch_storage(95)), (s_crhge_spopno, hspf_scratch_storage(96)), &
         (s_crhge_spout, hspf_scratch_storage(97)), (s_crhge_spnund, hspf_scratch_storage(98)), &
         (s_crhge_dumgen, hspf_scratch_storage(99)), (s_crhge_dumrch, hspf_scratch_storage(112))
   EQUIVALENCE &
         (s_crhgq_hydrfg, hspf_scratch_storage(1)), (s_crhgq_adfg, hspf_scratch_storage(2)), &
         (s_crhgq_consfg, hspf_scratch_storage(3)), (s_crhgq_htfg, hspf_scratch_storage(4)), &
         (s_crhgq_sedfg, hspf_scratch_storage(5)), (s_crhgq_gqfg, hspf_scratch_storage(6)), &
         (s_crhgq_oxfg, hspf_scratch_storage(7)), (s_crhgq_nutfg, hspf_scratch_storage(8)), &
         (s_crhgq_plkfg, hspf_scratch_storage(9)), (s_crhgq_phfg, hspf_scratch_storage(10)), &
         (s_crhgq_acidfg, hspf_scratch_storage(11)), (s_crhgq_dumz, hspf_scratch_storage(12)), &
         (s_crhgq_pflag, hspf_scratch_storage(14)), (s_crhgq_bflag, hspf_scratch_storage(25)), &
         (s_crhgq_dumy, hspf_scratch_storage(36)), (s_crhgq_pivl, hspf_scratch_storage(37)), &
         (s_crhgq_bivl, hspf_scratch_storage(38)), (s_crhgq_pyrend, hspf_scratch_storage(39)), &
         (s_crhgq_byrend, hspf_scratch_storage(40)), (s_crhgq_rchpfg, hspf_scratch_storage(41)), &
         (s_crhgq_rchbfg, hspf_scratch_storage(42)), (s_crhgq_uunits, hspf_scratch_storage(43)), &
         (s_crhgq_iunits, hspf_scratch_storage(44)), (s_crhgq_ounits, hspf_scratch_storage(45)), &
         (s_crhgq_punit, hspf_scratch_storage(46)), (s_crhgq_bunit, hspf_scratch_storage(48)), &
         (s_crhgq_messu, hspf_scratch_storage(50)), (s_crhgq_msgfl, hspf_scratch_storage(51)), &
         (s_crhgq_rchno, hspf_scratch_storage(52)), (s_crhgq_rchid, hspf_scratch_storage(53)), &
         (s_crhgq_delt, hspf_scratch_storage(58)), (s_crhgq_delt60, hspf_scratch_storage(59)), &
         (s_crhgq_delts, hspf_scratch_storage(60)), (s_crhgq_nday, hspf_scratch_storage(61)), &
         (s_crhgq_ndays, hspf_scratch_storage(73)), (s_crhgq_lkfg, hspf_scratch_storage(74)), &
         (s_crhgq_nexits, hspf_scratch_storage(75)), (s_crhgq_hrfg, hspf_scratch_storage(76)), &
         (s_crhgq_dayfg, hspf_scratch_storage(77)), (s_crhgq_stfg, hspf_scratch_storage(78)), &
         (s_crhgq_edayfg, hspf_scratch_storage(79)), (s_crhgq_emonfg, hspf_scratch_storage(80)), &
         (s_crhgq_epyrfg, hspf_scratch_storage(81)), (s_crhgq_ebyrfg, hspf_scratch_storage(82)), &
         (s_crhgq_yr, hspf_scratch_storage(83)), (s_crhgq_mon, hspf_scratch_storage(84)), &
         (s_crhgq_day, hspf_scratch_storage(85)), (s_crhgq_hr, hspf_scratch_storage(86)), &
         (s_crhgq_min, hspf_scratch_storage(87)), (s_crhgq_ivl, hspf_scratch_storage(88)), &
         (s_crhgq_ivl1, hspf_scratch_storage(89)), (s_crhgq_pivlno, hspf_scratch_storage(90)), &
         (s_crhgq_bivlno, hspf_scratch_storage(91)), (s_crhgq_nxtmon, hspf_scratch_storage(92)), &
         (s_crhgq_spafp, hspf_scratch_storage(93)), (s_crhgq_spaknd, hspf_scratch_storage(94)), &
         (s_crhgq_spivl, hspf_scratch_storage(95)), (s_crhgq_spopno, hspf_scratch_storage(96)), &
         (s_crhgq_spout, hspf_scratch_storage(97)), (s_crhgq_spnund, hspf_scratch_storage(98)), &
         (s_crhgq_dumgen, hspf_scratch_storage(99)), (s_crhgq_dum1, hspf_scratch_storage(112)), &
         (s_crhgq_prec, hspf_scratch_storage(617)), (s_crhgq_dum2, hspf_scratch_storage(618)), &
         (s_crhgq_precfp, hspf_scratch_storage(825)), (s_crhgq_dum3, hspf_scratch_storage(826)), &
         (s_crhgq_aux1fg, hspf_scratch_storage(2349)), (s_crhgq_aux2fg, hspf_scratch_storage(2350))&
         , &
         (s_crhgq_dum4, hspf_scratch_storage(2351)), (s_crhgq_delth, hspf_scratch_storage(2856)), &
         (s_crhgq_dum5, hspf_scratch_storage(2857)), (s_crhgq_len, hspf_scratch_storage(3861)), &
         (s_crhgq_stcor, hspf_scratch_storage(3862)), (s_crhgq_dum6, hspf_scratch_storage(3863)), &
         (s_crhgq_vol, hspf_scratch_storage(3877)), (s_crhgq_vols, hspf_scratch_storage(3879)), &
         (s_crhgq_dum7, hspf_scratch_storage(3881)), (s_crhgq_avdep, hspf_scratch_storage(4593)), &
         (s_crhgq_dum8, hspf_scratch_storage(4594)), (s_crhgq_sarea, hspf_scratch_storage(4596)), &
         (s_crhgq_avvel, hspf_scratch_storage(4597)), (s_crhgq_dum9, hspf_scratch_storage(4598)), &
         (s_crhgq_avdfp, hspf_scratch_storage(5307)), (s_crhgq_dum10, hspf_scratch_storage(5308)), &
         (s_crhgq_safp, hspf_scratch_storage(5310)), (s_crhgq_avvfp, hspf_scratch_storage(5311)), &
         (s_crhgq_dum11, hspf_scratch_storage(5312)), (s_crhgq_srovol, hspf_scratch_storage(13396))&
         , &
         (s_crhgq_erovol, hspf_scratch_storage(13397)), (s_crhgq_sovol, hspf_scratch_storage(13398)&
         ), &
         (s_crhgq_eovol, hspf_scratch_storage(13403)), (s_crhgq_dum12, hspf_scratch_storage(13408))&
         , &
         (s_crhgq_cloud, hspf_scratch_storage(14505)), (s_crhgq_dum13, hspf_scratch_storage(14506))&
         , &
         (s_crhgq_wind, hspf_scratch_storage(14508)), (s_crhgq_dum14, hspf_scratch_storage(14509)), &
         (s_crhgq_ccfp, hspf_scratch_storage(14513)), (s_crhgq_dum15, hspf_scratch_storage(14514)), &
         (s_crhgq_wdfp, hspf_scratch_storage(14516)), (s_crhgq_dum16, hspf_scratch_storage(14517)), &
         (s_crhgq_elev, hspf_scratch_storage(14522)), (s_crhgq_dum17, hspf_scratch_storage(14523)), &
         (s_crhgq_cfsaex, hspf_scratch_storage(14524)), (s_crhgq_dum18, hspf_scratch_storage(14525)&
         ), &
         (s_crhgq_cfpres, hspf_scratch_storage(14552)), (s_crhgq_dum19, hspf_scratch_storage(14553)&
         ), &
         (s_crhgq_tw, hspf_scratch_storage(14783)), (s_crhgq_dum20, hspf_scratch_storage(14784)), &
         (s_crhgq_twfp, hspf_scratch_storage(14785)), (s_crhgq_dum21, hspf_scratch_storage(14786)), &
         (s_crhgq_rsed, hspf_scratch_storage(14967)), (s_crhgq_ssed, hspf_scratch_storage(14977)), &
         (s_crhgq_dum22, hspf_scratch_storage(14981)), (s_crhgq_ssedfp, hspf_scratch_storage(14995)&
         ), &
         (s_crhgq_dum23, hspf_scratch_storage(14999)), (s_crhgq_sdcf1, hspf_scratch_storage(15003))&
         , &
         (s_crhgq_sdcf2, hspf_scratch_storage(15023)), (s_crhgq_dum24, hspf_scratch_storage(15043))&
         , &
         (s_crhgq_sdcf3, hspf_scratch_storage(15051)), (s_crhgq_dum25, hspf_scratch_storage(15151))&
         , &
         (s_crhgq_gqif1, hspf_scratch_storage(15171)), (s_crhgq_gqif2, hspf_scratch_storage(15206))&
         , &
         (s_crhgq_tiqal, hspf_scratch_storage(15346)), (s_crhgq_phval, hspf_scratch_storage(15353))&
         , &
         (s_crhgq_roc, hspf_scratch_storage(15354)), (s_crhgq_bio, hspf_scratch_storage(15355)), &
         (s_crhgq_gqif1x, hspf_scratch_storage(15362)), &
         (s_crhgq_rcdqfp, hspf_scratch_storage(15369)), &
         (s_crhgq_gqif2x, hspf_scratch_storage(15376)), &
         (s_crhgq_rcsqfp, hspf_scratch_storage(15397)), &
         (s_crhgq_tiqalx, hspf_scratch_storage(15425)), (s_crhgq_phvfp, hspf_scratch_storage(15432)&
         ), &
         (s_crhgq_rocfp, hspf_scratch_storage(15433)), (s_crhgq_biofp, hspf_scratch_storage(15434))&
         , &
         (s_crhgq_gqaffp, hspf_scratch_storage(15441)), &
         (s_crhgq_gqacfp, hspf_scratch_storage(15448)), &
         (s_crhgq_ngqual, hspf_scratch_storage(15455)), &
         (s_crhgq_tempfg, hspf_scratch_storage(15456)), &
         (s_crhgq_phflag, hspf_scratch_storage(15457)), (s_crhgq_roxfg, hspf_scratch_storage(15458)&
         ), &
         (s_crhgq_cldfg, hspf_scratch_storage(15459)), (s_crhgq_sdfg, hspf_scratch_storage(15460)), &
         (s_crhgq_phytfg, hspf_scratch_storage(15461)), (s_crhgq_lat, hspf_scratch_storage(15462)), &
         (s_crhgq_gqadfg, hspf_scratch_storage(15463)), (s_crhgq_gqpm2, hspf_scratch_storage(15477)&
         ), &
         (s_crhgq_daugfg, hspf_scratch_storage(15526)), &
         (s_crhgq_gdaufg, hspf_scratch_storage(15533)), &
         (s_crhgq_qalfg, hspf_scratch_storage(15539)), (s_crhgq_qalgfg, hspf_scratch_storage(15588)&
         ), &
         (s_crhgq_gqalfg, hspf_scratch_storage(15595)), (s_crhgq_ngq3, hspf_scratch_storage(15602))&
         , &
         (s_crhgq_gqid, hspf_scratch_storage(15603)), (s_crhgq_qtyid, hspf_scratch_storage(15638)), &
         (s_crhgq_concid, hspf_scratch_storage(15652)), (s_crhgq_conv, hspf_scratch_storage(15659))&
         , &
         (s_crhgq_cinv, hspf_scratch_storage(15666)), (s_crhgq_gqafxm, hspf_scratch_storage(15673))&
         , &
         (s_crhgq_gqacnm, hspf_scratch_storage(15757)), (s_crhgq_tempm, hspf_scratch_storage(15841)&
         ), &
         (s_crhgq_phvalm, hspf_scratch_storage(15853)), (s_crhgq_hydpm, hspf_scratch_storage(15865)&
         ), &
         (s_crhgq_rocm, hspf_scratch_storage(15893)), (s_crhgq_roxpm, hspf_scratch_storage(15905)), &
         (s_crhgq_sdcncm, hspf_scratch_storage(15919)), (s_crhgq_phym, hspf_scratch_storage(15931))&
         , &
         (s_crhgq_cldm, hspf_scratch_storage(15943)), (s_crhgq_alph, hspf_scratch_storage(15955)), &
         (s_crhgq_gamm, hspf_scratch_storage(15973)), (s_crhgq_del, hspf_scratch_storage(15991)), &
         (s_crhgq_lit, hspf_scratch_storage(16009)), (s_crhgq_photpm, hspf_scratch_storage(16081)), &
         (s_crhgq_fact1, hspf_scratch_storage(16221)), (s_crhgq_kcld, hspf_scratch_storage(16222)), &
         (s_crhgq_cfgas, hspf_scratch_storage(16240)), (s_crhgq_biom, hspf_scratch_storage(16247)), &
         (s_crhgq_biopm, hspf_scratch_storage(16331)), (s_crhgq_genpm, hspf_scratch_storage(16345))&
         , &
         (s_crhgq_c, hspf_scratch_storage(16359)), (s_crhgq_adpm, hspf_scratch_storage(16653)), &
         (s_crhgq_addcpm, hspf_scratch_storage(16779)), (s_crhgq_litfg, hspf_scratch_storage(16807)&
         ), &
         (s_crhgq_lset, hspf_scratch_storage(16808)), (s_crhgq_gqecnt, hspf_scratch_storage(16809))&
         , &
         (s_crhgq_gqwcnt, hspf_scratch_storage(16817)), (s_crhgq_twat, hspf_scratch_storage(16824))&
         , &
         (s_crhgq_phy, hspf_scratch_storage(16825)), (s_crhgq_sdcnc, hspf_scratch_storage(16826)), &
         (s_crhgq_cld, hspf_scratch_storage(16827)), (s_crhgq_dqal, hspf_scratch_storage(16828)), &
         (s_crhgq_sqal, hspf_scratch_storage(16835)), (s_crhgq_rdqal, hspf_scratch_storage(16877)), &
         (s_crhgq_rsqal, hspf_scratch_storage(16884)), (s_crhgq_rrqal, hspf_scratch_storage(16968))&
         , &
         (s_crhgq_gqst, hspf_scratch_storage(16975)), (s_crhgq_dqfp, hspf_scratch_storage(17045)), &
         (s_crhgq_sqfp, hspf_scratch_storage(17052)), (s_crhgq_rdfp, hspf_scratch_storage(17094)), &
         (s_crhgq_rsfp, hspf_scratch_storage(17101)), (s_crhgq_rrfp, hspf_scratch_storage(17185)), &
         (s_crhgq_gqcf1, hspf_scratch_storage(17192)), (s_crhgq_gqcf2, hspf_scratch_storage(17227))&
         , &
         (s_crhgq_gqcf3, hspf_scratch_storage(17472)), (s_crhgq_gqcf4, hspf_scratch_storage(17507))&
         , &
         (s_crhgq_gqcf5, hspf_scratch_storage(17647)), (s_crhgq_troqal, hspf_scratch_storage(17787)&
         ), &
         (s_crhgq_gqcf6, hspf_scratch_storage(17794)), (s_crhgq_gqcf7, hspf_scratch_storage(18039))&
         , &
         (s_crhgq_gqcf8, hspf_scratch_storage(18284)), (s_crhgq_gqcf9, hspf_scratch_storage(18459))&
         , &
         (s_crhgq_tosqal, hspf_scratch_storage(18984)), (s_crhgq_toqal, hspf_scratch_storage(19019)&
         ), &
         (s_crhgq_gqcf10, hspf_scratch_storage(19054)), &
         (s_crhgq_gqcf11, hspf_scratch_storage(19089)), &
         (s_crhgq_gqadep, hspf_scratch_storage(19124)), (s_crhgq_pdfp, hspf_scratch_storage(19131))&
         , &
         (s_crhgq_ddfp, hspf_scratch_storage(19138)), (s_crhgq_rodfp, hspf_scratch_storage(19187)), &
         (s_crhgq_dsfp, hspf_scratch_storage(19194)), (s_crhgq_rosfp, hspf_scratch_storage(19222)), &
         (s_crhgq_troqfp, hspf_scratch_storage(19250)), (s_crhgq_sqdfp, hspf_scratch_storage(19257)&
         ), &
         (s_crhgq_adfp, hspf_scratch_storage(19306)), (s_crhgq_odfp, hspf_scratch_storage(19355)), &
         (s_crhgq_osfp, hspf_scratch_storage(19390)), (s_crhgq_tosfp, hspf_scratch_storage(19495)), &
         (s_crhgq_toqfp, hspf_scratch_storage(19530)), (s_crhgq_gqaddx, hspf_scratch_storage(19565)&
         ), &
         (s_crhgq_gqadwx, hspf_scratch_storage(19572)), &
         (s_crhgq_gqadpx, hspf_scratch_storage(19579)), &
         (s_crhgq_dum26, hspf_scratch_storage(19586)), (s_crhgq_reamfg, hspf_scratch_storage(19609)&
         ), &
         (s_crhgq_dopfg, hspf_scratch_storage(19610)), (s_crhgq_dum27, hspf_scratch_storage(19611))&
         , &
         (s_crhgq_cforea, hspf_scratch_storage(19615)), (s_crhgq_reakt, hspf_scratch_storage(19616)&
         ), &
         (s_crhgq_dum28, hspf_scratch_storage(19617)), (s_crhgq_tcginv, hspf_scratch_storage(19623)&
         ), &
         (s_crhgq_reak, hspf_scratch_storage(19624)), (s_crhgq_expred, hspf_scratch_storage(19625))&
         , &
         (s_crhgq_exprev, hspf_scratch_storage(19626)), (s_crhgq_dum29, hspf_scratch_storage(19627)&
         ), &
         (s_crhgq_korea, hspf_scratch_storage(19656)), (s_crhgq_dum30, hspf_scratch_storage(19657))&
         , &
         (s_crhgq_phyfg, hspf_scratch_storage(20976)), (s_crhgq_dum31, hspf_scratch_storage(20977))&
         , &
         (s_crhgq_phyto, hspf_scratch_storage(21206)), (s_crhgq_dum32, hspf_scratch_storage(21207))&
         , &
         (s_crhgq_pyfp, hspf_scratch_storage(21240)), (s_crhgq_dum33, hspf_scratch_storage(21241)), &
         (s_crhgq_ph, hspf_scratch_storage(21911)), (s_crhgq_dumrch, hspf_scratch_storage(21912))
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
   EQUIVALENCE &
         (s_crhht_hydrfg, hspf_scratch_storage(1)), (s_crhht_adfg, hspf_scratch_storage(2)), &
         (s_crhht_consfg, hspf_scratch_storage(3)), (s_crhht_htfg, hspf_scratch_storage(4)), &
         (s_crhht_sedfg, hspf_scratch_storage(5)), (s_crhht_gqfg, hspf_scratch_storage(6)), &
         (s_crhht_oxfg, hspf_scratch_storage(7)), (s_crhht_nutfg, hspf_scratch_storage(8)), &
         (s_crhht_plkfg, hspf_scratch_storage(9)), (s_crhht_phfg, hspf_scratch_storage(10)), &
         (s_crhht_acidfg, hspf_scratch_storage(11)), (s_crhht_dumz, hspf_scratch_storage(12)), &
         (s_crhht_pflag, hspf_scratch_storage(14)), (s_crhht_bflag, hspf_scratch_storage(25)), &
         (s_crhht_dumy, hspf_scratch_storage(36)), (s_crhht_pivl, hspf_scratch_storage(37)), &
         (s_crhht_bivl, hspf_scratch_storage(38)), (s_crhht_pyrend, hspf_scratch_storage(39)), &
         (s_crhht_byrend, hspf_scratch_storage(40)), (s_crhht_rchpfg, hspf_scratch_storage(41)), &
         (s_crhht_rchbfg, hspf_scratch_storage(42)), (s_crhht_uunits, hspf_scratch_storage(43)), &
         (s_crhht_iunits, hspf_scratch_storage(44)), (s_crhht_ounits, hspf_scratch_storage(45)), &
         (s_crhht_punit, hspf_scratch_storage(46)), (s_crhht_bunit, hspf_scratch_storage(48)), &
         (s_crhht_messu, hspf_scratch_storage(50)), (s_crhht_msgfl, hspf_scratch_storage(51)), &
         (s_crhht_rchno, hspf_scratch_storage(52)), (s_crhht_rchid, hspf_scratch_storage(53)), &
         (s_crhht_delt, hspf_scratch_storage(58)), (s_crhht_delt60, hspf_scratch_storage(59)), &
         (s_crhht_delts, hspf_scratch_storage(60)), (s_crhht_nday, hspf_scratch_storage(61)), &
         (s_crhht_ndays, hspf_scratch_storage(73)), (s_crhht_lkfg, hspf_scratch_storage(74)), &
         (s_crhht_nexits, hspf_scratch_storage(75)), (s_crhht_hrfg, hspf_scratch_storage(76)), &
         (s_crhht_dayfg, hspf_scratch_storage(77)), (s_crhht_stfg, hspf_scratch_storage(78)), &
         (s_crhht_edayfg, hspf_scratch_storage(79)), (s_crhht_emonfg, hspf_scratch_storage(80)), &
         (s_crhht_epyrfg, hspf_scratch_storage(81)), (s_crhht_ebyrfg, hspf_scratch_storage(82)), &
         (s_crhht_yr, hspf_scratch_storage(83)), (s_crhht_mon, hspf_scratch_storage(84)), &
         (s_crhht_day, hspf_scratch_storage(85)), (s_crhht_hr, hspf_scratch_storage(86)), &
         (s_crhht_min, hspf_scratch_storage(87)), (s_crhht_ivl, hspf_scratch_storage(88)), &
         (s_crhht_ivl1, hspf_scratch_storage(89)), (s_crhht_pivlno, hspf_scratch_storage(90)), &
         (s_crhht_bivlno, hspf_scratch_storage(91)), (s_crhht_nxtmon, hspf_scratch_storage(92)), &
         (s_crhht_spafp, hspf_scratch_storage(93)), (s_crhht_spaknd, hspf_scratch_storage(94)), &
         (s_crhht_spivl, hspf_scratch_storage(95)), (s_crhht_spopno, hspf_scratch_storage(96)), &
         (s_crhht_spout, hspf_scratch_storage(97)), (s_crhht_spnund, hspf_scratch_storage(98)), &
         (s_crhht_dumgen, hspf_scratch_storage(99)), (s_crhht_dum1, hspf_scratch_storage(112)), &
         (s_crhht_prec, hspf_scratch_storage(617)), (s_crhht_dum2, hspf_scratch_storage(618)), &
         (s_crhht_precfp, hspf_scratch_storage(825)), (s_crhht_dum3, hspf_scratch_storage(826)), &
         (s_crhht_vol, hspf_scratch_storage(3877)), (s_crhht_vols, hspf_scratch_storage(3879)), &
         (s_crhht_dum4, hspf_scratch_storage(3881)), (s_crhht_avdep, hspf_scratch_storage(4593)), &
         (s_crhht_dum5, hspf_scratch_storage(4594)), (s_crhht_volfp, hspf_scratch_storage(4704)), &
         (s_crhht_dum6, hspf_scratch_storage(4705)), (s_crhht_avdfp, hspf_scratch_storage(5307)), &
         (s_crhht_dum7, hspf_scratch_storage(5308)), (s_crhht_srovol, hspf_scratch_storage(13396)), &
         (s_crhht_erovol, hspf_scratch_storage(13397)), (s_crhht_sovol, hspf_scratch_storage(13398)&
         ), &
         (s_crhht_eovol, hspf_scratch_storage(13403)), (s_crhht_dum8, hspf_scratch_storage(13408)), &
         (s_crhht_htif, hspf_scratch_storage(14499)), (s_crhht_solrad, hspf_scratch_storage(14504))&
         , &
         (s_crhht_cloud, hspf_scratch_storage(14505)), (s_crhht_dewtmp, hspf_scratch_storage(14506)&
         ), &
         (s_crhht_gatmp, hspf_scratch_storage(14507)), (s_crhht_wind, hspf_scratch_storage(14508)), &
         (s_crhht_dsolar, hspf_scratch_storage(14509)), (s_crhht_ihtfp, hspf_scratch_storage(14510)&
         ), &
         (s_crhht_rchtfp, hspf_scratch_storage(14511)), (s_crhht_solfp, hspf_scratch_storage(14512)&
         ), &
         (s_crhht_ccfp, hspf_scratch_storage(14513)), (s_crhht_dewfp, hspf_scratch_storage(14514)), &
         (s_crhht_gatfp, hspf_scratch_storage(14515)), (s_crhht_wdfp, hspf_scratch_storage(14516)), &
         (s_crhht_dsolfp, hspf_scratch_storage(14517)), &
         (s_crhht_bedflg, hspf_scratch_storage(14518)), &
         (s_crhht_tgflg, hspf_scratch_storage(14519)), (s_crhht_tstop, hspf_scratch_storage(14520))&
         , &
         (s_crhht_shadfg, hspf_scratch_storage(14521)), (s_crhht_elev, hspf_scratch_storage(14522))&
         , &
         (s_crhht_eldat, hspf_scratch_storage(14523)), (s_crhht_cfsaex, hspf_scratch_storage(14524)&
         ), &
         (s_crhht_katrad, hspf_scratch_storage(14525)), (s_crhht_kcond, hspf_scratch_storage(14526)&
         ), &
         (s_crhht_kevap, hspf_scratch_storage(14527)), (s_crhht_lapse, hspf_scratch_storage(14528))&
         , &
         (s_crhht_cfpres, hspf_scratch_storage(14552)), &
         (s_crhht_muddep, hspf_scratch_storage(14553)), &
         (s_crhht_kmud, hspf_scratch_storage(14554)), (s_crhht_kgrnd, hspf_scratch_storage(14555)), &
         (s_crhht_tgrndm, hspf_scratch_storage(14556)), (s_crhht_delh, hspf_scratch_storage(14568))&
         , &
         (s_crhht_tgrndx, hspf_scratch_storage(14668)), &
         (s_crhht_htwcnt, hspf_scratch_storage(14669)), &
         (s_crhht_tgrnd, hspf_scratch_storage(14670)), (s_crhht_deltt, hspf_scratch_storage(14671))&
         , &
         (s_crhht_tmud, hspf_scratch_storage(14771)), (s_crhht_tmuddt, hspf_scratch_storage(14772))&
         , &
         (s_crhht_htst, hspf_scratch_storage(14773)), (s_crhht_tw, hspf_scratch_storage(14783)), &
         (s_crhht_airtmp, hspf_scratch_storage(14784)), (s_crhht_twfp, hspf_scratch_storage(14785))&
         , &
         (s_crhht_airtfp, hspf_scratch_storage(14786)), &
         (s_crhht_shdfac, hspf_scratch_storage(14787)), &
         (s_crhht_shdfp, hspf_scratch_storage(14788)), (s_crhht_htcf2, hspf_scratch_storage(14789))&
         , &
         (s_crhht_athtfp, hspf_scratch_storage(14799)), &
         (s_crhht_rohtfp, hspf_scratch_storage(14800)), &
         (s_crhht_htcf3, hspf_scratch_storage(14801)), (s_crhht_ohtfp, hspf_scratch_storage(14826))&
         , &
         (s_crhht_htcf4, hspf_scratch_storage(14831)), (s_crhht_htcf4x, hspf_scratch_storage(14866)&
         ), &
         (s_crhht_dumrch, hspf_scratch_storage(14873))
   EQUIVALENCE &
         (s_crhnu_hydrfg, hspf_scratch_storage(1)), (s_crhnu_adfg, hspf_scratch_storage(2)), &
         (s_crhnu_consfg, hspf_scratch_storage(3)), (s_crhnu_htfg, hspf_scratch_storage(4)), &
         (s_crhnu_sedfg, hspf_scratch_storage(5)), (s_crhnu_gqfg, hspf_scratch_storage(6)), &
         (s_crhnu_oxfg, hspf_scratch_storage(7)), (s_crhnu_nutfg, hspf_scratch_storage(8)), &
         (s_crhnu_plkfg, hspf_scratch_storage(9)), (s_crhnu_phfg, hspf_scratch_storage(10)), &
         (s_crhnu_acidfg, hspf_scratch_storage(11)), (s_crhnu_dumz, hspf_scratch_storage(12)), &
         (s_crhnu_pflag, hspf_scratch_storage(14)), (s_crhnu_bflag, hspf_scratch_storage(25)), &
         (s_crhnu_dumy, hspf_scratch_storage(36)), (s_crhnu_pivl, hspf_scratch_storage(37)), &
         (s_crhnu_bivl, hspf_scratch_storage(38)), (s_crhnu_pyrend, hspf_scratch_storage(39)), &
         (s_crhnu_byrend, hspf_scratch_storage(40)), (s_crhnu_rchpfg, hspf_scratch_storage(41)), &
         (s_crhnu_rchbfg, hspf_scratch_storage(42)), (s_crhnu_uunits, hspf_scratch_storage(43)), &
         (s_crhnu_iunits, hspf_scratch_storage(44)), (s_crhnu_ounits, hspf_scratch_storage(45)), &
         (s_crhnu_punit, hspf_scratch_storage(46)), (s_crhnu_bunit, hspf_scratch_storage(48)), &
         (s_crhnu_messu, hspf_scratch_storage(50)), (s_crhnu_msgfl, hspf_scratch_storage(51)), &
         (s_crhnu_rchno, hspf_scratch_storage(52)), (s_crhnu_rchid, hspf_scratch_storage(53)), &
         (s_crhnu_delt, hspf_scratch_storage(58)), (s_crhnu_delt60, hspf_scratch_storage(59)), &
         (s_crhnu_delts, hspf_scratch_storage(60)), (s_crhnu_nday, hspf_scratch_storage(61)), &
         (s_crhnu_ndays, hspf_scratch_storage(73)), (s_crhnu_lkfg, hspf_scratch_storage(74)), &
         (s_crhnu_nexits, hspf_scratch_storage(75)), (s_crhnu_hrfg, hspf_scratch_storage(76)), &
         (s_crhnu_dayfg, hspf_scratch_storage(77)), (s_crhnu_stfg, hspf_scratch_storage(78)), &
         (s_crhnu_edayfg, hspf_scratch_storage(79)), (s_crhnu_emonfg, hspf_scratch_storage(80)), &
         (s_crhnu_epyrfg, hspf_scratch_storage(81)), (s_crhnu_ebyrfg, hspf_scratch_storage(82)), &
         (s_crhnu_yr, hspf_scratch_storage(83)), (s_crhnu_mon, hspf_scratch_storage(84)), &
         (s_crhnu_day, hspf_scratch_storage(85)), (s_crhnu_hr, hspf_scratch_storage(86)), &
         (s_crhnu_min, hspf_scratch_storage(87)), (s_crhnu_ivl, hspf_scratch_storage(88)), &
         (s_crhnu_ivl1, hspf_scratch_storage(89)), (s_crhnu_pivlno, hspf_scratch_storage(90)), &
         (s_crhnu_bivlno, hspf_scratch_storage(91)), (s_crhnu_nxtmon, hspf_scratch_storage(92)), &
         (s_crhnu_spafp, hspf_scratch_storage(93)), (s_crhnu_spaknd, hspf_scratch_storage(94)), &
         (s_crhnu_spivl, hspf_scratch_storage(95)), (s_crhnu_spopno, hspf_scratch_storage(96)), &
         (s_crhnu_spout, hspf_scratch_storage(97)), (s_crhnu_spnund, hspf_scratch_storage(98)), &
         (s_crhnu_dumgen, hspf_scratch_storage(99)), (s_crhnu_dum1, hspf_scratch_storage(112)), &
         (s_crhnu_prec, hspf_scratch_storage(617)), (s_crhnu_dum2, hspf_scratch_storage(618)), &
         (s_crhnu_precfp, hspf_scratch_storage(825)), (s_crhnu_dum3, hspf_scratch_storage(826)), &
         (s_crhnu_stcor, hspf_scratch_storage(3862)), (s_crhnu_dum4, hspf_scratch_storage(3863)), &
         (s_crhnu_vol, hspf_scratch_storage(3877)), (s_crhnu_vols, hspf_scratch_storage(3879)), &
         (s_crhnu_dum5, hspf_scratch_storage(3881)), (s_crhnu_sarea, hspf_scratch_storage(4596)), &
         (s_crhnu_dum6, hspf_scratch_storage(4597)), (s_crhnu_volfp, hspf_scratch_storage(4704)), &
         (s_crhnu_dum7, hspf_scratch_storage(4705)), (s_crhnu_safp, hspf_scratch_storage(5310)), &
         (s_crhnu_dum8, hspf_scratch_storage(5311)), (s_crhnu_srovol, hspf_scratch_storage(13396)), &
         (s_crhnu_erovol, hspf_scratch_storage(13397)), (s_crhnu_sovol, hspf_scratch_storage(13398)&
         ), &
         (s_crhnu_eovol, hspf_scratch_storage(13403)), (s_crhnu_dum9, hspf_scratch_storage(13408)), &
         (s_crhnu_wind, hspf_scratch_storage(14508)), (s_crhnu_dum10, hspf_scratch_storage(14509)), &
         (s_crhnu_wdfp, hspf_scratch_storage(14516)), (s_crhnu_dum11, hspf_scratch_storage(14517)), &
         (s_crhnu_tw, hspf_scratch_storage(14783)), (s_crhnu_dum12, hspf_scratch_storage(14784)), &
         (s_crhnu_twfp, hspf_scratch_storage(14785)), (s_crhnu_dum13, hspf_scratch_storage(14786)), &
         (s_crhnu_rsed, hspf_scratch_storage(14967)), (s_crhnu_ssed, hspf_scratch_storage(14977)), &
         (s_crhnu_dum14, hspf_scratch_storage(14981)), (s_crhnu_ssedfp, hspf_scratch_storage(14995)&
         ), &
         (s_crhnu_dum15, hspf_scratch_storage(14999)), (s_crhnu_sdcf1, hspf_scratch_storage(15003))&
         , &
         (s_crhnu_sdcf2, hspf_scratch_storage(15023)), (s_crhnu_dum16, hspf_scratch_storage(15043))&
         , &
         (s_crhnu_sdcf3, hspf_scratch_storage(15051)), (s_crhnu_dum17, hspf_scratch_storage(15151))&
         , &
         (s_crhnu_phval, hspf_scratch_storage(15353)), (s_crhnu_dum18, hspf_scratch_storage(15354))&
         , &
         (s_crhnu_phvfp, hspf_scratch_storage(15432)), (s_crhnu_dum19, hspf_scratch_storage(15433))&
         , &
         (s_crhnu_phflag, hspf_scratch_storage(15457)), (s_crhnu_dum20, hspf_scratch_storage(15458)&
         ), &
         (s_crhnu_phvalm, hspf_scratch_storage(15853)), (s_crhnu_dum21, hspf_scratch_storage(15865)&
         ), &
         (s_crhnu_benrfg, hspf_scratch_storage(19586)), (s_crhnu_dum22, hspf_scratch_storage(19587)&
         ), &
         (s_crhnu_scrfac, hspf_scratch_storage(19591)), &
         (s_crhnu_depcor, hspf_scratch_storage(19592)), &
         (s_crhnu_avdepe, hspf_scratch_storage(19593)), (s_crhnu_dum23, hspf_scratch_storage(19594)&
         ), &
         (s_crhnu_dox, hspf_scratch_storage(19628)), (s_crhnu_bod, hspf_scratch_storage(19629)), &
         (s_crhnu_dum24, hspf_scratch_storage(19630)), (s_crhnu_korea, hspf_scratch_storage(19656))&
         , &
         (s_crhnu_bodox, hspf_scratch_storage(19657)), (s_crhnu_dum25, hspf_scratch_storage(19658))&
         , &
         (s_crhnu_oxcf3, hspf_scratch_storage(19718)), (s_crhnu_oxcf4, hspf_scratch_storage(19763))&
         , &
         (s_crhnu_dum26, hspf_scratch_storage(19803)), (s_crhnu_nuif1, hspf_scratch_storage(19820))&
         , &
         (s_crhnu_nuif2, hspf_scratch_storage(19840)), (s_crhnu_tnuif, hspf_scratch_storage(19880))&
         , &
         (s_crhnu_nuif1x, hspf_scratch_storage(19884)), &
         (s_crhnu_rcdnux, hspf_scratch_storage(19888)), &
         (s_crhnu_nuif2x, hspf_scratch_storage(19892)), &
         (s_crhnu_rcsnux, hspf_scratch_storage(19898)), &
         (s_crhnu_tnuifx, hspf_scratch_storage(19906)), &
         (s_crhnu_nuaffp, hspf_scratch_storage(19910)), &
         (s_crhnu_nuacfp, hspf_scratch_storage(19913)), &
         (s_crhnu_nuadfg, hspf_scratch_storage(19916)), &
         (s_crhnu_tamfg, hspf_scratch_storage(19922)), (s_crhnu_no2fg, hspf_scratch_storage(19923))&
         , &
         (s_crhnu_po4fg, hspf_scratch_storage(19924)), (s_crhnu_amvfg, hspf_scratch_storage(19925))&
         , &
         (s_crhnu_denfg, hspf_scratch_storage(19926)), (s_crhnu_adnhfg, hspf_scratch_storage(19927)&
         ), &
         (s_crhnu_adpofg, hspf_scratch_storage(19928)), &
         (s_crhnu_nuafxm, hspf_scratch_storage(19929)), &
         (s_crhnu_nuacnm, hspf_scratch_storage(19965)), (s_crhnu_cvbn, hspf_scratch_storage(20001))&
         , &
         (s_crhnu_cvbo, hspf_scratch_storage(20002)), (s_crhnu_cvbp, hspf_scratch_storage(20003)), &
         (s_crhnu_cvbpc, hspf_scratch_storage(20004)), (s_crhnu_cvbpn, hspf_scratch_storage(20005))&
         , &
         (s_crhnu_bpcntc, hspf_scratch_storage(20006)), (s_crhnu_cvoc, hspf_scratch_storage(20007))&
         , &
         (s_crhnu_cvon, hspf_scratch_storage(20008)), (s_crhnu_cvop, hspf_scratch_storage(20009)), &
         (s_crhnu_brtam, hspf_scratch_storage(20010)), (s_crhnu_brpo4, hspf_scratch_storage(20012))&
         , &
         (s_crhnu_anaer, hspf_scratch_storage(20014)), (s_crhnu_bnh4, hspf_scratch_storage(20015)), &
         (s_crhnu_bpo4, hspf_scratch_storage(20018)), (s_crhnu_ktam20, hspf_scratch_storage(20021))&
         , &
         (s_crhnu_kno220, hspf_scratch_storage(20022)), (s_crhnu_tcnit, hspf_scratch_storage(20023)&
         ), &
         (s_crhnu_kno320, hspf_scratch_storage(20024)), (s_crhnu_tcden, hspf_scratch_storage(20025)&
         ), &
         (s_crhnu_denoxt, hspf_scratch_storage(20026)), &
         (s_crhnu_expnvg, hspf_scratch_storage(20027)), &
         (s_crhnu_expnvl, hspf_scratch_storage(20028)), &
         (s_crhnu_adnhpm, hspf_scratch_storage(20029)), &
         (s_crhnu_adpopm, hspf_scratch_storage(20032)), &
         (s_crhnu_nuecnt, hspf_scratch_storage(20035)), &
         (s_crhnu_nuwcnt, hspf_scratch_storage(20039)), (s_crhnu_no3, hspf_scratch_storage(20040)), &
         (s_crhnu_tam, hspf_scratch_storage(20041)), (s_crhnu_no2, hspf_scratch_storage(20042)), &
         (s_crhnu_po4, hspf_scratch_storage(20043)), (s_crhnu_nh4, hspf_scratch_storage(20044)), &
         (s_crhnu_nh3, hspf_scratch_storage(20045)), (s_crhnu_snh4, hspf_scratch_storage(20046)), &
         (s_crhnu_spo4, hspf_scratch_storage(20049)), (s_crhnu_rno3, hspf_scratch_storage(20052)), &
         (s_crhnu_rtam, hspf_scratch_storage(20053)), (s_crhnu_rno2, hspf_scratch_storage(20054)), &
         (s_crhnu_rpo4, hspf_scratch_storage(20055)), (s_crhnu_rnh4, hspf_scratch_storage(20056)), &
         (s_crhnu_rnh3, hspf_scratch_storage(20057)), (s_crhnu_rsnh4, hspf_scratch_storage(20058)), &
         (s_crhnu_rspo4, hspf_scratch_storage(20070)), (s_crhnu_nust, hspf_scratch_storage(20082)), &
         (s_crhnu_dnustx, hspf_scratch_storage(20102)), (s_crhnu_snh4x, hspf_scratch_storage(20108)&
         ), &
         (s_crhnu_spo4x, hspf_scratch_storage(20111)), (s_crhnu_dnus2x, hspf_scratch_storage(20114)&
         ), &
         (s_crhnu_rsnh4x, hspf_scratch_storage(20120)), &
         (s_crhnu_rspo4x, hspf_scratch_storage(20132)), &
         (s_crhnu_nustx, hspf_scratch_storage(20144)), (s_crhnu_nucf1, hspf_scratch_storage(20148))&
         , &
         (s_crhnu_nucf2, hspf_scratch_storage(20168)), (s_crhnu_tnucf1, hspf_scratch_storage(20208)&
         ), &
         (s_crhnu_nucf3, hspf_scratch_storage(20212)), (s_crhnu_nucf4, hspf_scratch_storage(20252))&
         , &
         (s_crhnu_nucf5, hspf_scratch_storage(20287)), (s_crhnu_nucf6, hspf_scratch_storage(20327))&
         , &
         (s_crhnu_nucf7, hspf_scratch_storage(20332)), (s_crhnu_nucf8, hspf_scratch_storage(20362))&
         , &
         (s_crhnu_nucf9, hspf_scratch_storage(20402)), (s_crhnu_nucf10, hspf_scratch_storage(20502)&
         ), &
         (s_crhnu_tnucf2, hspf_scratch_storage(20702)), &
         (s_crhnu_decco2, hspf_scratch_storage(20722)), &
         (s_crhnu_nucf11, hspf_scratch_storage(20723)), &
         (s_crhnu_nucf12, hspf_scratch_storage(20738)), &
         (s_crhnu_nuadep, hspf_scratch_storage(20753)), &
         (s_crhnu_nucf1x, hspf_scratch_storage(20756)), &
         (s_crhnu_nucf2x, hspf_scratch_storage(20760)), &
         (s_crhnu_tnuc1x, hspf_scratch_storage(20768)), &
         (s_crhnu_nucf3x, hspf_scratch_storage(20772)), &
         (s_crhnu_nucf4x, hspf_scratch_storage(20780)), &
         (s_crhnu_nucf5x, hspf_scratch_storage(20787)), &
         (s_crhnu_nucf6x, hspf_scratch_storage(20795)), &
         (s_crhnu_nucf7x, hspf_scratch_storage(20796)), &
         (s_crhnu_nucf8x, hspf_scratch_storage(20802)), &
         (s_crhnu_nucf9x, hspf_scratch_storage(20810)), &
         (s_crhnu_nuc10x, hspf_scratch_storage(20830)), &
         (s_crhnu_tnuc2x, hspf_scratch_storage(20870)), &
         (s_crhnu_nuaddx, hspf_scratch_storage(20890)), &
         (s_crhnu_nuadwx, hspf_scratch_storage(20893)), &
         (s_crhnu_nuadpx, hspf_scratch_storage(20896)), &
         (s_crhnu_dum27, hspf_scratch_storage(20899)), &
         (s_crhnu_ph, hspf_scratch_storage(21911)), &
         (s_crhnu_dumrch, hspf_scratch_storage(21912))
   EQUIVALENCE &
         (s_crhox_hydrfg, hspf_scratch_storage(1)), (s_crhox_adfg, hspf_scratch_storage(2)), &
         (s_crhox_consfg, hspf_scratch_storage(3)), (s_crhox_htfg, hspf_scratch_storage(4)), &
         (s_crhox_sedfg, hspf_scratch_storage(5)), (s_crhox_gqfg, hspf_scratch_storage(6)), &
         (s_crhox_oxfg, hspf_scratch_storage(7)), (s_crhox_nutfg, hspf_scratch_storage(8)), &
         (s_crhox_plkfg, hspf_scratch_storage(9)), (s_crhox_phfg, hspf_scratch_storage(10)), &
         (s_crhox_acidfg, hspf_scratch_storage(11)), (s_crhox_dumz, hspf_scratch_storage(12)), &
         (s_crhox_pflag, hspf_scratch_storage(14)), (s_crhox_bflag, hspf_scratch_storage(25)), &
         (s_crhox_dumy, hspf_scratch_storage(36)), (s_crhox_pivl, hspf_scratch_storage(37)), &
         (s_crhox_bivl, hspf_scratch_storage(38)), (s_crhox_pyrend, hspf_scratch_storage(39)), &
         (s_crhox_byrend, hspf_scratch_storage(40)), (s_crhox_rchpfg, hspf_scratch_storage(41)), &
         (s_crhox_rchbfg, hspf_scratch_storage(42)), (s_crhox_uunits, hspf_scratch_storage(43)), &
         (s_crhox_iunits, hspf_scratch_storage(44)), (s_crhox_ounits, hspf_scratch_storage(45)), &
         (s_crhox_punit, hspf_scratch_storage(46)), (s_crhox_bunit, hspf_scratch_storage(48)), &
         (s_crhox_messu, hspf_scratch_storage(50)), (s_crhox_msgfl, hspf_scratch_storage(51)), &
         (s_crhox_rchno, hspf_scratch_storage(52)), (s_crhox_rchid, hspf_scratch_storage(53)), &
         (s_crhox_delt, hspf_scratch_storage(58)), (s_crhox_delt60, hspf_scratch_storage(59)), &
         (s_crhox_delts, hspf_scratch_storage(60)), (s_crhox_nday, hspf_scratch_storage(61)), &
         (s_crhox_ndays, hspf_scratch_storage(73)), (s_crhox_lkfg, hspf_scratch_storage(74)), &
         (s_crhox_nexits, hspf_scratch_storage(75)), (s_crhox_hrfg, hspf_scratch_storage(76)), &
         (s_crhox_dayfg, hspf_scratch_storage(77)), (s_crhox_stfg, hspf_scratch_storage(78)), &
         (s_crhox_edayfg, hspf_scratch_storage(79)), (s_crhox_emonfg, hspf_scratch_storage(80)), &
         (s_crhox_epyrfg, hspf_scratch_storage(81)), (s_crhox_ebyrfg, hspf_scratch_storage(82)), &
         (s_crhox_yr, hspf_scratch_storage(83)), (s_crhox_mon, hspf_scratch_storage(84)), &
         (s_crhox_day, hspf_scratch_storage(85)), (s_crhox_hr, hspf_scratch_storage(86)), &
         (s_crhox_min, hspf_scratch_storage(87)), (s_crhox_ivl, hspf_scratch_storage(88)), &
         (s_crhox_ivl1, hspf_scratch_storage(89)), (s_crhox_pivlno, hspf_scratch_storage(90)), &
         (s_crhox_bivlno, hspf_scratch_storage(91)), (s_crhox_nxtmon, hspf_scratch_storage(92)), &
         (s_crhox_spafp, hspf_scratch_storage(93)), (s_crhox_spaknd, hspf_scratch_storage(94)), &
         (s_crhox_spivl, hspf_scratch_storage(95)), (s_crhox_spopno, hspf_scratch_storage(96)), &
         (s_crhox_spout, hspf_scratch_storage(97)), (s_crhox_spnund, hspf_scratch_storage(98)), &
         (s_crhox_dumgen, hspf_scratch_storage(99)), (s_crhox_dum1, hspf_scratch_storage(112)), &
         (s_crhox_prec, hspf_scratch_storage(617)), (s_crhox_dum2, hspf_scratch_storage(618)), &
         (s_crhox_precfp, hspf_scratch_storage(825)), (s_crhox_dum3, hspf_scratch_storage(826)), &
         (s_crhox_delth, hspf_scratch_storage(2856)), (s_crhox_dum4, hspf_scratch_storage(2857)), &
         (s_crhox_len, hspf_scratch_storage(3861)), (s_crhox_stcor, hspf_scratch_storage(3862)), &
         (s_crhox_dum5, hspf_scratch_storage(3863)), (s_crhox_vol, hspf_scratch_storage(3877)), &
         (s_crhox_vols, hspf_scratch_storage(3879)), (s_crhox_dum6, hspf_scratch_storage(3881)), &
         (s_crhox_sarea, hspf_scratch_storage(4596)), (s_crhox_dum7, hspf_scratch_storage(4597)), &
         (s_crhox_volfp, hspf_scratch_storage(4704)), (s_crhox_dum8, hspf_scratch_storage(4705)), &
         (s_crhox_safp, hspf_scratch_storage(5310)), (s_crhox_dum9, hspf_scratch_storage(5311)), &
         (s_crhox_srovol, hspf_scratch_storage(13396)), &
         (s_crhox_erovol, hspf_scratch_storage(13397)), &
         (s_crhox_sovol, hspf_scratch_storage(13398)), (s_crhox_eovol, hspf_scratch_storage(13403))&
         , &
         (s_crhox_dum10, hspf_scratch_storage(13408)), (s_crhox_gatmp, hspf_scratch_storage(14507))&
         , &
         (s_crhox_wind, hspf_scratch_storage(14508)), (s_crhox_dum11, hspf_scratch_storage(14509)), &
         (s_crhox_gatfp, hspf_scratch_storage(14515)), (s_crhox_wdfp, hspf_scratch_storage(14516)), &
         (s_crhox_dum12, hspf_scratch_storage(14517)), (s_crhox_elev, hspf_scratch_storage(14522)), &
         (s_crhox_dum13, hspf_scratch_storage(14523)), (s_crhox_cfpres, hspf_scratch_storage(14552)&
         ), &
         (s_crhox_dum14, hspf_scratch_storage(14553)), (s_crhox_tw, hspf_scratch_storage(14783)), &
         (s_crhox_dum15, hspf_scratch_storage(14784)), (s_crhox_twfp, hspf_scratch_storage(14785)), &
         (s_crhox_dum16, hspf_scratch_storage(14786)), (s_crhox_gqalfg, hspf_scratch_storage(15595)&
         ), &
         (s_crhox_dum17, hspf_scratch_storage(15602)), (s_crhox_benrfg, hspf_scratch_storage(19586)&
         ), &
         (s_crhox_dum18, hspf_scratch_storage(19587)), (s_crhox_scrfac, hspf_scratch_storage(19591)&
         ), &
         (s_crhox_depcor, hspf_scratch_storage(19592)), &
         (s_crhox_avdepe, hspf_scratch_storage(19593)), &
         (s_crhox_avvele, hspf_scratch_storage(19594)), (s_crhox_oxif, hspf_scratch_storage(19595))&
         , &
         (s_crhox_oxifx, hspf_scratch_storage(19605)), (s_crhox_rcoxfp, hspf_scratch_storage(19607)&
         ), &
         (s_crhox_reamfg, hspf_scratch_storage(19609)), (s_crhox_dopfg, hspf_scratch_storage(19610)&
         ), &
         (s_crhox_kbod20, hspf_scratch_storage(19611)), (s_crhox_tcbod, hspf_scratch_storage(19612)&
         ), &
         (s_crhox_kodset, hspf_scratch_storage(19613)), &
         (s_crhox_supsat, hspf_scratch_storage(19614)), &
         (s_crhox_cforea, hspf_scratch_storage(19615)), (s_crhox_reakt, hspf_scratch_storage(19616)&
         ), &
         (s_crhox_benod, hspf_scratch_storage(19617)), (s_crhox_tcben, hspf_scratch_storage(19618))&
         , &
         (s_crhox_expod, hspf_scratch_storage(19619)), (s_crhox_brbod, hspf_scratch_storage(19620))&
         , &
         (s_crhox_exprel, hspf_scratch_storage(19622)), &
         (s_crhox_tcginv, hspf_scratch_storage(19623)), &
         (s_crhox_reak, hspf_scratch_storage(19624)), (s_crhox_expred, hspf_scratch_storage(19625))&
         , &
         (s_crhox_exprev, hspf_scratch_storage(19626)), &
         (s_crhox_oxwcnt, hspf_scratch_storage(19627)), &
         (s_crhox_dox, hspf_scratch_storage(19628)), (s_crhox_bod, hspf_scratch_storage(19629)), &
         (s_crhox_oxst2, hspf_scratch_storage(19630)), (s_crhox_satdo, hspf_scratch_storage(19640))&
         , &
         (s_crhox_dofp, hspf_scratch_storage(19641)), (s_crhox_bodfp, hspf_scratch_storage(19642)), &
         (s_crhox_satfp, hspf_scratch_storage(19643)), (s_crhox_oxcf1, hspf_scratch_storage(19644))&
         , &
         (s_crhox_oxcf1x, hspf_scratch_storage(19654)), (s_crhox_korea, hspf_scratch_storage(19656)&
         ), &
         (s_crhox_bodox, hspf_scratch_storage(19657)), (s_crhox_oxcf2, hspf_scratch_storage(19658))&
         , &
         (s_crhox_oxcf2x, hspf_scratch_storage(19708)), (s_crhox_oxcf3, hspf_scratch_storage(19718)&
         ), &
         (s_crhox_oxcf4, hspf_scratch_storage(19763)), (s_crhox_oxcf3x, hspf_scratch_storage(19803)&
         ), &
         (s_crhox_oxcf4x, hspf_scratch_storage(19812)), &
         (s_crhox_dumrch, hspf_scratch_storage(19820))
   EQUIVALENCE &
         (s_crhph_hydrfg, hspf_scratch_storage(1)), (s_crhph_adfg, hspf_scratch_storage(2)), &
         (s_crhph_consfg, hspf_scratch_storage(3)), (s_crhph_htfg, hspf_scratch_storage(4)), &
         (s_crhph_sedfg, hspf_scratch_storage(5)), (s_crhph_gqfg, hspf_scratch_storage(6)), &
         (s_crhph_oxfg, hspf_scratch_storage(7)), (s_crhph_nutfg, hspf_scratch_storage(8)), &
         (s_crhph_plkfg, hspf_scratch_storage(9)), (s_crhph_phfg, hspf_scratch_storage(10)), &
         (s_crhph_acidfg, hspf_scratch_storage(11)), (s_crhph_dumz, hspf_scratch_storage(12)), &
         (s_crhph_pflag, hspf_scratch_storage(14)), (s_crhph_bflag, hspf_scratch_storage(25)), &
         (s_crhph_dumy, hspf_scratch_storage(36)), (s_crhph_pivl, hspf_scratch_storage(37)), &
         (s_crhph_bivl, hspf_scratch_storage(38)), (s_crhph_pyrend, hspf_scratch_storage(39)), &
         (s_crhph_byrend, hspf_scratch_storage(40)), (s_crhph_rchpfg, hspf_scratch_storage(41)), &
         (s_crhph_rchbfg, hspf_scratch_storage(42)), (s_crhph_uunits, hspf_scratch_storage(43)), &
         (s_crhph_iunits, hspf_scratch_storage(44)), (s_crhph_ounits, hspf_scratch_storage(45)), &
         (s_crhph_punit, hspf_scratch_storage(46)), (s_crhph_bunit, hspf_scratch_storage(48)), &
         (s_crhph_messu, hspf_scratch_storage(50)), (s_crhph_msgfl, hspf_scratch_storage(51)), &
         (s_crhph_rchno, hspf_scratch_storage(52)), (s_crhph_rchid, hspf_scratch_storage(53)), &
         (s_crhph_delt, hspf_scratch_storage(58)), (s_crhph_delt60, hspf_scratch_storage(59)), &
         (s_crhph_delts, hspf_scratch_storage(60)), (s_crhph_nday, hspf_scratch_storage(61)), &
         (s_crhph_ndays, hspf_scratch_storage(73)), (s_crhph_lkfg, hspf_scratch_storage(74)), &
         (s_crhph_nexits, hspf_scratch_storage(75)), (s_crhph_hrfg, hspf_scratch_storage(76)), &
         (s_crhph_dayfg, hspf_scratch_storage(77)), (s_crhph_stfg, hspf_scratch_storage(78)), &
         (s_crhph_edayfg, hspf_scratch_storage(79)), (s_crhph_emonfg, hspf_scratch_storage(80)), &
         (s_crhph_epyrfg, hspf_scratch_storage(81)), (s_crhph_ebyrfg, hspf_scratch_storage(82)), &
         (s_crhph_yr, hspf_scratch_storage(83)), (s_crhph_mon, hspf_scratch_storage(84)), &
         (s_crhph_day, hspf_scratch_storage(85)), (s_crhph_hr, hspf_scratch_storage(86)), &
         (s_crhph_min, hspf_scratch_storage(87)), (s_crhph_ivl, hspf_scratch_storage(88)), &
         (s_crhph_ivl1, hspf_scratch_storage(89)), (s_crhph_pivlno, hspf_scratch_storage(90)), &
         (s_crhph_bivlno, hspf_scratch_storage(91)), (s_crhph_nxtmon, hspf_scratch_storage(92)), &
         (s_crhph_spafp, hspf_scratch_storage(93)), (s_crhph_spaknd, hspf_scratch_storage(94)), &
         (s_crhph_spivl, hspf_scratch_storage(95)), (s_crhph_spopno, hspf_scratch_storage(96)), &
         (s_crhph_spout, hspf_scratch_storage(97)), (s_crhph_spnund, hspf_scratch_storage(98)), &
         (s_crhph_dumgen, hspf_scratch_storage(99)), (s_crhph_dum1, hspf_scratch_storage(112)), &
         (s_crhph_vol, hspf_scratch_storage(3877)), (s_crhph_vols, hspf_scratch_storage(3879)), &
         (s_crhph_dum2, hspf_scratch_storage(3881)), (s_crhph_volfp, hspf_scratch_storage(4704)), &
         (s_crhph_dum3, hspf_scratch_storage(4705)), (s_crhph_srovol, hspf_scratch_storage(13396)), &
         (s_crhph_erovol, hspf_scratch_storage(13397)), (s_crhph_sovol, hspf_scratch_storage(13398)&
         ), &
         (s_crhph_eovol, hspf_scratch_storage(13403)), (s_crhph_dum4, hspf_scratch_storage(13408)), &
         (s_crhph_ncons, hspf_scratch_storage(13498)), (s_crhph_dum5, hspf_scratch_storage(13499)), &
         (s_crhph_con, hspf_scratch_storage(13869)), (s_crhph_dum6, hspf_scratch_storage(13889)), &
         (s_crhph_cnfp, hspf_scratch_storage(13989)), (s_crhph_dum7, hspf_scratch_storage(13999)), &
         (s_crhph_cfpres, hspf_scratch_storage(14552)), (s_crhph_dum8, hspf_scratch_storage(14553))&
         , &
         (s_crhph_tw, hspf_scratch_storage(14783)), (s_crhph_dum9, hspf_scratch_storage(14784)), &
         (s_crhph_twfp, hspf_scratch_storage(14785)), (s_crhph_dum10, hspf_scratch_storage(14786)), &
         (s_crhph_benrfg, hspf_scratch_storage(19586)), (s_crhph_dum11, hspf_scratch_storage(19587)&
         ), &
         (s_crhph_scrfac, hspf_scratch_storage(19591)), &
         (s_crhph_depcor, hspf_scratch_storage(19592)), &
         (s_crhph_avdepe, hspf_scratch_storage(19593)), (s_crhph_dum12, hspf_scratch_storage(19594)&
         ), &
         (s_crhph_dox, hspf_scratch_storage(19628)), (s_crhph_dum13, hspf_scratch_storage(19629)), &
         (s_crhph_dofp, hspf_scratch_storage(19641)), (s_crhph_dum14, hspf_scratch_storage(19642)), &
         (s_crhph_korea, hspf_scratch_storage(19656)), (s_crhph_dum15, hspf_scratch_storage(19657))&
         , &
         (s_crhph_anaer, hspf_scratch_storage(20014)), (s_crhph_dum16, hspf_scratch_storage(20015))&
         , &
         (s_crhph_decco2, hspf_scratch_storage(20722)), (s_crhph_dum17, hspf_scratch_storage(20723)&
         ), &
         (s_crhph_decfg, hspf_scratch_storage(20981)), (s_crhph_dum18, hspf_scratch_storage(20982))&
         , &
         (s_crhph_pyco2, hspf_scratch_storage(21778)), (s_crhph_zoco2, hspf_scratch_storage(21779))&
         , &
         (s_crhph_baco2, hspf_scratch_storage(21780)), (s_crhph_dum19, hspf_scratch_storage(21781))&
         , &
         (s_crhph_phif, hspf_scratch_storage(21888)), (s_crhph_phifx, hspf_scratch_storage(21898)), &
         (s_crhph_rcphfp, hspf_scratch_storage(21900)), (s_crhph_phcnt, hspf_scratch_storage(21902)&
         ), &
         (s_crhph_alkcon, hspf_scratch_storage(21903)), &
         (s_crhph_cfcinv, hspf_scratch_storage(21904)), &
         (s_crhph_brco2, hspf_scratch_storage(21905)), (s_crhph_phecnt, hspf_scratch_storage(21907)&
         ), &
         (s_crhph_tic, hspf_scratch_storage(21909)), (s_crhph_co2, hspf_scratch_storage(21910)), &
         (s_crhph_ph, hspf_scratch_storage(21911)), (s_crhph_phstx, hspf_scratch_storage(21912)), &
         (s_crhph_satco2, hspf_scratch_storage(21915)), &
         (s_crhph_satcfp, hspf_scratch_storage(21916)), &
         (s_crhph_phcf1, hspf_scratch_storage(21917)), (s_crhph_phcf1x, hspf_scratch_storage(21927)&
         ), &
         (s_crhph_phcf2, hspf_scratch_storage(21929)), (s_crhph_phcf2x, hspf_scratch_storage(21979)&
         ), &
         (s_crhph_phcf3, hspf_scratch_storage(21989)), (s_crhph_phcf3x, hspf_scratch_storage(22024)&
         ), &
         (s_crhph_dumrch, hspf_scratch_storage(22031))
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
   EQUIVALENCE &
         (s_crhrq_hydrfg, hspf_scratch_storage(1)), (s_crhrq_adfg, hspf_scratch_storage(2)), &
         (s_crhrq_consfg, hspf_scratch_storage(3)), (s_crhrq_htfg, hspf_scratch_storage(4)), &
         (s_crhrq_sedfg, hspf_scratch_storage(5)), (s_crhrq_gqfg, hspf_scratch_storage(6)), &
         (s_crhrq_oxfg, hspf_scratch_storage(7)), (s_crhrq_nutfg, hspf_scratch_storage(8)), &
         (s_crhrq_plkfg, hspf_scratch_storage(9)), (s_crhrq_phfg, hspf_scratch_storage(10)), &
         (s_crhrq_acidfg, hspf_scratch_storage(11)), (s_crhrq_dumz, hspf_scratch_storage(12)), &
         (s_crhrq_pflag, hspf_scratch_storage(14)), (s_crhrq_bflag, hspf_scratch_storage(25)), &
         (s_crhrq_dumy, hspf_scratch_storage(36)), (s_crhrq_pivl, hspf_scratch_storage(37)), &
         (s_crhrq_bivl, hspf_scratch_storage(38)), (s_crhrq_pyrend, hspf_scratch_storage(39)), &
         (s_crhrq_byrend, hspf_scratch_storage(40)), (s_crhrq_rchpfg, hspf_scratch_storage(41)), &
         (s_crhrq_rchbfg, hspf_scratch_storage(42)), (s_crhrq_uunits, hspf_scratch_storage(43)), &
         (s_crhrq_iunits, hspf_scratch_storage(44)), (s_crhrq_ounits, hspf_scratch_storage(45)), &
         (s_crhrq_punit, hspf_scratch_storage(46)), (s_crhrq_bunit, hspf_scratch_storage(48)), &
         (s_crhrq_messu, hspf_scratch_storage(50)), (s_crhrq_msgfl, hspf_scratch_storage(51)), &
         (s_crhrq_rchno, hspf_scratch_storage(52)), (s_crhrq_rchid, hspf_scratch_storage(53)), &
         (s_crhrq_delt, hspf_scratch_storage(58)), (s_crhrq_delt60, hspf_scratch_storage(59)), &
         (s_crhrq_delts, hspf_scratch_storage(60)), (s_crhrq_nday, hspf_scratch_storage(61)), &
         (s_crhrq_ndays, hspf_scratch_storage(73)), (s_crhrq_lkfg, hspf_scratch_storage(74)), &
         (s_crhrq_nexits, hspf_scratch_storage(75)), (s_crhrq_hrfg, hspf_scratch_storage(76)), &
         (s_crhrq_dayfg, hspf_scratch_storage(77)), (s_crhrq_stfg, hspf_scratch_storage(78)), &
         (s_crhrq_edayfg, hspf_scratch_storage(79)), (s_crhrq_emonfg, hspf_scratch_storage(80)), &
         (s_crhrq_epyrfg, hspf_scratch_storage(81)), (s_crhrq_ebyrfg, hspf_scratch_storage(82)), &
         (s_crhrq_yr, hspf_scratch_storage(83)), (s_crhrq_mon, hspf_scratch_storage(84)), &
         (s_crhrq_day, hspf_scratch_storage(85)), (s_crhrq_hr, hspf_scratch_storage(86)), &
         (s_crhrq_min, hspf_scratch_storage(87)), (s_crhrq_ivl, hspf_scratch_storage(88)), &
         (s_crhrq_ivl1, hspf_scratch_storage(89)), (s_crhrq_pivlno, hspf_scratch_storage(90)), &
         (s_crhrq_bivlno, hspf_scratch_storage(91)), (s_crhrq_nxtmon, hspf_scratch_storage(92)), &
         (s_crhrq_spafp, hspf_scratch_storage(93)), (s_crhrq_spaknd, hspf_scratch_storage(94)), &
         (s_crhrq_spivl, hspf_scratch_storage(95)), (s_crhrq_spopno, hspf_scratch_storage(96)), &
         (s_crhrq_spout, hspf_scratch_storage(97)), (s_crhrq_spnund, hspf_scratch_storage(98)), &
         (s_crhrq_dumgen, hspf_scratch_storage(99)), (s_crhrq_dum1, hspf_scratch_storage(112)), &
         (s_crhrq_vol, hspf_scratch_storage(3877)), (s_crhrq_vols, hspf_scratch_storage(3879)), &
         (s_crhrq_dum2, hspf_scratch_storage(3881)), (s_crhrq_avdep, hspf_scratch_storage(4593)), &
         (s_crhrq_dum3, hspf_scratch_storage(4594)), (s_crhrq_avvel, hspf_scratch_storage(4597)), &
         (s_crhrq_dum4, hspf_scratch_storage(4598)), (s_crhrq_volfp, hspf_scratch_storage(4704)), &
         (s_crhrq_dum5, hspf_scratch_storage(4705)), (s_crhrq_avdfp, hspf_scratch_storage(5307)), &
         (s_crhrq_dum6, hspf_scratch_storage(5308)), (s_crhrq_avvfp, hspf_scratch_storage(5311)), &
         (s_crhrq_dum7, hspf_scratch_storage(5312)), (s_crhrq_tw, hspf_scratch_storage(14783)), &
         (s_crhrq_dum8, hspf_scratch_storage(14784)), (s_crhrq_twfp, hspf_scratch_storage(14785)), &
         (s_crhrq_dum9, hspf_scratch_storage(14786)), (s_crhrq_benrfg, hspf_scratch_storage(19586))&
         , &
         (s_crhrq_scrvel, hspf_scratch_storage(19587)), &
         (s_crhrq_scrmul, hspf_scratch_storage(19588)), &
         (s_crhrq_rqflid, hspf_scratch_storage(19589)), &
         (s_crhrq_scrfac, hspf_scratch_storage(19591)), &
         (s_crhrq_depcor, hspf_scratch_storage(19592)), &
         (s_crhrq_avdepe, hspf_scratch_storage(19593)), &
         (s_crhrq_avvele, hspf_scratch_storage(19594)), (s_crhrq_dum10, hspf_scratch_storage(19595)&
         ), &
         (s_crhrq_supsat, hspf_scratch_storage(19614)), (s_crhrq_dum11, hspf_scratch_storage(19615)&
         ), &
         (s_crhrq_dox, hspf_scratch_storage(19628)), (s_crhrq_bod, hspf_scratch_storage(19629)), &
         (s_crhrq_oxst2, hspf_scratch_storage(19630)), (s_crhrq_satdo, hspf_scratch_storage(19640))&
         , &
         (s_crhrq_dum12, hspf_scratch_storage(19641)), (s_crhrq_oxcf3, hspf_scratch_storage(19718))&
         , &
         (s_crhrq_dum13, hspf_scratch_storage(19763)), (s_crhrq_tamfg, hspf_scratch_storage(19922))&
         , &
         (s_crhrq_no2fg, hspf_scratch_storage(19923)), (s_crhrq_po4fg, hspf_scratch_storage(19924))&
         , &
         (s_crhrq_amvfg, hspf_scratch_storage(19925)), (s_crhrq_denfg, hspf_scratch_storage(19926))&
         , &
         (s_crhrq_adnhfg, hspf_scratch_storage(19927)), &
         (s_crhrq_adpofg, hspf_scratch_storage(19928)), &
         (s_crhrq_dum14, hspf_scratch_storage(19929)), (s_crhrq_no3, hspf_scratch_storage(20040)), &
         (s_crhrq_tam, hspf_scratch_storage(20041)), (s_crhrq_no2, hspf_scratch_storage(20042)), &
         (s_crhrq_po4, hspf_scratch_storage(20043)), (s_crhrq_nh4, hspf_scratch_storage(20044)), &
         (s_crhrq_nh3, hspf_scratch_storage(20045)), (s_crhrq_dum15, hspf_scratch_storage(20046)), &
         (s_crhrq_rno3, hspf_scratch_storage(20052)), (s_crhrq_rtam, hspf_scratch_storage(20053)), &
         (s_crhrq_rno2, hspf_scratch_storage(20054)), (s_crhrq_rpo4, hspf_scratch_storage(20055)), &
         (s_crhrq_rnh4, hspf_scratch_storage(20056)), (s_crhrq_rnh3, hspf_scratch_storage(20057)), &
         (s_crhrq_rsnh4, hspf_scratch_storage(20058)), (s_crhrq_rspo4, hspf_scratch_storage(20070))&
         , &
         (s_crhrq_nust, hspf_scratch_storage(20082)), (s_crhrq_dumrch, hspf_scratch_storage(20102))
   EQUIVALENCE &
         (s_crhse_hydrfg, hspf_scratch_storage(1)), (s_crhse_adfg, hspf_scratch_storage(2)), &
         (s_crhse_consfg, hspf_scratch_storage(3)), (s_crhse_htfg, hspf_scratch_storage(4)), &
         (s_crhse_sedfg, hspf_scratch_storage(5)), (s_crhse_gqfg, hspf_scratch_storage(6)), &
         (s_crhse_oxfg, hspf_scratch_storage(7)), (s_crhse_nutfg, hspf_scratch_storage(8)), &
         (s_crhse_plkfg, hspf_scratch_storage(9)), (s_crhse_phfg, hspf_scratch_storage(10)), &
         (s_crhse_acidfg, hspf_scratch_storage(11)), (s_crhse_dumz, hspf_scratch_storage(12)), &
         (s_crhse_pflag, hspf_scratch_storage(14)), (s_crhse_bflag, hspf_scratch_storage(25)), &
         (s_crhse_dumy, hspf_scratch_storage(36)), (s_crhse_pivl, hspf_scratch_storage(37)), &
         (s_crhse_bivl, hspf_scratch_storage(38)), (s_crhse_pyrend, hspf_scratch_storage(39)), &
         (s_crhse_byrend, hspf_scratch_storage(40)), (s_crhse_rchpfg, hspf_scratch_storage(41)), &
         (s_crhse_rchbfg, hspf_scratch_storage(42)), (s_crhse_uunits, hspf_scratch_storage(43)), &
         (s_crhse_iunits, hspf_scratch_storage(44)), (s_crhse_ounits, hspf_scratch_storage(45)), &
         (s_crhse_punit, hspf_scratch_storage(46)), (s_crhse_bunit, hspf_scratch_storage(48)), &
         (s_crhse_messu, hspf_scratch_storage(50)), (s_crhse_msgfl, hspf_scratch_storage(51)), &
         (s_crhse_rchno, hspf_scratch_storage(52)), (s_crhse_rchid, hspf_scratch_storage(53)), &
         (s_crhse_delt, hspf_scratch_storage(58)), (s_crhse_delt60, hspf_scratch_storage(59)), &
         (s_crhse_delts, hspf_scratch_storage(60)), (s_crhse_nday, hspf_scratch_storage(61)), &
         (s_crhse_ndays, hspf_scratch_storage(73)), (s_crhse_lkfg, hspf_scratch_storage(74)), &
         (s_crhse_nexits, hspf_scratch_storage(75)), (s_crhse_hrfg, hspf_scratch_storage(76)), &
         (s_crhse_dayfg, hspf_scratch_storage(77)), (s_crhse_stfg, hspf_scratch_storage(78)), &
         (s_crhse_edayfg, hspf_scratch_storage(79)), (s_crhse_emonfg, hspf_scratch_storage(80)), &
         (s_crhse_epyrfg, hspf_scratch_storage(81)), (s_crhse_ebyrfg, hspf_scratch_storage(82)), &
         (s_crhse_yr, hspf_scratch_storage(83)), (s_crhse_mon, hspf_scratch_storage(84)), &
         (s_crhse_day, hspf_scratch_storage(85)), (s_crhse_hr, hspf_scratch_storage(86)), &
         (s_crhse_min, hspf_scratch_storage(87)), (s_crhse_ivl, hspf_scratch_storage(88)), &
         (s_crhse_ivl1, hspf_scratch_storage(89)), (s_crhse_pivlno, hspf_scratch_storage(90)), &
         (s_crhse_bivlno, hspf_scratch_storage(91)), (s_crhse_nxtmon, hspf_scratch_storage(92)), &
         (s_crhse_spafp, hspf_scratch_storage(93)), (s_crhse_spaknd, hspf_scratch_storage(94)), &
         (s_crhse_spivl, hspf_scratch_storage(95)), (s_crhse_spopno, hspf_scratch_storage(96)), &
         (s_crhse_spout, hspf_scratch_storage(97)), (s_crhse_spnund, hspf_scratch_storage(98)), &
         (s_crhse_dumgen, hspf_scratch_storage(99)), (s_crhse_dum1, hspf_scratch_storage(112)), &
         (s_crhse_aux3fg, hspf_scratch_storage(2351)), (s_crhse_dum2, hspf_scratch_storage(2352)), &
         (s_crhse_delth, hspf_scratch_storage(2856)), (s_crhse_db50, hspf_scratch_storage(2857)), &
         (s_crhse_dum3, hspf_scratch_storage(2858)), (s_crhse_len, hspf_scratch_storage(3861)), &
         (s_crhse_stcor, hspf_scratch_storage(3862)), (s_crhse_slope, hspf_scratch_storage(3863)), &
         (s_crhse_dum4, hspf_scratch_storage(3864)), (s_crhse_vol, hspf_scratch_storage(3877)), &
         (s_crhse_vols, hspf_scratch_storage(3879)), (s_crhse_dum5, hspf_scratch_storage(3881)), &
         (s_crhse_avdep, hspf_scratch_storage(4593)), (s_crhse_twid, hspf_scratch_storage(4594)), &
         (s_crhse_hrad, hspf_scratch_storage(4595)), (s_crhse_dum6, hspf_scratch_storage(4596)), &
         (s_crhse_avvel, hspf_scratch_storage(4597)), (s_crhse_dum7, hspf_scratch_storage(4598)), &
         (s_crhse_tau, hspf_scratch_storage(4600)), (s_crhse_ro, hspf_scratch_storage(4601)), &
         (s_crhse_dum8, hspf_scratch_storage(4602)), (s_crhse_volfp, hspf_scratch_storage(4704)), &
         (s_crhse_dum9, hspf_scratch_storage(4705)), (s_crhse_avdfp, hspf_scratch_storage(5307)), &
         (s_crhse_twidfp, hspf_scratch_storage(5308)), (s_crhse_hradfp, hspf_scratch_storage(5309))&
         , &
         (s_crhse_dum10, hspf_scratch_storage(5310)), (s_crhse_avvfp, hspf_scratch_storage(5311)), &
         (s_crhse_dum11, hspf_scratch_storage(5312)), (s_crhse_taufp, hspf_scratch_storage(5314)), &
         (s_crhse_rofp, hspf_scratch_storage(5315)), (s_crhse_dum12, hspf_scratch_storage(5316)), &
         (s_crhse_srovol, hspf_scratch_storage(13396)), &
         (s_crhse_erovol, hspf_scratch_storage(13397)), &
         (s_crhse_sovol, hspf_scratch_storage(13398)), (s_crhse_eovol, hspf_scratch_storage(13403))&
         , &
         (s_crhse_dum13, hspf_scratch_storage(13408)), (s_crhse_tw, hspf_scratch_storage(14783)), &
         (s_crhse_dum14, hspf_scratch_storage(14784)), (s_crhse_twfp, hspf_scratch_storage(14785)), &
         (s_crhse_dum15, hspf_scratch_storage(14786)), (s_crhse_sdif, hspf_scratch_storage(14873)), &
         (s_crhse_sdiffp, hspf_scratch_storage(14893)), &
         (s_crhse_rcsdfp, hspf_scratch_storage(14896)), &
         (s_crhse_sandfg, hspf_scratch_storage(14900)), (s_crhse_sdpm, hspf_scratch_storage(14901))&
         , &
         (s_crhse_bedwid, hspf_scratch_storage(14919)), &
         (s_crhse_bedwrn, hspf_scratch_storage(14920)), &
         (s_crhse_por, hspf_scratch_storage(14921)), (s_crhse_db50e, hspf_scratch_storage(14922)), &
         (s_crhse_db50m, hspf_scratch_storage(14923)), (s_crhse_wsande, hspf_scratch_storage(14924)&
         ), &
         (s_crhse_sdwct1, hspf_scratch_storage(14925)), &
         (s_crhse_sdwct2, hspf_scratch_storage(14931)), &
         (s_crhse_sdecnt, hspf_scratch_storage(14933)), &
         (s_crhse_dumrsd, hspf_scratch_storage(14936)), &
         (s_crhse_sdst, hspf_scratch_storage(14937)), (s_crhse_rsed, hspf_scratch_storage(14967)), &
         (s_crhse_ssed, hspf_scratch_storage(14977)), (s_crhse_tsed, hspf_scratch_storage(14981)), &
         (s_crhse_beddep, hspf_scratch_storage(14984)), &
         (s_crhse_rsedfp, hspf_scratch_storage(14985)), &
         (s_crhse_ssedfp, hspf_scratch_storage(14995)), &
         (s_crhse_tsedfp, hspf_scratch_storage(14999)), &
         (s_crhse_bddpfp, hspf_scratch_storage(15002)), (s_crhse_sdcf1, hspf_scratch_storage(15003)&
         ), &
         (s_crhse_sdcf2, hspf_scratch_storage(15023)), (s_crhse_depsfp, hspf_scratch_storage(15043)&
         ), &
         (s_crhse_rosdfp, hspf_scratch_storage(15047)), (s_crhse_sdcf3, hspf_scratch_storage(15051)&
         ), &
         (s_crhse_osedfp, hspf_scratch_storage(15151)), &
         (s_crhse_dumrch, hspf_scratch_storage(15171))
   EQUIVALENCE &
         (s_crhsh_hydrfg, hspf_scratch_storage(1)), (s_crhsh_adfg, hspf_scratch_storage(2)), &
         (s_crhsh_consfg, hspf_scratch_storage(3)), (s_crhsh_htfg, hspf_scratch_storage(4)), &
         (s_crhsh_sedfg, hspf_scratch_storage(5)), (s_crhsh_gqfg, hspf_scratch_storage(6)), &
         (s_crhsh_oxfg, hspf_scratch_storage(7)), (s_crhsh_nutfg, hspf_scratch_storage(8)), &
         (s_crhsh_plkfg, hspf_scratch_storage(9)), (s_crhsh_phfg, hspf_scratch_storage(10)), &
         (s_crhsh_acidfg, hspf_scratch_storage(11)), (s_crhsh_dumz, hspf_scratch_storage(12)), &
         (s_crhsh_pflag, hspf_scratch_storage(14)), (s_crhsh_bflag, hspf_scratch_storage(25)), &
         (s_crhsh_dumy, hspf_scratch_storage(36)), (s_crhsh_pivl, hspf_scratch_storage(37)), &
         (s_crhsh_bivl, hspf_scratch_storage(38)), (s_crhsh_pyrend, hspf_scratch_storage(39)), &
         (s_crhsh_byrend, hspf_scratch_storage(40)), (s_crhsh_rchpfg, hspf_scratch_storage(41)), &
         (s_crhsh_rchbfg, hspf_scratch_storage(42)), (s_crhsh_uunits, hspf_scratch_storage(43)), &
         (s_crhsh_iunits, hspf_scratch_storage(44)), (s_crhsh_ounits, hspf_scratch_storage(45)), &
         (s_crhsh_punit, hspf_scratch_storage(46)), (s_crhsh_bunit, hspf_scratch_storage(48)), &
         (s_crhsh_messu, hspf_scratch_storage(50)), (s_crhsh_msgfl, hspf_scratch_storage(51)), &
         (s_crhsh_rchno, hspf_scratch_storage(52)), (s_crhsh_rchid, hspf_scratch_storage(53)), &
         (s_crhsh_delt, hspf_scratch_storage(58)), (s_crhsh_delt60, hspf_scratch_storage(59)), &
         (s_crhsh_delts, hspf_scratch_storage(60)), (s_crhsh_nday, hspf_scratch_storage(61)), &
         (s_crhsh_ndays, hspf_scratch_storage(73)), (s_crhsh_lkfg, hspf_scratch_storage(74)), &
         (s_crhsh_nexits, hspf_scratch_storage(75)), (s_crhsh_hrfg, hspf_scratch_storage(76)), &
         (s_crhsh_dayfg, hspf_scratch_storage(77)), (s_crhsh_stfg, hspf_scratch_storage(78)), &
         (s_crhsh_edayfg, hspf_scratch_storage(79)), (s_crhsh_emonfg, hspf_scratch_storage(80)), &
         (s_crhsh_epyrfg, hspf_scratch_storage(81)), (s_crhsh_ebyrfg, hspf_scratch_storage(82)), &
         (s_crhsh_yr, hspf_scratch_storage(83)), (s_crhsh_mon, hspf_scratch_storage(84)), &
         (s_crhsh_day, hspf_scratch_storage(85)), (s_crhsh_hr, hspf_scratch_storage(86)), &
         (s_crhsh_min, hspf_scratch_storage(87)), (s_crhsh_ivl, hspf_scratch_storage(88)), &
         (s_crhsh_ivl1, hspf_scratch_storage(89)), (s_crhsh_pivlno, hspf_scratch_storage(90)), &
         (s_crhsh_bivlno, hspf_scratch_storage(91)), (s_crhsh_nxtmon, hspf_scratch_storage(92)), &
         (s_crhsh_spafp, hspf_scratch_storage(93)), (s_crhsh_spaknd, hspf_scratch_storage(94)), &
         (s_crhsh_spivl, hspf_scratch_storage(95)), (s_crhsh_spopno, hspf_scratch_storage(96)), &
         (s_crhsh_spout, hspf_scratch_storage(97)), (s_crhsh_spnund, hspf_scratch_storage(98)), &
         (s_crhsh_dumgen, hspf_scratch_storage(99)), (s_crhsh_dum1, hspf_scratch_storage(112)), &
         (s_crhsh_twid, hspf_scratch_storage(4594)), (s_crhsh_dum2, hspf_scratch_storage(4595)), &
         (s_crhsh_solrad, hspf_scratch_storage(14504)), (s_crhsh_dum3, hspf_scratch_storage(14505))&
         , &
         (s_crhsh_dsolar, hspf_scratch_storage(14509)), (s_crhsh_dum4, hspf_scratch_storage(14510))&
         , &
         (s_crhsh_shdfac, hspf_scratch_storage(14787)), (s_crhsh_dum5, hspf_scratch_storage(14788))&
         , &
         (s_crhsh_topfl, hspf_scratch_storage(22594)), (s_crhsh_vegfl, hspf_scratch_storage(22595))&
         , &
         (s_crhsh_nssp, hspf_scratch_storage(22596)), (s_crhsh_tsa, hspf_scratch_storage(22597)), &
         (s_crhsh_disl, hspf_scratch_storage(25597)), (s_crhsh_disr, hspf_scratch_storage(28097)), &
         (s_crhsh_widl, hspf_scratch_storage(30597)), (s_crhsh_widr, hspf_scratch_storage(33097)), &
         (s_crhsh_habsl, hspf_scratch_storage(35597)), (s_crhsh_habsr, hspf_scratch_storage(38097))&
         , &
         (s_crhsh_hdeml, hspf_scratch_storage(40597)), (s_crhsh_hdemr, hspf_scratch_storage(43097))&
         , &
         (s_crhsh_latdeg, hspf_scratch_storage(45597)), &
         (s_crhsh_londeg, hspf_scratch_storage(45598)), &
         (s_crhsh_lonstd, hspf_scratch_storage(45599)), (s_crhsh_denl, hspf_scratch_storage(45600))&
         , &
         (s_crhsh_denr, hspf_scratch_storage(48100)), (s_crhsh_nvpl, hspf_scratch_storage(50600)), &
         (s_crhsh_nvpr, hspf_scratch_storage(50850)), (s_crhsh_jday, hspf_scratch_storage(51100)), &
         (s_crhsh_latrad, hspf_scratch_storage(51101)), (s_crhsh_so, hspf_scratch_storage(51102)), &
         (s_crhsh_tsal, hspf_scratch_storage(51352)), (s_crhsh_tsar, hspf_scratch_storage(51602)), &
         (s_crhsh_skop, hspf_scratch_storage(51852)), (s_crhsh_vsal, hspf_scratch_storage(52102)), &
         (s_crhsh_vsar, hspf_scratch_storage(52352)), (s_crhsh_dlt1, hspf_scratch_storage(52602)), &
         (s_crhsh_dec, hspf_scratch_storage(52603)), (s_crhsh_hfdlt, hspf_scratch_storage(52604)), &
         (s_crhsh_df, hspf_scratch_storage(52605)), (s_crhsh_dumrch, hspf_scratch_storage(52606))
   EQUIVALENCE &
         (s_ctslx_dum0, hspf_scratch_storage(1)), (s_ctslx_dsdsno, hspf_scratch_storage(376)), &
         (s_ctslx_lblsz, hspf_scratch_storage(377)), (s_ctslx_dsfrec, hspf_scratch_storage(378)), &
         (s_ctslx_dslrec, hspf_scratch_storage(379)), (s_ctslx_vofrwd, hspf_scratch_storage(380)), &
         (s_ctslx_voyear, hspf_scratch_storage(381)), (s_ctslx_lastyr, hspf_scratch_storage(382)), &
         (s_ctslx_dssec, hspf_scratch_storage(383)), (s_ctslx_baseyr, hspf_scratch_storage(384)), &
         (s_ctslx_vokey, hspf_scratch_storage(385)), (s_ctslx_keys, hspf_scratch_storage(386)), &
         (s_ctslx_name, hspf_scratch_storage(486)), (s_ctslx_units, hspf_scratch_storage(488)), &
         (s_ctslx_dscmpr, hspf_scratch_storage(489)), (s_ctslx_yearor, hspf_scratch_storage(490)), &
         (s_ctslx_obstim, hspf_scratch_storage(491)), (s_ctslx_sta, hspf_scratch_storage(492)), &
         (s_ctslx_locatn, hspf_scratch_storage(494)), (s_ctslx_gapcod, hspf_scratch_storage(504)), &
         (s_ctslx_dsdelt, hspf_scratch_storage(505)), (s_ctslx_nmems, hspf_scratch_storage(506)), &
         (s_ctslx_memnam, hspf_scratch_storage(507)), (s_ctslx_msub, hspf_scratch_storage(547)), &
         (s_ctslx_mkind, hspf_scratch_storage(567)), (s_ctslx_fmt, hspf_scratch_storage(587)), &
         (s_ctslx_duml, hspf_scratch_storage(607)), (s_ctslx_dum1, hspf_scratch_storage(632))
   EQUIVALENCE &
         (s_cwork_asvec, hspf_scratch_storage(1)), (s_cwork_wrkspa, hspf_scratch_storage(500001))
   EQUIVALENCE &
         (tss_amode, hspf_scratch_storage(1)), (tss_ncomps, hspf_scratch_storage(2)), &
         (tss_volcod, hspf_scratch_storage(3)), (tss_file, hspf_scratch_storage(4)), &
         (tss_deltat, hspf_scratch_storage(5)), (tss_frec, hspf_scratch_storage(6)), &
         (tss_lrec, hspf_scratch_storage(7)), (tss_compr, hspf_scratch_storage(8)), &
         (tss_totcom, hspf_scratch_storage(9)), (tss_fmtcls, hspf_scratch_storage(10)), &
         (tss_begyr, hspf_scratch_storage(11)), (tss_tendr, hspf_scratch_storage(12)), &
         (tss_lgap, hspf_scratch_storage(13)), (tss_tgap, hspf_scratch_storage(14)), &
         (tss_gapval, hspf_scratch_storage(15)), (tss_ltrnfg, hspf_scratch_storage(16)), &
         (tss_votsb, hspf_scratch_storage(17)), (tss_volfrm, hspf_scratch_storage(18)), &
         (tss_votfrm, hspf_scratch_storage(19)), (tss_bcwbti, hspf_scratch_storage(20)), &
         (tss_bcwnov, hspf_scratch_storage(21)), (tss_inpstr, hspf_scratch_storage(22)), &
         (tss_endf, hspf_scratch_storage(23)), (tss_year, hspf_scratch_storage(24)), &
         (tss_mo, hspf_scratch_storage(25)), (tss_day, hspf_scratch_storage(26)), &
         (tss_lpyrfg, hspf_scratch_storage(27)), (tss_nrem, hspf_scratch_storage(28)), &
         (tss_tyrend, hspf_scratch_storage(29)), (tss_frmtim, hspf_scratch_storage(30)), &
         (tss_tzero, hspf_scratch_storage(31)), (tss_tlast, hspf_scratch_storage(32)), &
         (tss_ucnt, hspf_scratch_storage(33)), (tss_zcnt, hspf_scratch_storage(34)), &
         (tss_vopadr, hspf_scratch_storage(35)), (tss_offset, hspf_scratch_storage(55)), &
         (tss_stkind, hspf_scratch_storage(75)), (tss_sttran, hspf_scratch_storage(95)), &
         (tss_inmode, hspf_scratch_storage(115)), (tss_a, hspf_scratch_storage(135)), &
         (tss_b, hspf_scratch_storage(155)), (tss_pvar, hspf_scratch_storage(175)), &
         (tss_inpdat, hspf_scratch_storage(195)), (tss_svol, hspf_scratch_storage(201)), &
         (tss_snum, hspf_scratch_storage(203)), (tss_sgrpn, hspf_scratch_storage(204)), &
         (tss_smemn, hspf_scratch_storage(206)), (tss_smemsb, hspf_scratch_storage(208)), &
         (tss_aratio, hspf_scratch_storage(210)), (tss_tvol, hspf_scratch_storage(211)), &
         (tss_tnum, hspf_scratch_storage(213)), (tss_tgrpn, hspf_scratch_storage(214)), &
         (tss_tmemn, hspf_scratch_storage(216)), (tss_tmemsb, hspf_scratch_storage(218)), &
         (tss_dummf, hspf_scratch_storage(220)), (tss_dumfil, hspf_scratch_storage(221)), &
         (tss_seqfl, hspf_scratch_storage(222)), (tss_xold, hspf_scratch_storage(223)), &
         (tss_xnew, hspf_scratch_storage(243)), (tss_xvar, hspf_scratch_storage(263)), &
         (tss_xzero, hspf_scratch_storage(283)), (tss_xlast, hspf_scratch_storage(303)), &
         (tss_txold, hspf_scratch_storage(323)), (tss_txnew, hspf_scratch_storage(324)), &
         (tss_txvar, hspf_scratch_storage(325)), (tss_rratio, hspf_scratch_storage(326)), &
         (tss_ratio, hspf_scratch_storage(327)), (tss_suitfg, hspf_scratch_storage(328)), &
         (tss_testfg, hspf_scratch_storage(329)), (tss_uflag, hspf_scratch_storage(330)), &
         (tss_zflag, hspf_scratch_storage(331)), (tss_undef, hspf_scratch_storage(332)), &
         (tss_dumext, hspf_scratch_storage(333)), (tss_msgfl, hspf_scratch_storage(346)), &
         (tss_messu, hspf_scratch_storage(347)), (tss_knt, hspf_scratch_storage(348)), &
         (tss_dumerr, hspf_scratch_storage(349)), (tss_tbuff, hspf_scratch_storage(385)), &
         (tss_tssfl, hspf_scratch_storage(930)), (tss_badr, hspf_scratch_storage(931)), &
         (tss_blen, hspf_scratch_storage(932)), (tss_cwf, hspf_scratch_storage(933)), &
         (tss_forflg, hspf_scratch_storage(934)), (tss_bmtflg, hspf_scratch_storage(935)), &
         (tss_extf, hspf_scratch_storage(936)), (tss_reclt, hspf_scratch_storage(937)), &
         (tss_trcno, hspf_scratch_storage(938)), (tss_vobuff, hspf_scratch_storage(939)), &
         (tss_endbuf, hspf_scratch_storage(940))
   EQUIVALENCE &
         (tss_bcw, tss_bcwbti), (tss_amode, tss_instr(1)), (tss_ctypi(1), tss_frec), (tss_votsb, &
         tss_crdseq(1)), &
         (tss_tzero, tss_oldoff), (tss_ucnt, tss_crdno), (tss_amode, tss_asvec(1)), (tss_compr, &
         tss_qlfg), &
         (tss_lpyrfg, tss_aggrfg), (tss_crdval(1), tss_tbuff(1))
   EQUIVALENCE(s_cbmpr_asvec, s_cbmpr_bmpid(1)), (s_cbmpr_unit, s_cbmpr_uunits), (s_cbmpr_timfg, &
         s_cbmpr_hrfg), (s_cbmpr_datim, s_cbmpr_yr), (s_cbmpr_ivol, s_cbmpr_hyif(1)), (&
         s_cbmpr_civol, &
         s_cbmpr_hyifc(1, 1)), (s_cbmpr_rovol, s_cbmpr_hyof(1)), (s_cbmpr_crovol, &
         s_cbmpr_hyofc(1, 1)), (s_cbmpr_rmvol, s_cbmpr_hyrf(1)), (s_cbmpr_crmvol, s_cbmpr_hyrfc(1, &
         1)), (s_cbmpr_icon, s_cbmpr_cnif(1, 1)), (s_cbmpr_rocon, s_cbmpr_cnof(1, 1)), (&
         s_cbmpr_rmcon, &
         s_cbmpr_cnrf(1, 1)), (s_cbmpr_iheat, s_cbmpr_htif(1)), (s_cbmpr_roheat, &
         s_cbmpr_htof(1)), (s_cbmpr_rmheat, s_cbmpr_htrf(1)), (s_cbmpr_ised, s_cbmpr_sdif(1, 1)), (&
         s_cbmpr_rosed, s_cbmpr_sdof(1, 1)), (s_cbmpr_rmsed, s_cbmpr_sdrf(1, 1)), (s_cbmpr_idqal, &
         s_cbmpr_gqdif(1, 1)), (s_cbmpr_isqal, s_cbmpr_gqsif(1, 1, 1)), (s_cbmpr_rodqal, &
         s_cbmpr_gqdof(1, 1))
   EQUIVALENCE(s_cbmpr_rosqal, s_cbmpr_gqsof(1, 1, 1)), (s_cbmpr_rmdqal, s_cbmpr_gqdrf(1, 1)), (&
         s_cbmpr_rmsqal, s_cbmpr_gqsrf(1, 1, 1)), (s_cbmpr_iox, s_cbmpr_oxif(1, 1)), (s_cbmpr_roox, &
         s_cbmpr_oxof(1, 1)), (s_cbmpr_rmox, s_cbmpr_oxrf(1, 1)), (s_cbmpr_idnut, s_cbmpr_dnuif(1, &
         1)), (s_cbmpr_isnut, s_cbmpr_snuif(1, 1, 1)), (s_cbmpr_rodnut, s_cbmpr_dnuof(1, 1)), (&
         s_cbmpr_rosnut&
         , s_cbmpr_snuof(1, 1, 1)), (s_cbmpr_rmdnut, s_cbmpr_dnurf(1, 1)), (s_cbmpr_rmsnut, &
         s_cbmpr_snurf(1, &
         1, 1)), (s_cbmpr_iplk, s_cbmpr_pkif(1, 1)), (s_cbmpr_roplk, s_cbmpr_pkof(1, 1)), (&
         s_cbmpr_rmplk, &
         s_cbmpr_pkrf(1, 1)), (s_cbmpr_iph, &
         s_cbmpr_phif(1, 1)), (s_cbmpr_roph, s_cbmpr_phof(1, 1)), (s_cbmpr_rmph, s_cbmpr_phrf(1, 1)&
         ), (&
         s_cbmpr_iacid, s_cbmpr_acif(1, 1)), (s_cbmpr_roacid, s_cbmpr_acof(1, 1))
   EQUIVALENCE(s_cbmpr_rmacid, s_cbmpr_acrf(1, 1))
   EQUIVALENCE(s_ccopy_asvec, s_ccopy_copyno), (s_ccopy_numbr, s_ccopy_npt), (s_ccopy_datim, &
         s_ccopy_yr)
   EQUIVALENCE(s_cdisp_asvec, s_cdisp_title(1)), (s_cdisp_info1, s_cdisp_title(1)), (s_cdisp_info2, &
         s_cdisp_a), (s_cdisp_datim, s_cdisp_yr)
   EQUIVALENCE(s_cdura_asvec, s_cdura_title(1)), (s_cdura_gendat, s_cdura_title(1)), (s_cdura_datim&
         , &
         s_cdura_yr), (s_cdura_season, s_cdura_sesons(1)), (s_cdura_lgtnw1, s_cdura_lgtnw)
   EQUIVALENCE(s_cgene_asvec, s_cgene_messu), (s_cgene_datim, s_cgene_yr)
   EQUIVALENCE(s_cilge_asvec, s_cilge_airtfg), (s_cilge_unit, s_cilge_uunits), (s_cilge_timfg, &
         s_cilge_hrfg), (s_cilge_datim, s_cilge_yr)
   EQUIVALENCE(s_cilig_asvec, s_cilig_airtfg), (s_cilig_unit, s_cilig_uunits), (s_cilig_timfg, &
         s_cilig_hrfg), (s_cilig_datim, s_cilig_yr), (s_cilig_wyield, s_cilig_sncf1(4, 1)), (&
         s_cilig_surli, &
         s_cilig_iwif(1)), (s_cilig_suro, s_cilig_iwcf1(2, 1)), (s_cilig_igst1, &
         s_cilig_sotmp), (s_cilig_igst1x, s_cilig_sotfp), (s_cilig_soht, s_cilig_igcf1(1, 1)), (&
         s_cilig_sodoxm, s_cilig_igcf1(2, 1)), (s_cilig_soco2m, s_cilig_igcf1(3, 1)), (&
         s_cilig_igcf1x, &
         s_cilig_sohtfp)
   EQUIVALENCE(s_ciliq_asvec, s_ciliq_airtfg), (s_ciliq_unit, s_ciliq_uunits), (s_ciliq_timfg, &
         s_ciliq_hrfg), (s_ciliq_datim, s_ciliq_yr), (s_ciliq_prec, s_ciliq_snif), (s_ciliq_surli, &
         s_ciliq_iwif(1)), (s_ciliq_suro, s_ciliq_iwcf1(2, 1)), (s_ciliq_slsld, s_ciliq_sldif(1)), &
         (s_ciliq_sosld, s_ciliq_sdcf1(1)), (s_ciliq_sliqo, s_ciliq_iqif(1, 1)), (s_ciliq_soqs, &
         s_ciliq_iqcf1(1, 1)), (s_ciliq_soqo, s_ciliq_iqcf2(1, 1)), (s_ciliq_iqaddr, s_ciliq_iqcf3(&
         1, 1)), (&
         s_ciliq_iqadwt, s_ciliq_iqcf4(1, 1))
   EQUIVALENCE(s_ciliw_asvec, s_ciliw_airtfg), (s_ciliw_unit, s_ciliw_uunits), (s_ciliw_timfg, &
         s_ciliw_hrfg), (s_ciliw_datim, s_ciliw_yr), (s_ciliw_prec, s_ciliw_snif), (s_ciliw_wyield, &
         s_ciliw_sncf1(4, 1)), (s_ciliw_surli, s_ciliw_iwif(1)), (s_ciliw_iwpm1, s_ciliw_csnofg), (&
         s_ciliw_iwpm2, s_ciliw_lsur), (s_ciliw_iwpm3, s_ciliw_petmax), (s_ciliw_iwst1, &
         s_ciliw_rets), (s_ciliw_imps, s_ciliw_iwst3), (s_ciliw_supy, s_ciliw_iwcf1(1, 1)), (&
         s_ciliw_suro, &
         s_ciliw_iwcf1(2, 1)), (s_ciliw_pet, s_ciliw_iwcf1(3, 1)), (s_ciliw_impev, &
         s_ciliw_iwcf1(4, 1)), (s_ciliw_watin, s_ciliw_iwcf2(1, 1)), (s_ciliw_watdif, s_ciliw_iwcf2&
         (2, 1))
   EQUIVALENCE(s_cilsl_asvec, s_cilsl_airtfg), (s_cilsl_unit, s_cilsl_uunits), (s_cilsl_timfg, &
         s_cilsl_hrfg), (s_cilsl_datim, s_cilsl_yr), (s_cilsl_prec, s_cilsl_snif), (s_cilsl_suro, &
         s_cilsl_iwcf1(2, 1)), (s_cilsl_slsld, s_cilsl_sldif(1)), (s_cilsl_sldpm1, s_cilsl_vasdfg), &
         (s_cilsl_sosld, s_cilsl_sdcf1(1))
   EQUIVALENCE(s_cmosv_osv(1), s_cmosv_osvr(1)), (s_cmosv_osv(1), s_cmosv_asvec(1))
   EQUIVALENCE(s_cmuts_asvec, s_cmuts_mutfl), (s_cmuts_mutinf, s_cmuts_mutfl), (s_cmuts_datim, &
         s_cmuts_yr)
   EQUIVALENCE(s_cplat_asvec, s_cplat_airtfg), (s_cplat_unit, s_cplat_uunits), (s_cplat_timfg, &
         s_cplat_hrfg), (s_cplat_datim, s_cplat_yr)
   EQUIVALENCE(s_cplms_asvec, s_cplms_airtfg), (s_cplms_unit, s_cplms_uunits), (s_cplms_timfg, &
         s_cplms_hrfg), (s_cplms_datim, s_cplms_yr), (s_cplms_suro, s_cplms_pwcf1(2, 1)), (&
         s_cplms_ifwo, &
         s_cplms_pwcf1(3, 1)), (s_cplms_agwo, s_cplms_pwcf1(4, 1)), (s_cplms_igwi, &
         s_cplms_pwcf1(6, 1)), (s_cplms_ifwi, s_cplms_pwcf5(1, 1)), (s_cplms_uzi, s_cplms_pwcf5(2, &
         1)), (s_cplms_infil, s_cplms_pwcf5(3, 1)), (s_cplms_perc, s_cplms_pwcf5(4, 1)), (&
         s_cplms_agwi, &
         s_cplms_pwcf5(6, 1)), (s_cplms_mstpm, s_cplms_slmpf)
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
   EQUIVALENCE(s_cplpe_asvec, s_cplpe_airtfg), (s_cplpe_unit, s_cplpe_uunits), (s_cplpe_timfg, &
         s_cplpe_hrfg), (s_cplpe_datim, s_cplpe_yr), (s_cplpe_prec, s_cplpe_snif), (s_cplpe_soilm, &
         s_cplpe_slme), (s_cplpe_lipss, s_cplpe_pssif(1, 1, 1)), (s_cplpe_lisdps, s_cplpe_sdpsif(1, &
         1, 1)), (s_cplpe_psflag, s_cplpe_npst), (s_cplpe_totpst, s_cplpe_totps(1, 1)), (&
         s_cplpe_sdps, &
         s_cplpe_pscfx1(1, 1, 1)), (s_cplpe_tspss, s_cplpe_pscfx2(1, 1, 1)), (s_cplpe_sspss, &
         s_cplpe_pscfx3(1, 1, 1)), (s_cplpe_degps, s_cplpe_pscfx4(1, 1, 1)), (s_cplpe_peaddr, &
         s_cplpe_pscfx5(1, 1, 1)), (s_cplpe_peadwt, s_cplpe_pscfx6(1, 1, 1))
   EQUIVALENCE(s_cplpg_asvec, s_cplpg_airtfg), (s_cplpg_unit, s_cplpg_uunits), (s_cplpg_timfg, &
         s_cplpg_hrfg), (s_cplpg_datim, s_cplpg_yr)
   EQUIVALENCE(s_cplph_asvec, s_cplph_airtfg), (s_cplph_unit, s_cplph_uunits), (s_cplph_timfg, &
         s_cplph_hrfg), (s_cplph_datim, s_cplph_yr), (s_cplph_prec, s_cplph_snif), (s_cplph_soilm, &
         s_cplph_slme), (s_cplph_lip4s, s_cplph_pholif(1, 1)), (s_cplph_lisedp, s_cplph_psdif(1, 1)&
         ), (&
         s_cplph_phofg, s_cplph_vputfg), (s_cplph_pyldpm, s_cplph_puptgt), (s_cplph_totpho, &
         s_cplph_totp(1)), (s_cplph_pdfct, s_cplph_spdfc), (s_cplph_kplp, s_cplph_skplp), (&
         s_cplph_puptg, &
         s_cplph_spuptg), (s_cplph_sedp, s_cplph_pcfx1(1, 1)), (s_cplph_tsp4s, &
         s_cplph_pcfx2(1, 1)), (s_cplph_ssp4s, s_cplph_pcfx3(1, 1)), (s_cplph_p4imb, s_cplph_pcfx4(&
         1, 1)), (&
         s_cplph_orpmn, s_cplph_pcfx5(1, 1)), (s_cplph_phaddr, s_cplph_pcfx6(1, 1, 1)), (&
         s_cplph_phadwt, &
         s_cplph_pcfx7(1, 1, 1))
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
   EQUIVALENCE(s_cplpw_asvec, s_cplpw_airtfg), (s_cplpw_unit, s_cplpw_uunits), (s_cplpw_timfg, &
         s_cplpw_hrfg), (s_cplpw_datim, s_cplpw_yr), (s_cplpw_wyield, s_cplpw_sncf1(4, 1)), (&
         s_cplpw_surli, &
         s_cplpw_pwif(1, 1)), (s_cplpw_uzli, s_cplpw_pwif(2, 1)), (s_cplpw_ifwli, &
         s_cplpw_pwif(3, 1)), (s_cplpw_lzli, s_cplpw_pwif(4, 1)), (s_cplpw_agwli, &
         s_cplpw_pwif(5, 1)), &
         (s_cplpw_irrinp, s_cplpw_pirif(1)), (s_cplpw_pwpm1, s_cplpw_csnofg), (s_cplpw_irpm1, &
         s_cplpw_nsked), (s_cplpw_pwpm2, s_cplpw_forest), (s_cplpw_pwpm3, s_cplpw_petmax), (&
         s_cplpw_pwpm5, &
         s_cplpw_fzg), (s_cplpw_pwpm6, s_cplpw_belv), (s_cplpw_pwpm7, s_cplpw_srrc), &
         (s_cplpw_soilm, s_cplpw_slme), (s_cplpw_irpm2, s_cplpw_irafac), (s_cplpw_pwst1, &
         s_cplpw_ceps), (s_cplpw_pwst3, s_cplpw_inffac), (s_cplpw_pers, s_cplpw_pwst4), (&
         s_cplpw_pwst5, &
         s_cplpw_cepsc), (s_cplpw_irst1, s_cplpw_rzwsc), (s_cplpw_supy, &
         s_cplpw_pwcf1(1, 1)), (s_cplpw_suro, s_cplpw_pwcf1(2, 1))
   EQUIVALENCE(s_cplpw_ifwo, s_cplpw_pwcf1(3, 1)), (s_cplpw_agwo, s_cplpw_pwcf1(4, 1)), (&
         s_cplpw_pero, &
         s_cplpw_pwcf1(5, 1)), (s_cplpw_igwi, s_cplpw_pwcf1(6, 1)), (s_cplpw_pet, &
         s_cplpw_pwcf3(1, 1)), (s_cplpw_cepe, s_cplpw_pwcf3(2, 1)), (s_cplpw_suret, &
         s_cplpw_pwcf3(7, 1)), (&
         s_cplpw_uzet, s_cplpw_pwcf3(8, 1)), (s_cplpw_lzet, s_cplpw_pwcf3(9, 1)), (s_cplpw_agwet, &
         s_cplpw_pwcf3(10, 1)), (s_cplpw_baset, s_cplpw_pwcf3(11, 1)), (s_cplpw_taet, s_cplpw_pwcf3&
         (12, 1)), &
         (s_cplpw_ifwi, s_cplpw_pwcf5(1, 1)), (s_cplpw_uzi, s_cplpw_pwcf5(2, 1)), (s_cplpw_infil, &
         s_cplpw_pwcf5(3, 1)), (s_cplpw_perc, s_cplpw_pwcf5(4, 1)), (s_cplpw_lzi, s_cplpw_pwcf5(5, &
         1)), (&
         s_cplpw_agwi, s_cplpw_pwcf5(6, 1)), (s_cplpw_watin, &
         s_cplpw_pwcf7(1, 1)), (s_cplpw_watdif, s_cplpw_pwcf7(2, 1))
   EQUIVALENCE(s_cplpw_irrdem, s_cplpw_irrcf1(1, 1)), (s_cplpw_irshrt, s_cplpw_irrcf1(2, 1)), (&
         s_cplpw_irdraw&
         , s_cplpw_irrcf2(1, 1)), (s_cplpw_irrapp, s_cplpw_irrcf3(1, 1))
   EQUIVALENCE(s_cplse_asvec, s_cplse_airtfg), (s_cplse_unit, s_cplse_uunits), (s_cplse_timfg, &
         s_cplse_hrfg), (s_cplse_datim, s_cplse_yr), (s_cplse_suro, s_cplse_pwcf1(2, 1)), (&
         s_cplse_slsed, &
         s_cplse_sdif), (s_cplse_sedpm1, s_cplse_crvfg), (s_cplse_wssd, &
         s_cplse_sdcf1(1, 1)), (s_cplse_scrsd, s_cplse_sdcf1(2, 1)), (s_cplse_det, s_cplse_sdcf3(1, &
         1)), (s_cplse_nvsi, s_cplse_sdcf3(2, 1))
   EQUIVALENCE(s_cplsn_asvec, s_cplsn_airtfg), (s_cplsn_unit, s_cplsn_uunits), (s_cplsn_timfg, &
         s_cplsn_hrfg), (s_cplsn_datim, s_cplsn_yr), (s_cplsn_prec, s_cplsn_snif), (s_cplsn_snpm1, &
         s_cplsn_lat), (s_cplsn_snpm2, s_cplsn_rdcsn), (s_cplsn_snst1, s_cplsn_packf), (&
         s_cplsn_snst2, &
         s_cplsn_rdenpf), (s_cplsn_snst3, s_cplsn_paktmp), (s_cplsn_pack, &
         s_cplsn_snst4), (s_cplsn_snowf, s_cplsn_sncf1(1, 1)), (s_cplsn_prain, s_cplsn_sncf1(2, 1))&
         , (&
         s_cplsn_snowe, s_cplsn_sncf1(3, 1)), (s_cplsn_wyield, s_cplsn_sncf1(4, 1)), (s_cplsn_melt, &
         s_cplsn_sncf1(5, 1)), (s_cplsn_pakin, s_cplsn_sncf2(1, 1)), (s_cplsn_pakdif, &
         s_cplsn_sncf2(2, 1))
   EQUIVALENCE(s_cplst_asvec, s_cplst_airtfg), (s_cplst_unit, s_cplst_uunits), (s_cplst_timfg, &
         s_cplst_hrfg), (s_cplst_datim, s_cplst_yr), (s_cplst_ptpm1, s_cplst_sltvfg), (&
         s_cplst_ptst1, &
         s_cplst_airtc), (s_cplst_ptst2, s_cplst_aslt), (s_cplst_ptstfp, &
         s_cplst_airtcx)
   EQUIVALENCE(s_cpltg_asvec, s_cpltg_plotfl), (s_cpltg_pltinf, s_cpltg_plotfl), (s_cpltg_code, &
         s_cpltg_title(1)), (s_cpltg_glabl, s_cpltg_title(1)), (s_cpltg_scale, s_cpltg_ymin), (&
         s_cpltg_datim, &
         s_cpltg_yr)
   EQUIVALENCE(s_cpltr_asvec, s_cpltr_airtfg), (s_cpltr_unit, s_cpltr_uunits), (s_cpltr_timfg, &
         s_cpltr_hrfg), (s_cpltr_datim, s_cpltr_yr), (s_cpltr_prec, s_cpltr_snif), (s_cpltr_litrs, &
         s_cpltr_trlif(1, 1)), (s_cpltr_trst1, s_cpltr_strsu), (s_cpltr_trsu, s_cpltr_tottr(1)), (&
         s_cpltr_tstrs, s_cpltr_trcfx1(1, 1)), (s_cpltr_sstrs, s_cpltr_trcfx2(1, 1)), (&
         s_cpltr_traddr, &
         s_cpltr_trcfx3(1, 1)), (s_cpltr_tradwt, s_cpltr_trcfx4(1, 1))
   EQUIVALENCE(s_crept_asvec, s_crept_title(1)), (s_crept_rptinf, s_crept_reptfl), (s_crept_datim, &
         s_crept_yr)
   EQUIVALENCE(s_crhac_asvec, s_crhac_hydrfg), (s_crhac_unit, s_crhac_uunits), (s_crhac_timfg, &
         s_crhac_hrfg), (s_crhac_datim, s_crhac_yr), (s_crhac_depscr, s_crhac_sdcf1(1, 1)), (&
         s_crhac_rosed, &
         s_crhac_sdcf2(1, 1)), (s_crhac_osed, s_crhac_sdcf3(1, 1, 1)), (s_crhac_idqal, &
         s_crhac_gqif1(1, 1)), &
         (s_crhac_isqal, s_crhac_gqif2(1, 1, 1)), (s_crhac_gqpm1, s_crhac_ngqual), (s_crhac_pdqal, &
         s_crhac_gqcf1(1, 1)), (s_crhac_ddqal, &
         s_crhac_gqcf2(1, 1, 1)), (s_crhac_rodqal, s_crhac_gqcf3(1, 1)), (s_crhac_dsqal, &
         s_crhac_gqcf4(1, 1, 1)), (s_crhac_rosqal, s_crhac_gqcf5(1, 1, 1)), (s_crhac_sqdec, &
         s_crhac_gqcf6(1, 1, 1)), (s_crhac_adqal, s_crhac_gqcf7(1, 1, 1)), (s_crhac_odqal, &
         s_crhac_gqcf8(1, 1, 1)), (s_crhac_osqal, s_crhac_gqcf9(1, 1, 1, 1)), (s_crhac_gqaddr, &
         s_crhac_gqcf10(1, 1)), (s_crhac_gqadwt, s_crhac_gqcf11(1, 1))
   EQUIVALENCE(s_crhad_asvec, s_crhad_hydrfg), (s_crhad_unit, s_crhad_uunits), (s_crhad_timfg, &
         s_crhad_hrfg), (s_crhad_datim, s_crhad_yr), (s_crhad_arovol, s_crhad_srovol), (&
         s_crhad_aovol, &
         s_crhad_sovol(1))
   EQUIVALENCE(s_crhco_asvec, s_crhco_hydrfg), (s_crhco_unit, s_crhco_uunits), (s_crhco_timfg, &
         s_crhco_hrfg), (s_crhco_datim, s_crhco_yr), (s_crhco_icon, s_crhco_cnif(1, 1)), (&
         s_crhco_rcon, &
         s_crhco_cnst(1, 1)), (s_crhco_rocon, s_crhco_cncf1(1, 1)), (s_crhco_ocon, &
         s_crhco_cncf2(1, 1, 1)), (s_crhco_coaddr, s_crhco_cncf3(1, 1)), (s_crhco_coadwt, &
         s_crhco_cncf4(1, 1))
   EQUIVALENCE(s_crhge_asvec, s_crhge_hydrfg), (s_crhge_unit, s_crhge_uunits), (s_crhge_timfg, &
         s_crhge_hrfg), (s_crhge_datim, s_crhge_yr)
   EQUIVALENCE(s_crhgq_asvec, s_crhgq_hydrfg), (s_crhgq_unit, s_crhgq_uunits), (s_crhgq_timfg, &
         s_crhgq_hrfg), (s_crhgq_datim, s_crhgq_yr), (s_crhgq_depscr, s_crhgq_sdcf1(1, 1)), (&
         s_crhgq_rosed, &
         s_crhgq_sdcf2(1, 1)), (s_crhgq_osed, s_crhgq_sdcf3(1, 1, 1)), (s_crhgq_idqal, &
         s_crhgq_gqif1(1, 1)), &
         (s_crhgq_isqal, s_crhgq_gqif2(1, 1, 1)), (s_crhgq_gqpm1, s_crhgq_ngqual), (s_crhgq_pdqal, &
         s_crhgq_gqcf1(1, 1)), (s_crhgq_ddqal, &
         s_crhgq_gqcf2(1, 1, 1)), (s_crhgq_rodqal, s_crhgq_gqcf3(1, 1)), (s_crhgq_dsqal, &
         s_crhgq_gqcf4(1, 1, 1)), (s_crhgq_rosqal, s_crhgq_gqcf5(1, 1, 1)), (s_crhgq_sqdec, &
         s_crhgq_gqcf6(1, 1, 1)), (s_crhgq_adqal, s_crhgq_gqcf7(1, 1, 1)), (s_crhgq_odqal, &
         s_crhgq_gqcf8(1, 1, 1)), (s_crhgq_osqal, s_crhgq_gqcf9(1, 1, 1, 1)), (s_crhgq_gqaddr, &
         s_crhgq_gqcf10(1, 1)), (s_crhgq_gqadwt, s_crhgq_gqcf11(1, 1))
   EQUIVALENCE(s_crhgq_oxpm4, s_crhgq_tcginv)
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
   EQUIVALENCE(s_crhht_asvec, s_crhht_hydrfg), (s_crhht_unit, s_crhht_uunits), (s_crhht_timfg, &
         s_crhht_hrfg), (s_crhht_datim, s_crhht_yr), (s_crhht_iheat, s_crhht_htif(1)), (&
         s_crhht_htpm, &
         s_crhht_elev), (s_crhht_rheat, s_crhht_htst(1)), (s_crhht_htst2, s_crhht_tw), (&
         s_crhht_htexch, &
         s_crhht_htcf2(1, 1)), (s_crhht_roheat, s_crhht_htcf2(2, 1)), (s_crhht_oheat, s_crhht_htcf3&
         (1, 1)), (&
         s_crhht_qtotal, s_crhht_htcf4(1, 1)), (s_crhht_qsolar, s_crhht_htcf4(2, 1)), (&
         s_crhht_qlongw, &
         s_crhht_htcf4(3, 1)), (s_crhht_qevap, s_crhht_htcf4(4, 1)), &
         (s_crhht_qcon, s_crhht_htcf4(5, 1)), (&
         s_crhht_qprec, &
         s_crhht_htcf4(6, 1)), (s_crhht_qbed, s_crhht_htcf4(7, 1))
   EQUIVALENCE(s_crhnu_asvec, s_crhnu_hydrfg), (s_crhnu_unit, s_crhnu_uunits), (s_crhnu_timfg, &
         s_crhnu_hrfg), (s_crhnu_datim, s_crhnu_yr), (s_crhnu_depscr, s_crhnu_sdcf1(1, 1)), (&
         s_crhnu_rosed, &
         s_crhnu_sdcf2(1, 1)), (s_crhnu_osed, s_crhnu_sdcf3(1, 1, 1)), (s_crhnu_oxst, s_crhnu_dox), &
         (&
         s_crhnu_readox, s_crhnu_oxcf3(1, 1)), (s_crhnu_boddox, s_crhnu_oxcf3(2, 1)), (&
         s_crhnu_bendox, &
         s_crhnu_oxcf3(3, 1)), (s_crhnu_nitdox, s_crhnu_oxcf3(4, 1)), (s_crhnu_phydox, &
         s_crhnu_oxcf3(5, 1)), &
         (s_crhnu_zoodox, s_crhnu_oxcf3(6, 1)), (s_crhnu_baldox, s_crhnu_oxcf3(7, 1)), (&
         s_crhnu_totdox, &
         s_crhnu_oxcf3(8, 1)), (s_crhnu_decbod, s_crhnu_oxcf4(1, 1)), (s_crhnu_bnrbod, &
         s_crhnu_oxcf4(2, 1)), &
         (s_crhnu_snkbod, s_crhnu_oxcf4(3, 1)), (s_crhnu_denbod, s_crhnu_oxcf4(4, 1)), (&
         s_crhnu_phybod, &
         s_crhnu_oxcf4(5, 1)), (s_crhnu_zoobod, s_crhnu_oxcf4(6, 1))
   EQUIVALENCE(s_crhnu_balbod, s_crhnu_oxcf4(7, 1)), (s_crhnu_totbod, s_crhnu_oxcf4(8, 1)), (&
         s_crhnu_ino3, &
         s_crhnu_nuif1(1, 1)), (s_crhnu_itam, s_crhnu_nuif1(2, 1)), (s_crhnu_ino2, &
         s_crhnu_nuif1(3, 1)), (s_crhnu_ipo4, s_crhnu_nuif1(4, 1)), &
         (s_crhnu_isnh4, s_crhnu_nuif2(1, 1, 1)), &
         (s_crhnu_ispo4, s_crhnu_nuif2(1, 2, 1)), (s_crhnu_ino3fp, s_crhnu_nuif1x(1)), (&
         s_crhnu_itamfp, &
         s_crhnu_nuif1x(2)), (s_crhnu_ino2fp, s_crhnu_nuif1x(3)), (s_crhnu_ipo4fp, &
         s_crhnu_nuif1x(4)), (s_crhnu_isnhfp, s_crhnu_nuif2x(1, 1)), (s_crhnu_ispofp, &
         s_crhnu_nuif2x(1, 2)), (s_crhnu_nupm1, s_crhnu_tamfg), (s_crhnu_nupm2, s_crhnu_brtam(1)), &
         (s_crhnu_nupm3, s_crhnu_bnh4(1)), (s_crhnu_nupm4, s_crhnu_ktam20), (s_crhnu_nupm5, &
         s_crhnu_expnvg), (s_crhnu_nuadpm, s_crhnu_adnhpm(1)), (s_crhnu_dnust, s_crhnu_no3), (&
         s_crhnu_dnust2, &
         s_crhnu_rno3), (s_crhnu_rrno3, s_crhnu_nust(1, 1))
   EQUIVALENCE(s_crhnu_rrtam, s_crhnu_nust(2, 1)), (s_crhnu_rrno2, s_crhnu_nust(3, 1)), (&
         s_crhnu_rrpo4, &
         s_crhnu_nust(4, 1)), (s_crhnu_rono3, s_crhnu_nucf1(1, 1)), (s_crhnu_rotam, &
         s_crhnu_nucf1(2, 1)), (s_crhnu_rono2, s_crhnu_nucf1(3, 1)), (s_crhnu_ropo4, s_crhnu_nucf1(&
         4, 1)), (&
         s_crhnu_rosnh4, s_crhnu_nucf2(1, 1, 1)), (s_crhnu_rospo4, s_crhnu_nucf2(1, 2, 1)), (&
         s_crhnu_dsnh4, &
         s_crhnu_nucf3(1, 1, 1)), (s_crhnu_dspo4, s_crhnu_nucf3(1, 2, 1)), (s_crhnu_nitno3, &
         s_crhnu_nucf4(1, &
         1)), (s_crhnu_denno3, s_crhnu_nucf4(2, 1)), (s_crhnu_bodno3, s_crhnu_nucf4(3, 1)), (&
         s_crhnu_phyno3, &
         s_crhnu_nucf4(4, 1)), (s_crhnu_zoono3, s_crhnu_nucf4(5, 1)), (s_crhnu_balno3, &
         s_crhnu_nucf4(6, 1)), &
         (s_crhnu_totno3, s_crhnu_nucf4(7, 1)), (s_crhnu_nittam, s_crhnu_nucf5(1, 1)), (&
         s_crhnu_volnh3, &
         s_crhnu_nucf5(2, 1))
   EQUIVALENCE(s_crhnu_bnrtam, s_crhnu_nucf5(3, 1)), (s_crhnu_bodtam, s_crhnu_nucf5(4, 1)), (&
         s_crhnu_phytam, &
         s_crhnu_nucf5(5, 1)), (s_crhnu_zootam, s_crhnu_nucf5(6, 1)), (s_crhnu_baltam, &
         s_crhnu_nucf5(7, 1)), &
         (s_crhnu_tottam, s_crhnu_nucf5(8, 1)), (s_crhnu_nitno2, s_crhnu_nucf6(1, 1)), (&
         s_crhnu_bnrpo4, &
         s_crhnu_nucf7(1, 1)), (s_crhnu_bodpo4, s_crhnu_nucf7(2, 1)), (s_crhnu_phypo4, &
         s_crhnu_nucf7(3, 1)), &
         (s_crhnu_zoopo4, s_crhnu_nucf7(4, 1)), (s_crhnu_balpo4, s_crhnu_nucf7(5, 1)), (&
         s_crhnu_totpo4, &
         s_crhnu_nucf7(6, 1)), (s_crhnu_adnh4, s_crhnu_nucf8(1, 1, 1)), (s_crhnu_adpo4, &
         s_crhnu_nucf8(1, 2, 1)), (s_crhnu_ono3, s_crhnu_nucf9(1, 1, 1)), (s_crhnu_otam, &
         s_crhnu_nucf9(1, 2, 1)), (s_crhnu_ono2, s_crhnu_nucf9(1, 3, 1)), (s_crhnu_opo4, &
         s_crhnu_nucf9(1, 4, 1)), (s_crhnu_osnh4, s_crhnu_nucf10(1, 1, 1, 1))
   EQUIVALENCE(s_crhnu_ospo4, s_crhnu_nucf10(1, 1, 2, 1)), (s_crhnu_nuaddr, s_crhnu_nucf11(1, 1)), &
         (s_crhnu_nuadwt, s_crhnu_nucf12(1, 1))
   EQUIVALENCE(s_crhox_asvec, s_crhox_hydrfg), (s_crhox_unit, s_crhox_uunits), (s_crhox_timfg, &
         s_crhox_hrfg), (s_crhox_datim, s_crhox_yr), (s_crhox_idox, s_crhox_oxif(1, 1)), (&
         s_crhox_ibod, &
         s_crhox_oxif(2, 1)), (s_crhox_idofp, s_crhox_oxifx(1)), (s_crhox_iodfp, &
         s_crhox_oxifx(2)), (s_crhox_oxpm2, s_crhox_kbod20), (s_crhox_oxpm3, s_crhox_benod), (&
         s_crhox_oxpm4, &
         s_crhox_tcginv), (s_crhox_oxst, s_crhox_dox), (s_crhox_rdox, s_crhox_oxst2(1, 1)), (&
         s_crhox_rbod, &
         s_crhox_oxst2(2, 1)), (s_crhox_oxstx, s_crhox_dofp), (s_crhox_rodox, s_crhox_oxcf1(1, 1)), &
         (&
         s_crhox_robod, s_crhox_oxcf1(2, 1)), (s_crhox_rodofp, &
         s_crhox_oxcf1x(1)), (s_crhox_roodfp, s_crhox_oxcf1x(2)), &
         (s_crhox_odox, s_crhox_oxcf2(1, 1, 1)), (&
         s_crhox_obod, s_crhox_oxcf2(1, 2, 1)), (s_crhox_odofp, s_crhox_oxcf2x(1, 1)), (&
         s_crhox_oodfp, &
         s_crhox_oxcf2x(1, 2)), (s_crhox_readox, s_crhox_oxcf3(1, 1))
   EQUIVALENCE(s_crhox_boddox, s_crhox_oxcf3(2, 1)), (s_crhox_bendox, s_crhox_oxcf3(3, 1)), (&
         s_crhox_nitdox, &
         s_crhox_oxcf3(4, 1)), (s_crhox_phydox, s_crhox_oxcf3(5, 1)), (s_crhox_zoodox, &
         s_crhox_oxcf3(6, 1)), &
         (s_crhox_baldox, s_crhox_oxcf3(7, 1)), (s_crhox_totdox, s_crhox_oxcf3(8, 1)), (&
         s_crhox_prcdox, &
         s_crhox_oxcf3(9, 1)), (s_crhox_decbod, s_crhox_oxcf4(1, 1)), (s_crhox_bnrbod, &
         s_crhox_oxcf4(2, 1)), &
         (s_crhox_snkbod, s_crhox_oxcf4(3, 1)), (s_crhox_denbod, s_crhox_oxcf4(4, 1)), (&
         s_crhox_phybod, &
         s_crhox_oxcf4(5, 1)), (s_crhox_zoobod, s_crhox_oxcf4(6, 1)), (s_crhox_balbod, &
         s_crhox_oxcf4(7, 1)), &
         (s_crhox_totbod, s_crhox_oxcf4(8, 1))
   EQUIVALENCE(s_crhph_asvec, s_crhph_hydrfg), (s_crhph_unit, s_crhph_uunits), (s_crhph_timfg, &
         s_crhph_hrfg), (s_crhph_datim, s_crhph_yr), (s_crhph_oxst, s_crhph_dox), (s_crhph_oxstx, &
         s_crhph_dofp), (s_crhph_itic, s_crhph_phif(1, 1)), (s_crhph_ico2, s_crhph_phif(2, 1)), (&
         s_crhph_iicfp, s_crhph_phifx(1)), (s_crhph_icdfp, s_crhph_phifx(2)), (s_crhph_phpm1, &
         s_crhph_phcnt), (s_crhph_phpm2, s_crhph_cfcinv), (s_crhph_phst, s_crhph_tic), (&
         s_crhph_icfp, &
         s_crhph_phstx(1)), (s_crhph_cdfp, s_crhph_phstx(2)), (s_crhph_phfp, &
         s_crhph_phstx(3)), (s_crhph_rotic, s_crhph_phcf1(1, 1)), (s_crhph_roco2, s_crhph_phcf1(2, &
         1)), (s_crhph_roicfp, s_crhph_phcf1x(1)), (s_crhph_rocdfp, s_crhph_phcf1x(2)), (&
         s_crhph_otic, &
         s_crhph_phcf2(1, 1, 1)), (s_crhph_oco2, s_crhph_phcf2(1, 2, 1)), (s_crhph_oicfp, &
         s_crhph_phcf2x(1, 1)), (s_crhph_ocdfp, s_crhph_phcf2x(1, 2))
   EQUIVALENCE(s_crhph_bodco2, s_crhph_phcf3(1, 1)), (s_crhph_phyco2, s_crhph_phcf3(2, 1)), (&
         s_crhph_zooco2, &
         s_crhph_phcf3(3, 1)), (s_crhph_balco2, s_crhph_phcf3(4, 1)), (s_crhph_benco2, &
         s_crhph_phcf3(5, 1)), &
         (s_crhph_invco2, s_crhph_phcf3(6, 1)), (s_crhph_totco2, s_crhph_phcf3(7, 1))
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
   EQUIVALENCE(s_crhrq_asvec, s_crhrq_hydrfg), (s_crhrq_unit, s_crhrq_uunits), (s_crhrq_timfg, &
         s_crhrq_hrfg), (s_crhrq_datim, s_crhrq_yr), (s_crhrq_scrpm, s_crhrq_scrvel), (s_crhrq_oxst&
         , &
         s_crhrq_dox), (s_crhrq_rdox, s_crhrq_oxst2(1, 1)), (s_crhrq_rbod, s_crhrq_oxst2(2, 1)), &
         (s_crhrq_readox, s_crhrq_oxcf3(1, 1)), (s_crhrq_boddox, s_crhrq_oxcf3(2, 1)), (&
         s_crhrq_bendox, &
         s_crhrq_oxcf3(3, 1)), (s_crhrq_nitdox, s_crhrq_oxcf3(4, 1)), (s_crhrq_phydox, &
         s_crhrq_oxcf3(5, 1)), &
         (s_crhrq_zoodox, s_crhrq_oxcf3(6, 1)), (s_crhrq_baldox, s_crhrq_oxcf3(7, 1)), (&
         s_crhrq_totdox, &
         s_crhrq_oxcf3(8, 1)), (s_crhrq_nupm1, s_crhrq_tamfg), (s_crhrq_dnust, s_crhrq_no3), (&
         s_crhrq_dnust2, &
         s_crhrq_rno3), (s_crhrq_rrno3, s_crhrq_nust(1, 1)), (s_crhrq_rrtam, s_crhrq_nust(2, 1)), (&
         s_crhrq_rrno2, s_crhrq_nust(3, 1)), (s_crhrq_rrpo4, s_crhrq_nust(4, 1))
   EQUIVALENCE(s_crhse_asvec, s_crhse_hydrfg), (s_crhse_unit, s_crhse_uunits), (s_crhse_timfg, &
         s_crhse_hrfg), (s_crhse_datim, s_crhse_yr), (s_crhse_ised, s_crhse_sdif(1, 1)), (&
         s_crhse_sdgpm, &
         s_crhse_bedwid), (s_crhse_rssed, s_crhse_sdst(1, 1)), (s_crhse_depscr, &
         s_crhse_sdcf1(1, 1)), (s_crhse_rosed, s_crhse_sdcf2(1, 1)), &
         (s_crhse_osed, s_crhse_sdcf3(1, 1, 1))
   EQUIVALENCE(s_crhsh_asvec, s_crhsh_hydrfg), (s_crhsh_unit, s_crhsh_uunits), (s_crhsh_timfg, &
         s_crhsh_hrfg), (s_crhsh_datim, s_crhsh_yr)
   EQUIVALENCE(s_ctslx_dsdsno, s_ctslx_dslabl(1)), (s_ctslx_dsdsno, s_ctslx_tbuff(1)), (&
         s_ctslx_dum0(1), &
         s_ctslx_asvec(1))
   EQUIVALENCE(s_cilat_airtfg, hspf_scratch_storage(1))
   EQUIVALENCE(s_cilat_snowfg, hspf_scratch_storage(2))
   EQUIVALENCE(s_cilat_iwatfg, hspf_scratch_storage(3))
   EQUIVALENCE(s_cilat_sldfg, hspf_scratch_storage(4))
   EQUIVALENCE(s_cilat_iwgfg, hspf_scratch_storage(5))
   EQUIVALENCE(s_cilat_iqalfg, hspf_scratch_storage(6))
   EQUIVALENCE(s_cilat_dumz, hspf_scratch_storage(7))
   EQUIVALENCE(s_cilat_pflag, hspf_scratch_storage(14))
   EQUIVALENCE(s_cilat_bflag, hspf_scratch_storage(20))
   EQUIVALENCE(s_cilat_dumy, hspf_scratch_storage(26))
   EQUIVALENCE(s_cilat_pivl, hspf_scratch_storage(38))
   EQUIVALENCE(s_cilat_bivl, hspf_scratch_storage(39))
   EQUIVALENCE(s_cilat_pyrend, hspf_scratch_storage(40))
   EQUIVALENCE(s_cilat_byrend, hspf_scratch_storage(41))
   EQUIVALENCE(s_cilat_imppfg, hspf_scratch_storage(42))
   EQUIVALENCE(s_cilat_impbfg, hspf_scratch_storage(43))
   EQUIVALENCE(s_cilat_uunits, hspf_scratch_storage(44))
   EQUIVALENCE(s_cilat_iunits, hspf_scratch_storage(45))
   EQUIVALENCE(s_cilat_ounits, hspf_scratch_storage(46))
   EQUIVALENCE(s_cilat_punit, hspf_scratch_storage(47))
   EQUIVALENCE(s_cilat_bunit, hspf_scratch_storage(49))
   EQUIVALENCE(s_cilat_messu, hspf_scratch_storage(51))
   EQUIVALENCE(s_cilat_msgfl, hspf_scratch_storage(52))
   EQUIVALENCE(s_cilat_lsno, hspf_scratch_storage(53))
   EQUIVALENCE(s_cilat_lsid, hspf_scratch_storage(54))
   EQUIVALENCE(s_cilat_delt, hspf_scratch_storage(59))
   EQUIVALENCE(s_cilat_delt60, hspf_scratch_storage(60))
   EQUIVALENCE(s_cilat_dumx, hspf_scratch_storage(61))
   EQUIVALENCE(s_cilat_nday, hspf_scratch_storage(62))
   EQUIVALENCE(s_cilat_ndays, hspf_scratch_storage(74))
   EQUIVALENCE(s_cilat_dumw, hspf_scratch_storage(75))
   EQUIVALENCE(s_cilat_hrfg, hspf_scratch_storage(77))
   EQUIVALENCE(s_cilat_dayfg, hspf_scratch_storage(78))
   EQUIVALENCE(s_cilat_stfg, hspf_scratch_storage(79))
   EQUIVALENCE(s_cilat_edayfg, hspf_scratch_storage(80))
   EQUIVALENCE(s_cilat_emonfg, hspf_scratch_storage(81))
   EQUIVALENCE(s_cilat_epyrfg, hspf_scratch_storage(82))
   EQUIVALENCE(s_cilat_ebyrfg, hspf_scratch_storage(83))
   EQUIVALENCE(s_cilat_yr, hspf_scratch_storage(84))
   EQUIVALENCE(s_cilat_mon, hspf_scratch_storage(85))
   EQUIVALENCE(s_cilat_day, hspf_scratch_storage(86))
   EQUIVALENCE(s_cilat_hr, hspf_scratch_storage(87))
   EQUIVALENCE(s_cilat_mIN, hspf_scratch_storage(88))
   EQUIVALENCE(s_cilat_ivl, hspf_scratch_storage(89))
   EQUIVALENCE(s_cilat_ivl1, hspf_scratch_storage(90))
   EQUIVALENCE(s_cilat_pivlno, hspf_scratch_storage(91))
   EQUIVALENCE(s_cilat_bivlno, hspf_scratch_storage(92))
   EQUIVALENCE(s_cilat_nxtmon, hspf_scratch_storage(93))
   EQUIVALENCE(s_cilat_spafp, hspf_scratch_storage(94))
   EQUIVALENCE(s_cilat_spaknd, hspf_scratch_storage(95))
   EQUIVALENCE(s_cilat_spivl, hspf_scratch_storage(96))
   EQUIVALENCE(s_cilat_spopno, hspf_scratch_storage(97))
   EQUIVALENCE(s_cilat_spOUT, hspf_scratch_storage(98))
   EQUIVALENCE(s_cilat_spnund, hspf_scratch_storage(99))
   EQUIVALENCE(s_cilat_dumgen, hspf_scratch_storage(100))
   EQUIVALENCE(s_cilat_gatmp, hspf_scratch_storage(113))
   EQUIVALENCE(s_cilat_preca, hspf_scratch_storage(114))
   EQUIVALENCE(s_cilat_gatfp, hspf_scratch_storage(115))
   EQUIVALENCE(s_cilat_precfp, hspf_scratch_storage(116))
   EQUIVALENCE(s_cilat_lapse, hspf_scratch_storage(117))
   EQUIVALENCE(s_cilat_eldat, hspf_scratch_storage(141))
   EQUIVALENCE(s_cilat_airtmp, hspf_scratch_storage(142))
   EQUIVALENCE(s_cilat_airts, hspf_scratch_storage(143))
   EQUIVALENCE(s_cilat_airtfp, hspf_scratch_storage(144))
   EQUIVALENCE(s_cilat_dumimp, hspf_scratch_storage(145))
   EQUIVALENCE(s_cilat_asvec, s_cilat_airtfg), (s_cilat_unit, s_cilat_uunits), (s_cilat_timfg, &
         s_cilat_hrfg), (s_cilat_datim, s_cilat_yr)
   EQUIVALENCE(s_cilsn_airtfg, hspf_scratch_storage(1))
   EQUIVALENCE(s_cilsn_snowfg, hspf_scratch_storage(2))
   EQUIVALENCE(s_cilsn_iwatfg, hspf_scratch_storage(3))
   EQUIVALENCE(s_cilsn_sldfg, hspf_scratch_storage(4))
   EQUIVALENCE(s_cilsn_iwgfg, hspf_scratch_storage(5))
   EQUIVALENCE(s_cilsn_iqalfg, hspf_scratch_storage(6))
   EQUIVALENCE(s_cilsn_dumz, hspf_scratch_storage(7))
   EQUIVALENCE(s_cilsn_pflag, hspf_scratch_storage(14))
   EQUIVALENCE(s_cilsn_bflag, hspf_scratch_storage(20))
   EQUIVALENCE(s_cilsn_dumy, hspf_scratch_storage(26))
   EQUIVALENCE(s_cilsn_pivl, hspf_scratch_storage(38))
   EQUIVALENCE(s_cilsn_bivl, hspf_scratch_storage(39))
   EQUIVALENCE(s_cilsn_pyrend, hspf_scratch_storage(40))
   EQUIVALENCE(s_cilsn_byrend, hspf_scratch_storage(41))
   EQUIVALENCE(s_cilsn_imppfg, hspf_scratch_storage(42))
   EQUIVALENCE(s_cilsn_impbfg, hspf_scratch_storage(43))
   EQUIVALENCE(s_cilsn_uunits, hspf_scratch_storage(44))
   EQUIVALENCE(s_cilsn_iunits, hspf_scratch_storage(45))
   EQUIVALENCE(s_cilsn_ounits, hspf_scratch_storage(46))
   EQUIVALENCE(s_cilsn_punit, hspf_scratch_storage(47))
   EQUIVALENCE(s_cilsn_bunit, hspf_scratch_storage(49))
   EQUIVALENCE(s_cilsn_messu, hspf_scratch_storage(51))
   EQUIVALENCE(s_cilsn_msgfl, hspf_scratch_storage(52))
   EQUIVALENCE(s_cilsn_lsno, hspf_scratch_storage(53))
   EQUIVALENCE(s_cilsn_lsid, hspf_scratch_storage(54))
   EQUIVALENCE(s_cilsn_delt, hspf_scratch_storage(59))
   EQUIVALENCE(s_cilsn_delt60, hspf_scratch_storage(60))
   EQUIVALENCE(s_cilsn_dumx, hspf_scratch_storage(61))
   EQUIVALENCE(s_cilsn_nday, hspf_scratch_storage(62))
   EQUIVALENCE(s_cilsn_ndays, hspf_scratch_storage(74))
   EQUIVALENCE(s_cilsn_dumw, hspf_scratch_storage(75))
   EQUIVALENCE(s_cilsn_hrfg, hspf_scratch_storage(77))
   EQUIVALENCE(s_cilsn_dayfg, hspf_scratch_storage(78))
   EQUIVALENCE(s_cilsn_stfg, hspf_scratch_storage(79))
   EQUIVALENCE(s_cilsn_edayfg, hspf_scratch_storage(80))
   EQUIVALENCE(s_cilsn_emonfg, hspf_scratch_storage(81))
   EQUIVALENCE(s_cilsn_epyrfg, hspf_scratch_storage(82))
   EQUIVALENCE(s_cilsn_ebyrfg, hspf_scratch_storage(83))
   EQUIVALENCE(s_cilsn_yr, hspf_scratch_storage(84))
   EQUIVALENCE(s_cilsn_mon, hspf_scratch_storage(85))
   EQUIVALENCE(s_cilsn_day, hspf_scratch_storage(86))
   EQUIVALENCE(s_cilsn_hr, hspf_scratch_storage(87))
   EQUIVALENCE(s_cilsn_mIN, hspf_scratch_storage(88))
   EQUIVALENCE(s_cilsn_ivl, hspf_scratch_storage(89))
   EQUIVALENCE(s_cilsn_ivl1, hspf_scratch_storage(90))
   EQUIVALENCE(s_cilsn_pivlno, hspf_scratch_storage(91))
   EQUIVALENCE(s_cilsn_bivlno, hspf_scratch_storage(92))
   EQUIVALENCE(s_cilsn_nxtmon, hspf_scratch_storage(93))
   EQUIVALENCE(s_cilsn_spafp, hspf_scratch_storage(94))
   EQUIVALENCE(s_cilsn_spaknd, hspf_scratch_storage(95))
   EQUIVALENCE(s_cilsn_spivl, hspf_scratch_storage(96))
   EQUIVALENCE(s_cilsn_spopno, hspf_scratch_storage(97))
   EQUIVALENCE(s_cilsn_spOUT, hspf_scratch_storage(98))
   EQUIVALENCE(s_cilsn_spnund, hspf_scratch_storage(99))
   EQUIVALENCE(s_cilsn_dumgen, hspf_scratch_storage(100))
   EQUIVALENCE(s_cilsn_dum1, hspf_scratch_storage(113))
   EQUIVALENCE(s_cilsn_precfp, hspf_scratch_storage(116))
   EQUIVALENCE(s_cilsn_dum2, hspf_scratch_storage(117))
   EQUIVALENCE(s_cilsn_airtmp, hspf_scratch_storage(142))
   EQUIVALENCE(s_cilsn_dum3, hspf_scratch_storage(143))
   EQUIVALENCE(s_cilsn_airtfp, hspf_scratch_storage(144))
   EQUIVALENCE(s_cilsn_snif, hspf_scratch_storage(145))
   EQUIVALENCE(s_cilsn_dtmpg, hspf_scratch_storage(150))
   EQUIVALENCE(s_cilsn_wINmov, hspf_scratch_storage(151))
   EQUIVALENCE(s_cilsn_solrad, hspf_scratch_storage(152))
   EQUIVALENCE(s_cilsn_dtgfp, hspf_scratch_storage(153))
   EQUIVALENCE(s_cilsn_wINmfp, hspf_scratch_storage(154))
   EQUIVALENCE(s_cilsn_solrfp, hspf_scratch_storage(155))
   EQUIVALENCE(s_cilsn_ccfp, hspf_scratch_storage(156))
   EQUIVALENCE(s_cilsn_icefg, hspf_scratch_storage(157))
   EQUIVALENCE(s_cilsn_snopfg, hspf_scratch_storage(158))
   EQUIVALENCE(s_cilsn_vkmfg, hspf_scratch_storage(159))
   EQUIVALENCE(s_cilsn_svp, hspf_scratch_storage(160))
   EQUIVALENCE(s_cilsn_lat, hspf_scratch_storage(200))
   EQUIVALENCE(s_cilsn_melev, hspf_scratch_storage(201))
   EQUIVALENCE(s_cilsn_shade, hspf_scratch_storage(202))
   EQUIVALENCE(s_cilsn_snowcf, hspf_scratch_storage(203))
   EQUIVALENCE(s_cilsn_covINd, hspf_scratch_storage(204))
   EQUIVALENCE(s_cilsn_kmelt, hspf_scratch_storage(205))
   EQUIVALENCE(s_cilsn_tbase, hspf_scratch_storage(206))
   EQUIVALENCE(s_cilsn_rdcsn, hspf_scratch_storage(207))
   EQUIVALENCE(s_cilsn_tsnow, hspf_scratch_storage(208))
   EQUIVALENCE(s_cilsn_snoevp, hspf_scratch_storage(209))
   EQUIVALENCE(s_cilsn_ccfact, hspf_scratch_storage(210))
   EQUIVALENCE(s_cilsn_mwater, hspf_scratch_storage(211))
   EQUIVALENCE(s_cilsn_mgmelt, hspf_scratch_storage(212))
   EQUIVALENCE(s_cilsn_kmeltm, hspf_scratch_storage(213))
   EQUIVALENCE(s_cilsn_dryfg, hspf_scratch_storage(225))
   EQUIVALENCE(s_cilsn_iregfg, hspf_scratch_storage(226))
   EQUIVALENCE(s_cilsn_snoffg, hspf_scratch_storage(227))
   EQUIVALENCE(s_cilsn_raINfg, hspf_scratch_storage(228))
   EQUIVALENCE(s_cilsn_hr6fg, hspf_scratch_storage(229))
   EQUIVALENCE(s_cilsn_snwcnt, hspf_scratch_storage(230))
   EQUIVALENCE(s_cilsn_snecnt, hspf_scratch_storage(231))
   EQUIVALENCE(s_cilsn_packf, hspf_scratch_storage(233))
   EQUIVALENCE(s_cilsn_packw, hspf_scratch_storage(234))
   EQUIVALENCE(s_cilsn_packi, hspf_scratch_storage(235))
   EQUIVALENCE(s_cilsn_pdepth, hspf_scratch_storage(236))
   EQUIVALENCE(s_cilsn_covINx, hspf_scratch_storage(237))
   EQUIVALENCE(s_cilsn_neghts, hspf_scratch_storage(238))
   EQUIVALENCE(s_cilsn_xlnmlt, hspf_scratch_storage(239))
   EQUIVALENCE(s_cilsn_rdenpf, hspf_scratch_storage(240))
   EQUIVALENCE(s_cilsn_skyclr, hspf_scratch_storage(241))
   EQUIVALENCE(s_cilsn_snocov, hspf_scratch_storage(242))
   EQUIVALENCE(s_cilsn_dull, hspf_scratch_storage(243))
   EQUIVALENCE(s_cilsn_albedo, hspf_scratch_storage(244))
   EQUIVALENCE(s_cilsn_paktmp, hspf_scratch_storage(245))
   EQUIVALENCE(s_cilsn_dewtmp, hspf_scratch_storage(246))
   EQUIVALENCE(s_cilsn_snotmp, hspf_scratch_storage(247))
   EQUIVALENCE(s_cilsn_snst4, hspf_scratch_storage(248))
   EQUIVALENCE(s_cilsn_rdnsn, hspf_scratch_storage(253))
   EQUIVALENCE(s_cilsn_mneghs, hspf_scratch_storage(254))
   EQUIVALENCE(s_cilsn_packwc, hspf_scratch_storage(255))
   EQUIVALENCE(s_cilsn_neght, hspf_scratch_storage(256))
   EQUIVALENCE(s_cilsn_gmeltr, hspf_scratch_storage(257))
   EQUIVALENCE(s_cilsn_compct, hspf_scratch_storage(258))
   EQUIVALENCE(s_cilsn_snowep, hspf_scratch_storage(259))
   EQUIVALENCE(s_cilsn_mostht, hspf_scratch_storage(260))
   EQUIVALENCE(s_cilsn_vap, hspf_scratch_storage(261))
   EQUIVALENCE(s_cilsn_packfp, hspf_scratch_storage(262))
   EQUIVALENCE(s_cilsn_pffp, hspf_scratch_storage(263))
   EQUIVALENCE(s_cilsn_pwfp, hspf_scratch_storage(264))
   EQUIVALENCE(s_cilsn_pifp, hspf_scratch_storage(265))
   EQUIVALENCE(s_cilsn_pdepfp, hspf_scratch_storage(266))
   EQUIVALENCE(s_cilsn_covxfp, hspf_scratch_storage(267))
   EQUIVALENCE(s_cilsn_nhtsfp, hspf_scratch_storage(268))
   EQUIVALENCE(s_cilsn_xlnmfp, hspf_scratch_storage(269))
   EQUIVALENCE(s_cilsn_rdpffp, hspf_scratch_storage(270))
   EQUIVALENCE(s_cilsn_skycfp, hspf_scratch_storage(271))
   EQUIVALENCE(s_cilsn_snocfp, hspf_scratch_storage(272))
   EQUIVALENCE(s_cilsn_dullfp, hspf_scratch_storage(273))
   EQUIVALENCE(s_cilsn_albfp, hspf_scratch_storage(274))
   EQUIVALENCE(s_cilsn_paktfp, hspf_scratch_storage(275))
   EQUIVALENCE(s_cilsn_dewtfp, hspf_scratch_storage(276))
   EQUIVALENCE(s_cilsn_snotfp, hspf_scratch_storage(277))
   EQUIVALENCE(s_cilsn_sncf1, hspf_scratch_storage(278))
   EQUIVALENCE(s_cilsn_sncf2, hspf_scratch_storage(303))
   EQUIVALENCE(s_cilsn_raINf, hspf_scratch_storage(313))
   EQUIVALENCE(s_cilsn_snffp, hspf_scratch_storage(314))
   EQUIVALENCE(s_cilsn_prnfp, hspf_scratch_storage(315))
   EQUIVALENCE(s_cilsn_snefp, hspf_scratch_storage(316))
   EQUIVALENCE(s_cilsn_wyfp, hspf_scratch_storage(317))
   EQUIVALENCE(s_cilsn_meltfp, hspf_scratch_storage(318))
   EQUIVALENCE(s_cilsn_rnffp, hspf_scratch_storage(319))
   EQUIVALENCE(s_cilsn_dumimp, hspf_scratch_storage(320))
   EQUIVALENCE(s_cilsn_asvec, s_cilsn_airtfg), (s_cilsn_unit, s_cilsn_uunits), (s_cilsn_timfg, &
         s_cilsn_hrfg), (s_cilsn_datim, s_cilsn_yr), (s_cilsn_prec, s_cilsn_snif), (s_cilsn_snpm1, &
         s_cilsn_lat), (s_cilsn_snpm2, s_cilsn_rdcsn), (s_cilsn_snst1, s_cilsn_packf), (&
         s_cilsn_snst2, &
         s_cilsn_rdenpf), (s_cilsn_snst3, s_cilsn_paktmp), (s_cilsn_pack, &
         s_cilsn_snst4), (s_cilsn_snowf, s_cilsn_sncf1(1, 1)), (s_cilsn_prain, s_cilsn_sncf1(2, 1))&
         , (&
         s_cilsn_snowe, s_cilsn_sncf1(3, 1)), (s_cilsn_wyield, s_cilsn_sncf1(4, 1)), (s_cilsn_melt, &
         s_cilsn_sncf1(5, 1)), (s_cilsn_pakin, s_cilsn_sncf2(1, 1)), (s_cilsn_pakdif, &
         s_cilsn_sncf2(2, 1))
   EQUIVALENCE(s_ctsdd_dumx, hspf_scratch_storage(1))
   EQUIVALENCE(s_ctsdd_dumx(1), s_ctsdd_asvec(1))
   EQUIVALENCE(s_ctsde_filesz, hspf_scratch_storage(1))
   EQUIVALENCE(s_ctsde_tdfrec, hspf_scratch_storage(2))
   EQUIVALENCE(s_ctsde_tdlrec, hspf_scratch_storage(3))
   EQUIVALENCE(s_ctsde_freesp, hspf_scratch_storage(4))
   EQUIVALENCE(s_ctsde_tdds, hspf_scratch_storage(5))
   EQUIVALENCE(s_ctsde_TOtds, hspf_scratch_storage(6))
   EQUIVALENCE(s_ctsde_fds, hspf_scratch_storage(7))
   EQUIVALENCE(s_ctsde_reclg, hspf_scratch_storage(8))
   EQUIVALENCE(s_ctsde_tlblsz, hspf_scratch_storage(9))
   EQUIVALENCE(s_ctsde_tdsize, hspf_scratch_storage(10))
   EQUIVALENCE(s_ctsde_tsstyp, hspf_scratch_storage(11))
   EQUIVALENCE(s_ctsde_dummy, hspf_scratch_storage(12))
   EQUIVALENCE(s_ctsde_dumx, hspf_scratch_storage(13))
   EQUIVALENCE(s_ctsde_filesz, s_ctsde_tssdes(1)), (s_ctsde_filesz, s_ctsde_asvec(1))
   EQUIVALENCE(s_ctsdi_dumy, hspf_scratch_storage(1))
   EQUIVALENCE(s_ctsdr_dsno, hspf_scratch_storage(1))
   EQUIVALENCE(s_ctsdr_secure, hspf_scratch_storage(2))
   EQUIVALENCE(s_ctsdr_frec, hspf_scratch_storage(3))
   EQUIVALENCE(s_ctsdr_lrec, hspf_scratch_storage(4))
   EQUIVALENCE(s_ctsdr_fpnt, hspf_scratch_storage(5))
   EQUIVALENCE(s_ctsdr_bpnt, hspf_scratch_storage(6))
   EQUIVALENCE(s_ctsdr_dsno, s_ctsdr_tdrec(1)), (s_ctsdr_dsno, s_ctsdr_tdreci(1))
   EQUIVALENCE(s_ctsla_dumz, hspf_scratch_storage(1))
   EQUIVALENCE(s_ctslb_dsdsno, hspf_scratch_storage(1))
   EQUIVALENCE(s_ctslb_lblsz, hspf_scratch_storage(2))
   EQUIVALENCE(s_ctslb_dsfrec, hspf_scratch_storage(3))
   EQUIVALENCE(s_ctslb_dslrec, hspf_scratch_storage(4))
   EQUIVALENCE(s_ctslb_vofrwd, hspf_scratch_storage(5))
   EQUIVALENCE(s_ctslb_voyear, hspf_scratch_storage(6))
   EQUIVALENCE(s_ctslb_lastyr, hspf_scratch_storage(7))
   EQUIVALENCE(s_ctslb_dssec, hspf_scratch_storage(8))
   EQUIVALENCE(s_ctslb_baseyr, hspf_scratch_storage(9))
   EQUIVALENCE(s_ctslb_vokey, hspf_scratch_storage(10))
   EQUIVALENCE(s_ctslb_keys, hspf_scratch_storage(11))
   EQUIVALENCE(s_ctslb_name, hspf_scratch_storage(111))
   EQUIVALENCE(s_ctslb_units, hspf_scratch_storage(113))
   EQUIVALENCE(s_ctslb_dscmpr, hspf_scratch_storage(114))
   EQUIVALENCE(s_ctslb_yearor, hspf_scratch_storage(115))
   EQUIVALENCE(s_ctslb_obstim, hspf_scratch_storage(116))
   EQUIVALENCE(s_ctslb_sta, hspf_scratch_storage(117))
   EQUIVALENCE(s_ctslb_locatn, hspf_scratch_storage(119))
   EQUIVALENCE(s_ctslb_gapcod, hspf_scratch_storage(129))
   EQUIVALENCE(s_ctslb_dsdelt, hspf_scratch_storage(130))
   EQUIVALENCE(s_ctslb_nmems, hspf_scratch_storage(131))
   EQUIVALENCE(s_ctslb_memnam, hspf_scratch_storage(132))
   EQUIVALENCE(s_ctslb_msub, hspf_scratch_storage(172))
   EQUIVALENCE(s_ctslb_mkind, hspf_scratch_storage(192))
   EQUIVALENCE(s_ctslb_fmt, hspf_scratch_storage(212))
   EQUIVALENCE(s_ctslb_duml, hspf_scratch_storage(232))
   EQUIVALENCE(s_ctslb_dsdsno, s_ctslb_dslabl(1))
   EQUIVALENCE(s_ctslr_dsdsno, hspf_scratch_storage(1))
   EQUIVALENCE(s_ctslr_lblsz, hspf_scratch_storage(2))
   EQUIVALENCE(s_ctslr_dsfrec, hspf_scratch_storage(3))
   EQUIVALENCE(s_ctslr_dslrec, hspf_scratch_storage(4))
   EQUIVALENCE(s_ctslr_vofrwd, hspf_scratch_storage(5))
   EQUIVALENCE(s_ctslr_voyear, hspf_scratch_storage(6))
   EQUIVALENCE(s_ctslr_lastyr, hspf_scratch_storage(7))
   EQUIVALENCE(s_ctslr_dssec, hspf_scratch_storage(8))
   EQUIVALENCE(s_ctslr_baseyr, hspf_scratch_storage(9))
   EQUIVALENCE(s_ctslr_vokey, hspf_scratch_storage(10))
   EQUIVALENCE(s_ctslr_keys, hspf_scratch_storage(11))
   EQUIVALENCE(s_ctslr_name, hspf_scratch_storage(111))
   EQUIVALENCE(s_ctslr_units, hspf_scratch_storage(113))
   EQUIVALENCE(s_ctslr_dscmpr, hspf_scratch_storage(114))
   EQUIVALENCE(s_ctslr_yearor, hspf_scratch_storage(115))
   EQUIVALENCE(s_ctslr_obstim, hspf_scratch_storage(116))
   EQUIVALENCE(s_ctslr_sta, hspf_scratch_storage(117))
   EQUIVALENCE(s_ctslr_locatn, hspf_scratch_storage(119))
   EQUIVALENCE(s_ctslr_gapcod, hspf_scratch_storage(129))
   EQUIVALENCE(s_ctslr_dsdelt, hspf_scratch_storage(130))
   EQUIVALENCE(s_ctslr_nmems, hspf_scratch_storage(131))
   EQUIVALENCE(s_ctslr_memnam, hspf_scratch_storage(132))
   EQUIVALENCE(s_ctslr_msub, hspf_scratch_storage(172))
   EQUIVALENCE(s_ctslr_mkind, hspf_scratch_storage(192))
   EQUIVALENCE(s_ctslr_fmt, hspf_scratch_storage(212))
   EQUIVALENCE(s_ctslr_dumlab, hspf_scratch_storage(232))
   EQUIVALENCE(s_ctslr_dsdsno, s_ctslr_dslabl(1)), (s_ctslr_dsdsno, s_ctslr_tbuff(1))
END MODULE hspf_scratch_state

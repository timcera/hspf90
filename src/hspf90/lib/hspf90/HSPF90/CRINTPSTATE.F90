MODULE hspf_crintp_storage
   USE hspf_crintp_parameters, ONLY: &
         maxftb, &
         maxmdt, &
         maxopn, &
         maxtbl, &
         maxttb, &
         maxttp, &
         maxvnm, &
         mxrow
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INTEGER :: crintp_storage(347000)
   INTEGER :: crinv1_file(15)
   INTEGER :: crinv1_dumt1
   INTEGER :: crinv1_dumt2
   INTEGER :: crinv1_dumt3
   INTEGER :: crinv1_wcount(10)
   INTEGER :: crinv1_ecount
   INTEGER :: crinv1_outlev
   INTEGER :: crinv1_resmfg
   INTEGER :: crinv1_nivls
   INTEGER :: crinv1_ivllib(20)
   INTEGER :: crinv1_nxgrps
   INTEGER :: crinv1_exgtab(5, 10)
   INTEGER :: crinv1_ngrps
   INTEGER :: crinv1_grptab(5, 10)
   INTEGER :: crinv1_nopns
   INTEGER :: crinv1_opno
   INTEGER :: crinv1_opntab(20, maxopn)
   INTEGER :: crinv1_nftabs
   INTEGER :: crinv1_tabinx(maxftb, 3)
   INTEGER :: crinv1_nmdats
   INTEGER :: crinv1_mdtinx(maxmdt, 3)
   INTEGER :: crinv1_dum(10192)
   EQUIVALENCE(crinv1_file, crintp_storage(1)), &
         (crinv1_dumt1, crintp_storage(16)), &
         (crinv1_dumt2, crintp_storage(17)), &
         (crinv1_dumt3, crintp_storage(18))
   EQUIVALENCE(crinv1_wcount, crintp_storage(19)), &
         (crinv1_ecount, crintp_storage(29)), &
         (crinv1_outlev, crintp_storage(30)), &
         (crinv1_resmfg, crintp_storage(31))
   EQUIVALENCE(crinv1_nivls, crintp_storage(32)), &
         (crinv1_ivllib, crintp_storage(33)), &
         (crinv1_nxgrps, crintp_storage(53)), &
         (crinv1_exgtab, crintp_storage(54))
   EQUIVALENCE(crinv1_ngrps, crintp_storage(104)), &
         (crinv1_grptab, crintp_storage(105)), &
         (crinv1_nopns, crintp_storage(155)), &
         (crinv1_opno, crintp_storage(156))
   EQUIVALENCE(crinv1_opntab, crintp_storage(157)), &
         (crinv1_nftabs, crintp_storage(20157)), &
         (crinv1_tabinx, crintp_storage(20158)), &
         (crinv1_nmdats, crintp_storage(21658))
   EQUIVALENCE(crinv1_mdtinx, crintp_storage(21659)), &
         (crinv1_dum, crintp_storage(21809))
   INTEGER :: crinv2_file(15)
   INTEGER :: crinv2_dumt1
   INTEGER :: crinv2_dumt2
   INTEGER :: crinv2_dumt3
   INTEGER :: crinv2_wcount(10)
   INTEGER :: crinv2_ecount
   INTEGER :: crinv2_outlev
   INTEGER :: crinv2_resmfg
   INTEGER :: crinv2_nivls
   INTEGER :: crinv2_ivllib(20)
   INTEGER :: crinv2_nxgrps
   INTEGER :: crinv2_exgtab(5, 10)
   INTEGER :: crinv2_ngrps
   INTEGER :: crinv2_grptab(5, 10)
   INTEGER :: crinv2_nopns
   INTEGER :: crinv2_opno
   INTEGER :: crinv2_opntab(20, maxopn)
   INTEGER :: crinv2_nftabs
   INTEGER :: crinv2_tabinx(maxftb, 3)
   INTEGER :: crinv2_nmdats
   INTEGER :: crinv2_mdtinx(maxmdt, 3)
   INTEGER :: crinv2_dumt4(2)
   INTEGER :: crinv2_optno
   INTEGER :: crinv2_ntabts
   INTEGER :: crinv2_ltabts
   INTEGER :: crinv2_dumt5(3, maxttp)
   INTEGER :: crinv2_tabdim(maxttp)
   INTEGER :: crinv2_kyst(maxtbl)
   INTEGER :: crinv2_tabkst(maxtbl)
   INTEGER :: crinv2_tabknd(maxtbl)
   INTEGER :: crinv2_dum(8387)
   EQUIVALENCE(crinv2_file, crintp_storage(1)), &
         (crinv2_dumt1, crintp_storage(16)), &
         (crinv2_dumt2, crintp_storage(17)), &
         (crinv2_dumt3, crintp_storage(18))
   EQUIVALENCE(crinv2_wcount, crintp_storage(19)), &
         (crinv2_ecount, crintp_storage(29)), &
         (crinv2_outlev, crintp_storage(30)), &
         (crinv2_resmfg, crintp_storage(31))
   EQUIVALENCE(crinv2_nivls, crintp_storage(32)), &
         (crinv2_ivllib, crintp_storage(33)), &
         (crinv2_nxgrps, crintp_storage(53)), &
         (crinv2_exgtab, crintp_storage(54))
   EQUIVALENCE(crinv2_ngrps, crintp_storage(104)), &
         (crinv2_grptab, crintp_storage(105)), &
         (crinv2_nopns, crintp_storage(155)), &
         (crinv2_opno, crintp_storage(156))
   EQUIVALENCE(crinv2_opntab, crintp_storage(157)), &
         (crinv2_nftabs, crintp_storage(20157)), &
         (crinv2_tabinx, crintp_storage(20158)), &
         (crinv2_nmdats, crintp_storage(21658))
   EQUIVALENCE(crinv2_mdtinx, crintp_storage(21659)), &
         (crinv2_dumt4, crintp_storage(21809)), &
         (crinv2_optno, crintp_storage(21811)), &
         (crinv2_ntabts, crintp_storage(21812))
   EQUIVALENCE(crinv2_ltabts, crintp_storage(21813)), &
         (crinv2_dumt5, crintp_storage(21814)), &
         (crinv2_tabdim, crintp_storage(22264)), &
         (crinv2_kyst, crintp_storage(22414))
   EQUIVALENCE(crinv2_tabkst, crintp_storage(22814)), &
         (crinv2_tabknd, crintp_storage(23214)), &
         (crinv2_dum, crintp_storage(23614))
   INTEGER :: crinv3_file(15)
   INTEGER :: crinv3_dumt1
   INTEGER :: crinv3_dumt2
   INTEGER :: crinv3_dumt3
   INTEGER :: crinv3_wcount(10)
   INTEGER :: crinv3_ecount
   INTEGER :: crinv3_outlev
   INTEGER :: crinv3_resmfg
   INTEGER :: crinv3_nivls
   INTEGER :: crinv3_ivllib(20)
   INTEGER :: crinv3_nxgrps
   INTEGER :: crinv3_exgtab(5, 10)
   INTEGER :: crinv3_ngrps
   INTEGER :: crinv3_grptab(5, 10)
   INTEGER :: crinv3_nopns
   INTEGER :: crinv3_opno
   INTEGER :: crinv3_opntab(20, maxopn)
   INTEGER :: crinv3_dums(2)
   INTEGER :: crinv3_svolno
   INTEGER :: crinv3_snum
   INTEGER :: crinv3_sdelt
   INTEGER :: crinv3_sunits
   INTEGER :: crinv3_dumg1(2)
   INTEGER :: crinv3_samdcd
   INTEGER :: crinv3_sgapcd
   INTEGER :: crinv3_sfrc
   INTEGER :: crinv3_snts
   INTEGER :: crinv3_stabl(10, maxttb)
   INTEGER :: crinv3_dumt(2)
   INTEGER :: crinv3_tvolno
   INTEGER :: crinv3_tnum
   INTEGER :: crinv3_tdelt
   INTEGER :: crinv3_tunits
   INTEGER :: crinv3_dumg2(2)
   INTEGER :: crinv3_tamdcd
   INTEGER :: crinv3_tgapcd
   INTEGER :: crinv3_tfrc
   INTEGER :: crinv3_tnts
   INTEGER :: crinv3_ttabl(10, maxttb)
   INTEGER :: crinv3_dumk(23)
   INTEGER :: crinv3_fmtinf(2, 6)
   INTEGER :: crinv3_tdfrec
   INTEGER :: crinv3_tdds
   INTEGER :: crinv3_totds
   INTEGER :: crinv3_reclt
   INTEGER :: crinv3_tdsize
   INTEGER :: crinv3_duml(8)
   INTEGER :: crinv3_trntab(9, 3, 3)
   INTEGER :: crinv3_avfg(mxrow)
   INTEGER :: crinv3_relfg(mxrow)
   INTEGER :: crinv3_dumtsr(280)
   INTEGER :: crinv3_dsdsno
   INTEGER :: crinv3_lblsz
   INTEGER :: crinv3_dsfrec
   INTEGER :: crinv3_dslrec
   INTEGER :: crinv3_vofrwd
   INTEGER :: crinv3_voyear
   INTEGER :: crinv3_lastyr
   INTEGER :: crinv3_dssec
   INTEGER :: crinv3_baseyr
   INTEGER :: crinv3_vokey
   INTEGER :: crinv3_keys(100)
   INTEGER :: crinv3_name(2)
   INTEGER :: crinv3_units
   INTEGER :: crinv3_dscmpr
   INTEGER :: crinv3_yearor
   INTEGER :: crinv3_obstim
   INTEGER :: crinv3_sta(2)
   INTEGER :: crinv3_locatn(10)
   INTEGER :: crinv3_gapcod
   INTEGER :: crinv3_dsdelt
   INTEGER :: crinv3_nmems
   INTEGER :: crinv3_imemnm(2, 20)
   INTEGER :: crinv3_msub(20)
   INTEGER :: crinv3_mkind(20)
   INTEGER :: crinv3_fmt(20)
   INTEGER :: crinv3_dumlab(294)
   INTEGER :: crinv3_dum(886)
   REAL :: crinv3_stablr(10, maxttb)
   REAL :: crinv3_ttablr(10, maxttb)
   REAL :: crinv3_dslabl(256)
   REAL :: crinv3_tbuff(545)
   EQUIVALENCE(crinv3_file, crintp_storage(1)), &
         (crinv3_dumt1, crintp_storage(16)), &
         (crinv3_dumt2, crintp_storage(17)), &
         (crinv3_dumt3, crintp_storage(18))
   EQUIVALENCE(crinv3_wcount, crintp_storage(19)), &
         (crinv3_ecount, crintp_storage(29)), &
         (crinv3_outlev, crintp_storage(30)), &
         (crinv3_resmfg, crintp_storage(31))
   EQUIVALENCE(crinv3_nivls, crintp_storage(32)), &
         (crinv3_ivllib, crintp_storage(33)), &
         (crinv3_nxgrps, crintp_storage(53)), &
         (crinv3_exgtab, crintp_storage(54))
   EQUIVALENCE(crinv3_ngrps, crintp_storage(104)), &
         (crinv3_grptab, crintp_storage(105)), &
         (crinv3_nopns, crintp_storage(155)), &
         (crinv3_opno, crintp_storage(156))
   EQUIVALENCE(crinv3_opntab, crintp_storage(157)), &
         (crinv3_dums, crintp_storage(20157)), &
         (crinv3_svolno, crintp_storage(20159)), &
         (crinv3_snum, crintp_storage(20160))
   EQUIVALENCE(crinv3_sdelt, crintp_storage(20161)), &
         (crinv3_sunits, crintp_storage(20162)), &
         (crinv3_dumg1, crintp_storage(20163)), &
         (crinv3_samdcd, crintp_storage(20165))
   EQUIVALENCE(crinv3_sgapcd, crintp_storage(20166)), &
         (crinv3_sfrc, crintp_storage(20167)), &
         (crinv3_snts, crintp_storage(20168)), &
         (crinv3_stabl, crintp_storage(20169))
   EQUIVALENCE(crinv3_dumt, crintp_storage(22669)), &
         (crinv3_tvolno, crintp_storage(22671)), &
         (crinv3_tnum, crintp_storage(22672)), &
         (crinv3_tdelt, crintp_storage(22673))
   EQUIVALENCE(crinv3_tunits, crintp_storage(22674)), &
         (crinv3_dumg2, crintp_storage(22675)), &
         (crinv3_tamdcd, crintp_storage(22677)), &
         (crinv3_tgapcd, crintp_storage(22678))
   EQUIVALENCE(crinv3_tfrc, crintp_storage(22679)), &
         (crinv3_tnts, crintp_storage(22680)), &
         (crinv3_ttabl, crintp_storage(22681)), &
         (crinv3_dumk, crintp_storage(25181))
   EQUIVALENCE(crinv3_fmtinf, crintp_storage(25204)), &
         (crinv3_tdfrec, crintp_storage(25216)), &
         (crinv3_tdds, crintp_storage(25217)), &
         (crinv3_totds, crintp_storage(25218))
   EQUIVALENCE(crinv3_reclt, crintp_storage(25219)), &
         (crinv3_tdsize, crintp_storage(25220)), &
         (crinv3_duml, crintp_storage(25221)), &
         (crinv3_trntab, crintp_storage(25229))
   EQUIVALENCE(crinv3_avfg, crintp_storage(25310)), &
         (crinv3_relfg, crintp_storage(185310)), &
         (crinv3_dumtsr, crintp_storage(345310)), &
         (crinv3_dsdsno, crintp_storage(345590))
   EQUIVALENCE(crinv3_lblsz, crintp_storage(345591)), &
         (crinv3_dsfrec, crintp_storage(345592)), &
         (crinv3_dslrec, crintp_storage(345593)), &
         (crinv3_vofrwd, crintp_storage(345594))
   EQUIVALENCE(crinv3_voyear, crintp_storage(345595)), &
         (crinv3_lastyr, crintp_storage(345596)), &
         (crinv3_dssec, crintp_storage(345597)), &
         (crinv3_baseyr, crintp_storage(345598))
   EQUIVALENCE(crinv3_vokey, crintp_storage(345599)), &
         (crinv3_keys, crintp_storage(345600)), &
         (crinv3_name, crintp_storage(345700)), &
         (crinv3_units, crintp_storage(345702))
   EQUIVALENCE(crinv3_dscmpr, crintp_storage(345703)), &
         (crinv3_yearor, crintp_storage(345704)), &
         (crinv3_obstim, crintp_storage(345705)), &
         (crinv3_sta, crintp_storage(345706))
   EQUIVALENCE(crinv3_locatn, crintp_storage(345708)), &
         (crinv3_gapcod, crintp_storage(345718)), &
         (crinv3_dsdelt, crintp_storage(345719)), &
         (crinv3_nmems, crintp_storage(345720))
   EQUIVALENCE(crinv3_imemnm, crintp_storage(345721)), &
         (crinv3_msub, crintp_storage(345761)), &
         (crinv3_mkind, crintp_storage(345781)), &
         (crinv3_fmt, crintp_storage(345801))
   EQUIVALENCE(crinv3_dumlab, crintp_storage(345821)), &
         (crinv3_dum, crintp_storage(346115)), &
         (crinv3_stablr, crintp_storage(20169)), &
         (crinv3_ttablr, crintp_storage(22681))
   EQUIVALENCE(crinv3_dslabl, crintp_storage(345590)), &
         (crinv3_tbuff, crintp_storage(345590))
   INTEGER :: crinv4_filet(15)
   INTEGER :: crinv4_dumt1
   INTEGER :: crinv4_dumt2
   INTEGER :: crinv4_dumt3
   INTEGER :: crinv4_wcount(10)
   INTEGER :: crinv4_ecount
   INTEGER :: crinv4_outlev
   INTEGER :: crinv4_resmfg
   INTEGER :: crinv4_nivls
   INTEGER :: crinv4_ivllib(20)
   INTEGER :: crinv4_nxgrps
   INTEGER :: crinv4_exgtab(5, 10)
   INTEGER :: crinv4_ngrps
   INTEGER :: crinv4_grptab(5, 10)
   INTEGER :: crinv4_nopns
   INTEGER :: crinv4_opno
   INTEGER :: crinv4_opntab(20, maxopn)
   INTEGER :: crinv4_svol(2)
   INTEGER :: crinv4_svolno
   INTEGER :: crinv4_snum
   INTEGER :: crinv4_sdelt
   INTEGER :: crinv4_sunits
   INTEGER :: crinv4_sgrpn(2)
   INTEGER :: crinv4_samdcd
   INTEGER :: crinv4_sgapcd
   INTEGER :: crinv4_sfrc
   INTEGER :: crinv4_snts
   INTEGER :: crinv4_stabl(10, maxttb)
   INTEGER :: crinv4_tvol(2)
   INTEGER :: crinv4_tvolno
   INTEGER :: crinv4_tnum
   INTEGER :: crinv4_tdelt
   INTEGER :: crinv4_tunits
   INTEGER :: crinv4_tgrpn(2)
   INTEGER :: crinv4_tamdcd
   INTEGER :: crinv4_tgapcd
   INTEGER :: crinv4_tfrc
   INTEGER :: crinv4_tnts
   INTEGER :: crinv4_ttabl(10, maxttb)
   INTEGER :: crinv4_dumk(23)
   INTEGER :: crinv4_fmtinf(2, 6)
   INTEGER :: crinv4_tdfrec
   INTEGER :: crinv4_tdds
   INTEGER :: crinv4_totds
   INTEGER :: crinv4_reclt
   INTEGER :: crinv4_tdsize
   INTEGER :: crinv4_duml(8)
   INTEGER :: crinv4_trntab(9, 3, 3)
   INTEGER :: crinv4_avfg(mxrow)
   INTEGER :: crinv4_relfg(mxrow)
   INTEGER :: crinv4_amode
   INTEGER :: crinv4_ncomps
   INTEGER :: crinv4_volcod
   INTEGER :: crinv4_file
   INTEGER :: crinv4_deltat
   INTEGER :: crinv4_frec
   INTEGER :: crinv4_lrec
   INTEGER :: crinv4_compr
   INTEGER :: crinv4_totcom
   INTEGER :: crinv4_fmtcls
   INTEGER :: crinv4_begyr
   INTEGER :: crinv4_tendr
   INTEGER :: crinv4_lgap
   INTEGER :: crinv4_tgap
   INTEGER :: crinv4_ltrnfg
   INTEGER :: crinv4_votsb
   INTEGER :: crinv4_volfrm
   INTEGER :: crinv4_votfrm
   INTEGER :: crinv4_bcwbti
   INTEGER :: crinv4_bcwnov
   INTEGER :: crinv4_inpstr
   INTEGER :: crinv4_endf
   INTEGER :: crinv4_year
   INTEGER :: crinv4_mo
   INTEGER :: crinv4_day
   INTEGER :: crinv4_lpyrfg
   INTEGER :: crinv4_nrem
   INTEGER :: crinv4_tyrend
   INTEGER :: crinv4_frmtim
   INTEGER :: crinv4_tzero
   INTEGER :: crinv4_tlast
   INTEGER :: crinv4_ucnt
   INTEGER :: crinv4_zcnt
   INTEGER :: crinv4_vopadr(20)
   INTEGER :: crinv4_offset(20)
   INTEGER :: crinv4_stkind(20)
   INTEGER :: crinv4_sttran(20)
   INTEGER :: crinv4_inmode(20)
   INTEGER :: crinv4_inpdat(6)
   INTEGER :: crinv4_svolx(2)
   INTEGER :: crinv4_snumx
   INTEGER :: crinv4_sgrpnx(2)
   INTEGER :: crinv4_smemn(2)
   INTEGER :: crinv4_smemsb(2)
   INTEGER :: crinv4_tvolx(2)
   INTEGER :: crinv4_tnumx
   INTEGER :: crinv4_tgrpnx(2)
   INTEGER :: crinv4_tmemn(2)
   INTEGER :: crinv4_tmemsb(2)
   INTEGER :: crinv4_dummf
   INTEGER :: crinv4_messu
   INTEGER :: crinv4_ucifl
   INTEGER :: crinv4_tsgetf
   INTEGER :: crinv4_tsputf
   INTEGER :: crinv4_workfl
   INTEGER :: crinv4_msgfl
   INTEGER :: crinv4_ratio
   INTEGER :: crinv4_tssfl
   INTEGER :: crinv4_badr
   INTEGER :: crinv4_blen
   INTEGER :: crinv4_cwf
   INTEGER :: crinv4_forflg
   INTEGER :: crinv4_bmtflg
   INTEGER :: crinv4_extf
   INTEGER :: crinv4_trcno
   INTEGER :: crinv4_vobuff
   INTEGER :: crinv4_endbuf
   INTEGER :: crinv4_dsdsno
   INTEGER :: crinv4_lblsz
   INTEGER :: crinv4_dsfrec
   INTEGER :: crinv4_dslrec
   INTEGER :: crinv4_vofrwd
   INTEGER :: crinv4_voyear
   INTEGER :: crinv4_lastyr
   INTEGER :: crinv4_dssec
   INTEGER :: crinv4_baseyr
   INTEGER :: crinv4_vokey
   INTEGER :: crinv4_keys(100)
   INTEGER :: crinv4_name(2)
   INTEGER :: crinv4_units
   INTEGER :: crinv4_dscmpr
   INTEGER :: crinv4_yearor
   INTEGER :: crinv4_obstim
   INTEGER :: crinv4_sta(2)
   INTEGER :: crinv4_locatn(10)
   INTEGER :: crinv4_gapcod
   INTEGER :: crinv4_dsdelt
   INTEGER :: crinv4_nmems
   INTEGER :: crinv4_imemnm(2, 20)
   INTEGER :: crinv4_msub(20)
   INTEGER :: crinv4_mkind(20)
   INTEGER :: crinv4_fmt(20)
   INTEGER :: crinv4_dumlab(294)
   REAL :: crinv4_gapval
   REAL :: crinv4_a(20)
   REAL :: crinv4_b(20)
   REAL :: crinv4_pvar(20)
   REAL :: crinv4_rratio
   REAL :: crinv4_xvar(20)
   REAL :: crinv4_ws(22)
   REAL :: crinv4_aratio
   INTEGER :: crinv4_dum(886)
   INTEGER :: crinv4_instr(200)
   INTEGER :: crinv4_ctypi(2)
   INTEGER :: crinv4_qlfg
   INTEGER :: crinv4_crdseq(3)
   INTEGER :: crinv4_bcw
   INTEGER :: crinv4_aggrfg
   INTEGER :: crinv4_oldoff
   INTEGER :: crinv4_crdno
   REAL :: crinv4_stablr(10, maxttb)
   REAL :: crinv4_ttablr(10, maxttb)
   REAL :: crinv4_dslabl(256)
   REAL :: crinv4_tbuff(545)
   EQUIVALENCE(crinv4_filet, crintp_storage(1)), &
         (crinv4_dumt1, crintp_storage(16)), &
         (crinv4_dumt2, crintp_storage(17)), &
         (crinv4_dumt3, crintp_storage(18))
   EQUIVALENCE(crinv4_wcount, crintp_storage(19)), &
         (crinv4_ecount, crintp_storage(29)), &
         (crinv4_outlev, crintp_storage(30)), &
         (crinv4_resmfg, crintp_storage(31))
   EQUIVALENCE(crinv4_nivls, crintp_storage(32)), &
         (crinv4_ivllib, crintp_storage(33)), &
         (crinv4_nxgrps, crintp_storage(53)), &
         (crinv4_exgtab, crintp_storage(54))
   EQUIVALENCE(crinv4_ngrps, crintp_storage(104)), &
         (crinv4_grptab, crintp_storage(105)), &
         (crinv4_nopns, crintp_storage(155)), &
         (crinv4_opno, crintp_storage(156))
   EQUIVALENCE(crinv4_opntab, crintp_storage(157)), &
         (crinv4_svol, crintp_storage(20157)), &
         (crinv4_svolno, crintp_storage(20159)), &
         (crinv4_snum, crintp_storage(20160))
   EQUIVALENCE(crinv4_sdelt, crintp_storage(20161)), &
         (crinv4_sunits, crintp_storage(20162)), &
         (crinv4_sgrpn, crintp_storage(20163)), &
         (crinv4_samdcd, crintp_storage(20165))
   EQUIVALENCE(crinv4_sgapcd, crintp_storage(20166)), &
         (crinv4_sfrc, crintp_storage(20167)), &
         (crinv4_snts, crintp_storage(20168)), &
         (crinv4_stabl, crintp_storage(20169))
   EQUIVALENCE(crinv4_tvol, crintp_storage(22669)), &
         (crinv4_tvolno, crintp_storage(22671)), &
         (crinv4_tnum, crintp_storage(22672)), &
         (crinv4_tdelt, crintp_storage(22673))
   EQUIVALENCE(crinv4_tunits, crintp_storage(22674)), &
         (crinv4_tgrpn, crintp_storage(22675)), &
         (crinv4_tamdcd, crintp_storage(22677)), &
         (crinv4_tgapcd, crintp_storage(22678))
   EQUIVALENCE(crinv4_tfrc, crintp_storage(22679)), &
         (crinv4_tnts, crintp_storage(22680)), &
         (crinv4_ttabl, crintp_storage(22681)), &
         (crinv4_dumk, crintp_storage(25181))
   EQUIVALENCE(crinv4_fmtinf, crintp_storage(25204)), &
         (crinv4_tdfrec, crintp_storage(25216)), &
         (crinv4_tdds, crintp_storage(25217)), &
         (crinv4_totds, crintp_storage(25218))
   EQUIVALENCE(crinv4_reclt, crintp_storage(25219)), &
         (crinv4_tdsize, crintp_storage(25220)), &
         (crinv4_duml, crintp_storage(25221)), &
         (crinv4_trntab, crintp_storage(25229))
   EQUIVALENCE(crinv4_avfg, crintp_storage(25310)), &
         (crinv4_relfg, crintp_storage(185310)), &
         (crinv4_amode, crintp_storage(345310)), &
         (crinv4_ncomps, crintp_storage(345311))
   EQUIVALENCE(crinv4_volcod, crintp_storage(345312)), &
         (crinv4_file, crintp_storage(345313)), &
         (crinv4_deltat, crintp_storage(345314)), &
         (crinv4_frec, crintp_storage(345315))
   EQUIVALENCE(crinv4_lrec, crintp_storage(345316)), &
         (crinv4_compr, crintp_storage(345317)), &
         (crinv4_totcom, crintp_storage(345318)), &
         (crinv4_fmtcls, crintp_storage(345319))
   EQUIVALENCE(crinv4_begyr, crintp_storage(345320)), &
         (crinv4_tendr, crintp_storage(345321)), &
         (crinv4_lgap, crintp_storage(345322)), &
         (crinv4_tgap, crintp_storage(345323))
   EQUIVALENCE(crinv4_gapval, crintp_storage(345324)), &
         (crinv4_ltrnfg, crintp_storage(345325)), &
         (crinv4_votsb, crintp_storage(345326)), &
         (crinv4_volfrm, crintp_storage(345327))
   EQUIVALENCE(crinv4_votfrm, crintp_storage(345328)), &
         (crinv4_bcwbti, crintp_storage(345329)), &
         (crinv4_bcwnov, crintp_storage(345330)), &
         (crinv4_inpstr, crintp_storage(345331))
   EQUIVALENCE(crinv4_endf, crintp_storage(345332)), &
         (crinv4_year, crintp_storage(345333)), &
         (crinv4_mo, crintp_storage(345334)), &
         (crinv4_day, crintp_storage(345335))
   EQUIVALENCE(crinv4_lpyrfg, crintp_storage(345336)), &
         (crinv4_nrem, crintp_storage(345337)), &
         (crinv4_tyrend, crintp_storage(345338)), &
         (crinv4_frmtim, crintp_storage(345339))
   EQUIVALENCE(crinv4_tzero, crintp_storage(345340)), &
         (crinv4_tlast, crintp_storage(345341)), &
         (crinv4_ucnt, crintp_storage(345342)), &
         (crinv4_zcnt, crintp_storage(345343))
   EQUIVALENCE(crinv4_vopadr, crintp_storage(345344)), &
         (crinv4_offset, crintp_storage(345364)), &
         (crinv4_stkind, crintp_storage(345384)), &
         (crinv4_sttran, crintp_storage(345404))
   EQUIVALENCE(crinv4_inmode, crintp_storage(345424)), &
         (crinv4_a, crintp_storage(345444)), &
         (crinv4_b, crintp_storage(345464)), &
         (crinv4_pvar, crintp_storage(345484))
   EQUIVALENCE(crinv4_inpdat, crintp_storage(345504)), &
         (crinv4_svolx, crintp_storage(345510)), &
         (crinv4_snumx, crintp_storage(345512)), &
         (crinv4_sgrpnx, crintp_storage(345513))
   EQUIVALENCE(crinv4_smemn, crintp_storage(345515)), &
         (crinv4_smemsb, crintp_storage(345517)), &
         (crinv4_aratio, crintp_storage(345519)), &
         (crinv4_tvolx, crintp_storage(345520))
   EQUIVALENCE(crinv4_tnumx, crintp_storage(345522)), &
         (crinv4_tgrpnx, crintp_storage(345523)), &
         (crinv4_tmemn, crintp_storage(345525)), &
         (crinv4_tmemsb, crintp_storage(345527))
   EQUIVALENCE(crinv4_dummf, crintp_storage(345529)), &
         (crinv4_messu, crintp_storage(345530)), &
         (crinv4_ucifl, crintp_storage(345531)), &
         (crinv4_tsgetf, crintp_storage(345532))
   EQUIVALENCE(crinv4_tsputf, crintp_storage(345533)), &
         (crinv4_workfl, crintp_storage(345534)), &
         (crinv4_msgfl, crintp_storage(345535)), &
         (crinv4_ratio, crintp_storage(345536))
   EQUIVALENCE(crinv4_rratio, crintp_storage(345537)), &
         (crinv4_xvar, crintp_storage(345538)), &
         (crinv4_ws, crintp_storage(345558)), &
         (crinv4_tssfl, crintp_storage(345580))
   EQUIVALENCE(crinv4_badr, crintp_storage(345581)), &
         (crinv4_blen, crintp_storage(345582)), &
         (crinv4_cwf, crintp_storage(345583)), &
         (crinv4_forflg, crintp_storage(345584))
   EQUIVALENCE(crinv4_bmtflg, crintp_storage(345585)), &
         (crinv4_extf, crintp_storage(345586)), &
         (crinv4_trcno, crintp_storage(345587)), &
         (crinv4_vobuff, crintp_storage(345588))
   EQUIVALENCE(crinv4_endbuf, crintp_storage(345589)), &
         (crinv4_dsdsno, crintp_storage(345590)), &
         (crinv4_lblsz, crintp_storage(345591)), &
         (crinv4_dsfrec, crintp_storage(345592))
   EQUIVALENCE(crinv4_dslrec, crintp_storage(345593)), &
         (crinv4_vofrwd, crintp_storage(345594)), &
         (crinv4_voyear, crintp_storage(345595)), &
         (crinv4_lastyr, crintp_storage(345596))
   EQUIVALENCE(crinv4_dssec, crintp_storage(345597)), &
         (crinv4_baseyr, crintp_storage(345598)), &
         (crinv4_vokey, crintp_storage(345599)), &
         (crinv4_keys, crintp_storage(345600))
   EQUIVALENCE(crinv4_name, crintp_storage(345700)), &
         (crinv4_units, crintp_storage(345702)), &
         (crinv4_dscmpr, crintp_storage(345703)), &
         (crinv4_yearor, crintp_storage(345704))
   EQUIVALENCE(crinv4_obstim, crintp_storage(345705)), &
         (crinv4_sta, crintp_storage(345706)), &
         (crinv4_locatn, crintp_storage(345708)), &
         (crinv4_gapcod, crintp_storage(345718))
   EQUIVALENCE(crinv4_dsdelt, crintp_storage(345719)), &
         (crinv4_nmems, crintp_storage(345720)), &
         (crinv4_imemnm, crintp_storage(345721)), &
         (crinv4_msub, crintp_storage(345761))
   EQUIVALENCE(crinv4_mkind, crintp_storage(345781)), &
         (crinv4_fmt, crintp_storage(345801)), &
         (crinv4_dumlab, crintp_storage(345821)), &
         (crinv4_dum, crintp_storage(346115))
   EQUIVALENCE(crinv4_stablr, crintp_storage(20169)), &
         (crinv4_ttablr, crintp_storage(22681)), &
         (crinv4_instr, crintp_storage(345310)), &
         (crinv4_ctypi, crintp_storage(345315))
   EQUIVALENCE(crinv4_qlfg, crintp_storage(345317)), &
         (crinv4_crdseq, crintp_storage(345326)), &
         (crinv4_bcw, crintp_storage(345329)), &
         (crinv4_aggrfg, crintp_storage(345336))
   EQUIVALENCE(crinv4_oldoff, crintp_storage(345340)), &
         (crinv4_crdno, crintp_storage(345342)), &
         (crinv4_dslabl, crintp_storage(345590)), &
         (crinv4_tbuff, crintp_storage(345590))
   INTEGER :: crinspec_file(15)
   INTEGER :: crinspec_dumt1
   INTEGER :: crinspec_dumt2
   INTEGER :: crinspec_dumt3
   INTEGER :: crinspec_wcount(10)
   INTEGER :: crinspec_ecount
   INTEGER :: crinspec_outlev
   INTEGER :: crinspec_resmfg
   INTEGER :: crinspec_nivls
   INTEGER :: crinspec_ivllib(20)
   INTEGER :: crinspec_nxgrps
   INTEGER :: crinspec_exgtab(5, 10)
   INTEGER :: crinspec_ngrps
   INTEGER :: crinspec_grptab(5, 10)
   INTEGER :: crinspec_nopns
   INTEGER :: crinspec_opno
   INTEGER :: crinspec_opntab(20, maxopn)
   INTEGER :: crinspec_vdim(3, maxvnm)
   INTEGER :: crinspec_vloc(maxvnm)
   INTEGER :: crinspec_lospfl(15)
   INTEGER :: crinspec_lospst(15)
   INTEGER :: crinspec_lospky(15)
   INTEGER :: crinspec_losplv(15)
   INTEGER :: crinspec_lospnu(15)
   INTEGER :: crinspec_lonam(15)
   INTEGER :: crinspec_lonum(15)
   INTEGER :: crinspec_dum(4939)
   EQUIVALENCE(crinspec_file, crintp_storage(1)), &
         (crinspec_dumt1, crintp_storage(16)), &
         (crinspec_dumt2, crintp_storage(17)), &
         (crinspec_dumt3, crintp_storage(18))
   EQUIVALENCE(crinspec_wcount, crintp_storage(19)), &
         (crinspec_ecount, crintp_storage(29)), &
         (crinspec_outlev, crintp_storage(30)), &
         (crinspec_resmfg, crintp_storage(31))
   EQUIVALENCE(crinspec_nivls, crintp_storage(32)), &
         (crinspec_ivllib, crintp_storage(33)), &
         (crinspec_nxgrps, crintp_storage(53)), &
         (crinspec_exgtab, crintp_storage(54))
   EQUIVALENCE(crinspec_ngrps, crintp_storage(104)), &
         (crinspec_grptab, crintp_storage(105)), &
         (crinspec_nopns, crintp_storage(155)), &
         (crinspec_opno, crintp_storage(156))
   EQUIVALENCE(crinspec_opntab, crintp_storage(157)), &
         (crinspec_vdim, crintp_storage(20157)), &
         (crinspec_vloc, crintp_storage(25557)), &
         (crinspec_lospfl, crintp_storage(27357))
   EQUIVALENCE(crinspec_lospst, crintp_storage(27372)), &
         (crinspec_lospky, crintp_storage(27387)), &
         (crinspec_losplv, crintp_storage(27402)), &
         (crinspec_lospnu, crintp_storage(27417))
   EQUIVALENCE(crinspec_lonam, crintp_storage(27432)), &
         (crinspec_lonum, crintp_storage(27447)), &
         (crinspec_dum, crintp_storage(27462))
   PUBLIC :: &
         crinv1_file, crinv1_wcount, crinv1_ecount, crinv1_outlev, crinv1_resmfg, crinv1_nivls, &
         crinv1_ivllib, &
         crinv1_nxgrps, crinv1_exgtab, crinv1_ngrps, crinv1_grptab, crinv1_nopns, crinv1_opno, &
         crinv1_opntab, &
         crinv1_nftabs, crinv1_tabinx, crinv1_nmdats, crinv1_mdtinx, crinv2_file, crinv2_ecount, &
         crinv2_outlev, &
         crinv2_resmfg, crinv2_grptab, crinv2_nopns, crinv2_opno, crinv2_opntab, crinv2_optno, &
         crinv2_ntabts, &
         crinv2_ltabts, crinv2_tabdim, crinv2_kyst, crinv2_tabkst, crinv2_tabknd, crinv3_file, &
         crinv3_ecount, &
         crinv3_outlev, crinv3_nxgrps, crinv3_exgtab, crinv3_grptab, crinv3_opno, crinv3_opntab, &
         crinv3_svolno, &
         crinv3_snum, crinv3_sdelt, crinv3_sunits, crinv3_samdcd, crinv3_sgapcd, crinv3_sfrc, &
         crinv3_snts, &
         crinv3_stabl, crinv3_tvolno, crinv3_tnum, crinv3_tdelt, crinv3_tunits, crinv3_tamdcd, &
         crinv3_tgapcd, &
         crinv3_tfrc, crinv3_tnts, crinv3_ttabl, crinv3_fmtinf, crinv3_tdfrec, crinv3_tdds, &
         crinv3_totds, &
         crinv3_reclt, crinv3_tdsize, crinv3_trntab, crinv3_avfg, crinv3_relfg, crinv3_dsfrec, &
         crinv3_dssec, &
         crinv3_baseyr, crinv3_keys, crinv3_units, crinv3_dsdelt, crinv3_nmems, crinv3_imemnm, &
         crinv3_msub, &
         crinv3_mkind, crinv3_stablr, crinv3_ttablr, crinv3_tbuff, crinv4_filet, crinv4_ecount, &
         crinv4_outlev, &
         crinv4_grptab, crinv4_opntab, crinv4_reclt, crinv4_amode, crinv4_ncomps, crinv4_volcod, &
         crinv4_file, &
         crinv4_deltat, crinv4_frec, crinv4_lrec, crinv4_compr, crinv4_totcom, crinv4_fmtcls, &
         crinv4_begyr, &
         crinv4_tendr, crinv4_lgap, crinv4_tgap, crinv4_ltrnfg, crinv4_votsb, crinv4_volfrm, &
         crinv4_votfrm, &
         crinv4_bcwbti, crinv4_bcwnov, crinv4_inpstr, crinv4_endf, crinv4_year, crinv4_mo, &
         crinv4_day, &
         crinv4_lpyrfg, crinv4_nrem, crinv4_tyrend, crinv4_frmtim, crinv4_tzero, crinv4_tlast, &
         crinv4_ucnt, &
         crinv4_zcnt, crinv4_vopadr, crinv4_offset, crinv4_stkind, crinv4_sttran, crinv4_inmode, &
         crinv4_inpdat, &
         crinv4_svolx, crinv4_snumx, crinv4_sgrpnx, crinv4_smemn, crinv4_smemsb, crinv4_tvolx, &
         crinv4_tnumx, &
         crinv4_tgrpnx, crinv4_tmemn, crinv4_tmemsb, crinv4_messu, crinv4_msgfl, crinv4_ratio, &
         crinv4_tssfl, &
         crinv4_badr, crinv4_blen, crinv4_cwf, crinv4_forflg, crinv4_bmtflg, crinv4_extf, &
         crinv4_trcno, &
         crinv4_vobuff, crinv4_endbuf, crinv4_lblsz, crinv4_dsfrec, crinv4_dslrec, crinv4_vofrwd, &
         crinv4_voyear, &
         crinv4_lastyr, crinv4_baseyr, crinv4_keys, crinv4_dscmpr, crinv4_yearor, crinv4_gapcod
   PUBLIC :: &
         crinv4_dsdelt, crinv4_nmems, crinv4_msub, crinv4_gapval, crinv4_a, crinv4_b, crinv4_pvar&
         , crinv4_ws, &
         crinv4_aratio, crinv4_instr, crinv4_ctypi, crinv4_qlfg, crinv4_crdseq, crinv4_bcw, &
         crinv4_aggrfg, &
         crinv4_oldoff, crinv4_crdno, crinv4_tbuff, crinspec_file, crinspec_ecount, &
         crinspec_outlev, &
         crinspec_grptab, crinspec_nopns, crinspec_opno, crinspec_opntab, crinspec_vdim, &
         crinspec_vloc, &
         crinspec_lospfl, crinspec_lospst, crinspec_lospky, crinspec_losplv, crinspec_lospnu, &
         crinspec_lonam, &
         crinspec_lonum
END MODULE hspf_crintp_storage

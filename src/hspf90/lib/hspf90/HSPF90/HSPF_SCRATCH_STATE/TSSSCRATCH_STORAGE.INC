   ! TSS scratch view over the shared scratch storage.
   INTEGER :: tss_amode, tss_ncomps, tss_volcod, tss_file, tss_deltat, tss_frec, tss_lrec, &
         tss_compr
   INTEGER :: tss_totcom, tss_fmtcls, tss_begyr, tss_tendr, tss_lgap, tss_tgap, tss_ltrnfg, &
         tss_votsb
   INTEGER :: tss_volfrm, tss_votfrm, tss_bcwbti, tss_bcwnov, tss_inpstr, tss_endf, &
         tss_year, tss_mo
   INTEGER :: tss_day, tss_lpyrfg, tss_nrem, tss_tyrend, tss_frmtim, tss_tzero, tss_tlast, &
         tss_ucnt
   INTEGER :: tss_zcnt, tss_vopadr(20), tss_offset(20), tss_stkind(20), tss_sttran(20), &
         tss_inmode(20)
   INTEGER :: tss_inpdat(6), tss_svol(2), tss_snum, tss_sgrpn(2), tss_smemn(2), tss_smemsb(&
         2)
   INTEGER :: tss_tvol(2), tss_tnum, tss_tgrpn(2), tss_tmemn(2), tss_tmemsb(2), tss_dummf, &
         tss_dumfil
   INTEGER :: tss_seqfl, tss_txold, tss_txnew, tss_txvar, tss_ratio, tss_suitfg, tss_testfg&
         , tss_uflag
   INTEGER :: tss_zflag, tss_dumext(13), tss_msgfl, tss_messu, tss_knt, tss_dumerr(36), &
         tss_tssfl
   INTEGER :: tss_badr, tss_blen, tss_cwf, tss_forflg, tss_bmtflg, tss_extf, tss_reclt, &
         tss_trcno
   INTEGER :: tss_vobuff, tss_endbuf
   REAL :: tss_gapval, tss_a(20), tss_b(20), tss_pvar(20), tss_aratio, tss_xold(20), &
         tss_xnew(20)
   REAL :: tss_xvar(20), tss_xzero(20), tss_xlast(20), tss_rratio, tss_undef, tss_tbuff(545)
   INTEGER :: tss_bcw, tss_crdno, tss_crdseq(3), tss_instr(220), tss_oldoff, &
         tss_asvec(2), tss_qlfg, tss_aggrfg, tss_ctypi(2)
   REAL :: tss_crdval(545)

   PUBLIC :: &
         tss_amode, tss_ncomps, tss_volcod, tss_file, tss_deltat, tss_frec, tss_lrec, tss_compr, tss_totcom, &
         tss_fmtcls, tss_begyr, tss_tendr, tss_lgap, tss_tgap, tss_ltrnfg, tss_votsb, tss_volfrm, tss_votfrm, &
         tss_bcwbti, tss_bcwnov, tss_inpstr, tss_endf, tss_year, tss_mo, tss_day, tss_lpyrfg, tss_nrem, tss_tyrend, &
         tss_frmtim, tss_tzero, tss_tlast, tss_ucnt, tss_zcnt, tss_vopadr, tss_offset, tss_stkind, tss_sttran, &
         tss_inmode, tss_inpdat, tss_svol, tss_snum, tss_sgrpn, tss_smemn, tss_smemsb, tss_tvol, tss_tnum, &
         tss_tgrpn, tss_tmemn, tss_tmemsb, tss_dummf, tss_dumfil, tss_seqfl, tss_txold, tss_txnew, tss_txvar, &
         tss_ratio, tss_suitfg, tss_testfg, tss_uflag, tss_zflag, tss_dumext, tss_msgfl, tss_messu, tss_knt, &
         tss_dumerr, tss_tssfl, tss_badr, tss_blen, tss_cwf, tss_forflg, tss_bmtflg, tss_extf, tss_reclt, &
         tss_trcno, tss_vobuff, tss_endbuf, tss_gapval, tss_a, tss_b, tss_pvar, tss_aratio, tss_xold, tss_xnew, &
         tss_xvar, tss_xzero, tss_xlast, tss_rratio, tss_undef, tss_tbuff, tss_bcw, tss_crdno, tss_crdseq, &
         tss_instr, tss_oldoff, tss_asvec, tss_qlfg, tss_aggrfg, tss_ctypi, tss_crdval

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

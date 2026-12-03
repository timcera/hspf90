MODULE hspf_tss_scratch_state
   USE hspf_scratch_state, ONLY: &
         amode => tss_amode, &
         ncomps => tss_ncomps, &
         volcod => tss_volcod, &
         file => tss_file, &
         deltat => tss_deltat, &
         frec => tss_frec, &
         lrec => tss_lrec, &
         compr => tss_compr, &
         totcom => tss_totcom, &
         fmtcls => tss_fmtcls, &
         begyr => tss_begyr, &
         tendr => tss_tendr, &
         lgap => tss_lgap, &
         tgap => tss_tgap, &
         gapval => tss_gapval, &
         ltrnfg => tss_ltrnfg, &
         votsb => tss_votsb, &
         volfrm => tss_volfrm, &
         votfrm => tss_votfrm, &
         bcwbti => tss_bcwbti, &
         bcwnov => tss_bcwnov, &
         inpstr => tss_inpstr, &
         endf => tss_endf, &
         year => tss_year, &
         mo => tss_mo, &
         day => tss_day, &
         lpyrfg => tss_lpyrfg, &
         nrem => tss_nrem, &
         tyrend => tss_tyrend, &
         frmtim => tss_frmtim, &
         tzero => tss_tzero, &
         tlast => tss_tlast, &
         ucnt => tss_ucnt, &
         zcnt => tss_zcnt, &
         vopadr => tss_vopadr, &
         offset => tss_offset, &
         stkind => tss_stkind, &
         sttran => tss_sttran, &
         inmode => tss_inmode, &
         a => tss_a, &
         b => tss_b, &
         pvar => tss_pvar, &
         inpdat => tss_inpdat, &
         svol => tss_svol, &
         snum => tss_snum, &
         sgrpn => tss_sgrpn, &
         smemn => tss_smemn, &
         smemsb => tss_smemsb, &
         aratio => tss_aratio, &
         tvol => tss_tvol, &
         tnum => tss_tnum, &
         tgrpn => tss_tgrpn, &
         tmemn => tss_tmemn, &
         tmemsb => tss_tmemsb, &
         dummf => tss_dummf, &
         dumfil => tss_dumfil, &
         seqfl => tss_seqfl, &
         xold => tss_xold, &
         xnew => tss_xnew, &
         xvar => tss_xvar, &
         xzero => tss_xzero, &
         xlast => tss_xlast, &
         txold => tss_txold, &
         txnew => tss_txnew, &
         txvar => tss_txvar, &
         rratio => tss_rratio, &
         ratio => tss_ratio, &
         suitfg => tss_suitfg, &
         testfg => tss_testfg, &
         uflag => tss_uflag, &
         zflag => tss_zflag, &
         undef => tss_undef, &
         dumext => tss_dumext, &
         msgfl => tss_msgfl, &
         messu => tss_messu, &
         knt => tss_knt, &
         dumerr => tss_dumerr, &
         tbuff => tss_tbuff, &
         tssfl => tss_tssfl, &
         badr => tss_badr, &
         blen => tss_blen, &
         cwf => tss_cwf, &
         forflg => tss_forflg, &
         bmtflg => tss_bmtflg, &
         extf => tss_extf, &
         reclt => tss_reclt, &
         trcno => tss_trcno, &
         vobuff => tss_vobuff, &
         endbuf => tss_endbuf, &
         bcw => tss_bcw, &
         crdno => tss_crdno, &
         crdseq => tss_crdseq, &
         instr => tss_instr, &
         oldoff => tss_oldoff, &
         asvec => tss_asvec, &
         qlfg => tss_qlfg, &
         aggrfg => tss_aggrfg, &
         ctypi => tss_ctypi, &
         crdval => tss_crdval, &
         ipad, &
         pad, &
         dppad, &
         scrsiz, &
         scrsz2
   IMPLICIT NONE
   PRIVATE
   PUBLIC :: &
         amode, ncomps, volcod, file, deltat, frec, lrec, compr, totcom, fmtcls, begyr, tendr, &
         lgap, tgap, gapval, ltrnfg, votsb, volfrm, votfrm, bcwbti, bcwnov, inpstr, endf, year, &
         mo, day, lpyrfg, nrem, tyrend, frmtim, tzero, tlast, ucnt, zcnt, vopadr, offset, &
         stkind, sttran, inmode, a, b, pvar, inpdat, svol, snum, sgrpn, smemn, smemsb, aratio, &
         tvol, tnum, tgrpn, tmemn, tmemsb, xold, xnew, xvar, xzero, xlast, txold, txnew, txvar, &
         rratio, ratio, suitfg, testfg, uflag, zflag, undef, msgfl, messu, knt, tbuff, tssfl, &
         badr, blen, cwf, forflg, bmtflg, extf, reclt, trcno, vobuff, endbuf, bcw, crdno, &
         crdseq, instr, oldoff, qlfg, aggrfg, ctypi, crdval, ipad, pad, scrsiz
END MODULE hspf_tss_scratch_state

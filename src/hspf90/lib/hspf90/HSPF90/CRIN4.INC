!     run interpreter common
!       fourth version

!     + + + PARAMETERS + + +
INCLUDE 'PMXOPN.INC'
INCLUDE 'PMXTTB.INC'
INCLUDE 'PMXROW.INC'

!     + + + HISTORY + + +
!     12/6/2004 - jlk&pbd - reformatted to better show TSGET/TSPUT
!                           for MFACT changes during execution,
!                           added variables for enhanced TSGET/TSPUT
!                           instructions

COMMON/crintp/filet, dumt1, dumt2, dumt3, wcount, ecount, outlev, &
   resmfg, nivls, ivllib, nxgrps, exgtab, ngrps, grptab, &
   nopns, opno, opntab, svol, svolno, snum, sdelt, sunits, &
   sgrpn, samdcd, sgapcd, sfrc, snts, stabl, tvol, tvolno, &
   tnum, tdelt, tunits, tgrpn, tamdcd, tgapcd, tfrc, tnts, &
   ttabl, dumk, fmtinf, tdfrec, tdds, totds, reclt, tdsize, duml, trntab, avfg, relfg, &
   amode, ncomps, volcod, FILE, deltat, frec, lrec, compr, totcom, fmtcls, begyr, tendr, &
   lgap, tgap, gapval, ltrnfg, votsb, volfrm, votfrm, &
   bcwbti, bcwnov, inpstr, endf, year, mo, day, lpyrfg, nrem, &
   tyrend, frmtim, tzero, tlast, ucnt, zcnt, vopadr, offset, &
   stkind, sttran, inmode, a, b, pvar, inpdat, &
   svolx, snumx, sgrpnx, smemn, smemsb, aratio, &
   tvolx, tnumx, tgrpnx, tmemn, tmemsb, dummf, messu, ucifl, &
   tsgetf, tsputf, workfl, msgfl, ratio, rratio, xvar, ws, &
   tssfl, badr, blen, cwf, forflg, bmtflg, extf, trcno, vobuff, endbuf, &
   dsdsno, lblsz, dsfrec, dslrec, vofrwd, &
   voyear, lastyr, dssec, baseyr, vokey, keys, NAME, units, &
   dscmpr, yearor, obstim, sta, locatn, gapcod, dsdelt, &
   nmems, imemnm, msub, mkind, FMT, dumlab, dum
INTEGER :: filet(15), dumt1, dumt2, dumt3, wcount(10), ecount, &
           outlev, resmfg, nivls, ivllib(20), nxgrps, &
           exgtab(5, 10), ngrps, grptab(5, 10), nopns, opno, &
           opntab(20, maxopn), svol(2), svolno, snum, sdelt, &
           sunits, sgrpn(2), samdcd, sgapcd, sfrc, snts, &
           stabl(10, maxttb), tvol(2), tvolno, tnum, tdelt, tunits, &
           tgrpn(2), tamdcd, tgapcd, tfrc, tnts, ttabl(10, maxttb), &
           dumk(23), fmtinf(2, 6), tdfrec, tdds, totds, reclt, &
           tdsize, duml(8), trntab(9, 3, 3), avfg(mxrow), relfg(mxrow), &
           amode, ncomps, volcod, FILE, deltat, frec, &
           lrec, compr, totcom, fmtcls, begyr, tendr, lgap, tgap, &
           ltrnfg, votsb, volfrm, votfrm, bcwbti, bcwnov, inpstr, &
           endf, year, mo, day, lpyrfg, nrem, tyrend, frmtim, tzero, &
           tlast, ucnt, zcnt, vopadr(20), offset(20), stkind(20), &
           sttran(20), inmode(20), inpdat(6), &
           svolx(2), snumx, sgrpnx(2), smemn(2), smemsb(2), &
           tvolx(2), tnumx, tgrpnx(2), tmemn(2), tmemsb(2), dummf, messu, ucifl, &
           tsgetf, tsputf, workfl, msgfl, ratio, tssfl, badr, blen, &
           cwf, forflg, bmtflg, extf, trcno, vobuff, endbuf, dsdsno, &
           lblsz, dsfrec, dslrec, vofrwd, voyear, lastyr, dssec
INTEGER :: baseyr, vokey, keys(100), NAME(2), units, dscmpr, &
           yearor, obstim, sta(2), locatn(10), gapcod, dsdelt, &
           nmems, imemnm(2, 20), msub(20), mkind(20), FMT(20), dumlab(294)
REAL :: gapval, a(20), b(20), pvar(20), rratio, xvar(20), ws(22), aratio
INTEGER :: dum(886)

EQUIVALENCE(stablr, stabl), (ttablr, ttabl), (instr, amode), &
   (ctypi, frec), (qlfg, compr), (crdseq, votsb), &
   (bcw, bcwbti), (aggrfg, lpyrfg), (oldoff, tzero), &
   (crdno, ucnt), (dslabl, dsdsno), (tbuff, dsdsno)
INTEGER :: instr(200), ctypi(2), qlfg, crdseq(3), bcw, aggrfg, oldoff, crdno
REAL :: stablr(10, maxttb), ttablr(10, maxttb), dslabl(256), tbuff(545)

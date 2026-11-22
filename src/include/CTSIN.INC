!    INSTRUCTION SECTION OF TSS OSV:
!     SPECIAL COMMON SCRTCH

!     + + + HISTORY + + +
!     12/6/2004 - jlk&pbd - added new variables for changing
!        MFACT during execution

COMMON/scrtch/amode, ncomps, volcod, file, deltat, frec, lrec, &
    compr, totcom, fmtcls, begyr, tendr, lgap, tgap, gapval, ltrnfg, &
    votsb, volfrm, votfrm, bcwbti, bcwnov, inpstr, endf, year, mo, day, &
    lpyrfg, nrem, tyrend, frmtim, tzero, tlast, ucnt, zcnt, vopadr, &
    offset, stkind, sttran, inmode, a, b, pvar, inpdat, &
    svol, snum, sgrpn, smemn, smemsb, aratio, tvol, tnum, tgrpn, tmemn, tmemsb, dummf

INTEGER :: amode, ncomps, volcod, file, deltat, frec, lrec, &
    compr, totcom, fmtcls, begyr, tendr, lgap, tgap, ltrnfg, &
    votsb, volfrm, votfrm, bcwbti, bcwnov, inpstr, endf, year, mo, day, &
    lpyrfg, nrem, tyrend, frmtim, tzero, tlast, ucnt, zcnt, vopadr(20), &
    offset(20), stkind(20), sttran(20), inmode(20), inpdat(6), &
    svol(2), snum, sgrpn(2), smemn(2), smemsb(2), &
    tvol(2), tnum, tgrpn(2), tmemn(2), tmemsb(2), dummf
REAL :: gapval, a(20), b(20), pvar(20), aratio

INTEGER :: bcw, crdno, crdseq(3), instr(220), oldoff, asvec(2), qlfg, aggrfg, ctypi(2)

EQUIVALENCE(bcwbti, bcw), (amode, instr(1)), (ctypi(1), frec), &
    (votsb, crdseq(1)), (tzero, oldoff), (ucnt, crdno), &
    (amode, asvec(1)), (compr, qlfg), (lpyrfg, aggrfg)

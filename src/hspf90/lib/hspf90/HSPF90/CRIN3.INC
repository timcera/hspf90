!     run interpreter common
!       third version

!     + + + PARAMETERS + + +
INCLUDE 'PMXOPN.INC'
INCLUDE 'PMXTTB.INC'
INCLUDE 'PMXROW.INC'

!     + + + HISTORY + + +
!     12/6/2004 - jlk&pbd - reformatted to better show TSGET/TSPUTinfo
!                           for MFACT changes during execution,
!                           increased size of DUMTSR to reflect longer
!                           TSGET/TSPUT instruction

COMMON/crintp/FILE, dumt1, dumt2, dumt3, wcount, ecount, outlev, &
   resmfg, nivls, ivllib, nxgrps, exgtab, ngrps, grptab, &
   nopns, opno, opntab, dums, svolno, snum, sdelt, sunits, &
   dumg1, samdcd, sgapcd, sfrc, snts, stabl, dumt, tvolno, &
   tnum, tdelt, tunits, dumg2, tamdcd, tgapcd, tfrc, tnts, &
   ttabl, dumk, fmtinf, tdfrec, tdds, totds, reclt, tdsize, duml, trntab, avfg, relfg, &
   dumtsr, dsdsno, lblsz, dsfrec, &
   dslrec, vofrwd, voyear, lastyr, dssec, baseyr, vokey, &
   keys, NAME, units, dscmpr, yearor, obstim, sta, locatn, &
   gapcod, dsdelt, nmems, imemnm, msub, mkind, FMT, dumlab, dum
INTEGER :: FILE(15), dumt1, dumt2, dumt3, wcount(10), ecount, &
           outlev, resmfg, nivls, ivllib(20), nxgrps, &
           exgtab(5, 10), ngrps, grptab(5, 10), nopns, opno, &
           opntab(20, maxopn), dums(2), svolno, snum, sdelt, &
           sunits, dumg1(2), samdcd, sgapcd, sfrc, snts, &
           stabl(10, maxttb), dumt(2), tvolno, tnum, tdelt, tunits, &
           dumg2(2), tamdcd, tgapcd, tfrc, tnts, ttabl(10, maxttb), &
           dumk(23), fmtinf(2, 6), tdfrec, tdds, totds, reclt, &
           tdsize, duml(8), trntab(9, 3, 3), avfg(mxrow), relfg(mxrow), &
           dumtsr(280), dsdsno, lblsz, dsfrec, &
           dslrec, vofrwd, voyear, lastyr, dssec, baseyr, vokey, &
           keys(100), NAME(2), units, dscmpr, yearor, obstim, &
           sta(2), locatn(10), gapcod, dsdelt, nmems, &
           imemnm(2, 20), msub(20), mkind(20), FMT(20), dumlab(294)
INTEGER :: dum(886)

EQUIVALENCE(stablr, stabl), (ttablr, ttabl), (dslabl, dsdsno), (tbuff, dsdsno)
REAL :: stablr(10, maxttb), ttablr(10, maxttb), dslabl(256), tbuff(545)

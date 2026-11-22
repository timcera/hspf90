!     run interpreter common
!       second version

!     + + + PARAMETERS + + +
INCLUDE 'PMXOPN.INC'
INCLUDE 'PMXFTB.INC'
INCLUDE 'PMXMDT.INC'
INCLUDE 'PMXTAB.INC'

COMMON/crintp/FILE, dumt1, dumt2, dumt3, wcount, ecount, outlev, &
   resmfg, nivls, ivllib, nxgrps, exgtab, ngrps, grptab, &
   nopns, opno, opntab, nftabs, tabinx, nmdats, mdtinx, &
   dumt4, optno, ntabts, ltabts, dumt5, tabdim, kyst, tabkst, tabknd, dum
INTEGER :: FILE(15), dumt1, dumt2, dumt3, wcount(10), ecount, &
           outlev, resmfg, nivls, ivllib(20), nxgrps, &
           exgtab(5, 10), ngrps, grptab(5, 10), nopns, opno, &
           opntab(20, maxopn), nftabs, tabinx(maxftb, 3), nmdats, &
           mdtinx(maxmdt, 3), dumt4(2), optno, ntabts, ltabts, &
           dumt5(3, maxttp), tabdim(maxttp), kyst(maxtbl), tabkst(maxtbl), tabknd(maxtbl)
INTEGER :: dum(8387)

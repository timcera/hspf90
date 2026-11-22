!     run interpreter common
!       first version

!     + + + PARAMETERS + + +
INCLUDE 'PMXOPN.INC'
INCLUDE 'PMXFTB.INC'
INCLUDE 'PMXMDT.INC'

COMMON/crintp/FILE, dumt1, dumt2, dumt3, wcount, ecount, outlev, &
   resmfg, nivls, ivllib, nxgrps, exgtab, ngrps, grptab, &
   nopns, opno, opntab, nftabs, tabinx, nmdats, mdtinx, dum
INTEGER :: FILE(15), dumt1, dumt2, dumt3, wcount(10), ecount, &
           outlev, resmfg, nivls, ivllib(20), nxgrps, &
           exgtab(5, 10), ngrps, grptab(5, 10), nopns, opno, &
           opntab(20, maxopn), nftabs, tabinx(maxftb, 3), nmdats, mdtinx(maxmdt, 3)
INTEGER :: dum(10192)

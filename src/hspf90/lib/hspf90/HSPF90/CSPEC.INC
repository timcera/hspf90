!     run interpreter common
!     special action version

!     + + + PARAMETERS + + +
INCLUDE 'PMXOPN.INC'
INCLUDE 'PMXVNM.INC'

COMMON/crintp/FILE, dumt1, dumt2, dumt3, wcount, ecount, outlev, &
   resmfg, nivls, ivllib, nxgrps, exgtab, ngrps, grptab, &
   nopns, opno, opntab, vdim, vloc, lospfl, lospst, lospky, &
   losplv, lospnu, lonam, lonum, dum
INTEGER :: FILE(15), dumt1, dumt2, dumt3, wcount(10), ecount, &
           outlev, resmfg, nivls, ivllib(20), nxgrps, &
           exgtab(5, 10), ngrps, grptab(5, 10), nopns, opno, &
           opntab(20, maxopn), vdim(3, maxvnm), vloc(maxvnm), &
           lospfl(15), lospst(15), lospky(15), losplv(15), lospnu(15), lonam(15), lonum(15)
INTEGER :: dum(4939)
!     end byte:  88000 word:22000

COMMON/vnames/vnamlb, optylb
CHARACTER(LEN=6) :: vnamlb(maxvnm), optylb(15)

!     + + + EQUIVALENCES + + +
EQUIVALENCE(vnamlb, vnaml1), (optylb, optyl1)
CHARACTER(LEN=1) :: vnaml1(maxvnm*6), optyl1(90)

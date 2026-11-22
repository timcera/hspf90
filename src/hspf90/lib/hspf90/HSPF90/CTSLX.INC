!    DUMMY TILL TBUFF
!     SPECIAL COMMON SCRTCH
COMMON/scrtch/dum0
INTEGER :: dum0(375)

!    SECTION CTSLAB:
COMMON/scrtch/dsdsno, lblsz, dsfrec, dslrec, vofrwd, voyear, lastyr, &
   dssec, baseyr, vokey, keys, NAME, units, dscmpr, yearor, &
   obstim, sta, locatn, gapcod, dsdelt, nmems, memnam, &
   msub, mkind, FMT, duml, dum1
INTEGER :: dsdsno, lblsz, dsfrec, dslrec, vofrwd, voyear, lastyr, &
           dssec, baseyr, vokey, keys(100), NAME(2), units, dscmpr, yearor, &
           obstim, sta(2), locatn(10), gapcod, dsdelt, nmems, memnam(2, 20), &
           msub(20), mkind(20), FMT(20), duml(25), dum1(289)

REAL :: dslabl(256), tbuff(545)
INTEGER :: asvec(2)
EQUIVALENCE(dsdsno, dslabl(1)), (dsdsno, tbuff(1)), (dum0(1), asvec(1))

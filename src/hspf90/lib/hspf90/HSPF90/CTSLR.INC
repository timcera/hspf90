!    SECTION CTSLAB:
COMMON/scrtch/dsdsno, lblsz, dsfrec, dslrec, vofrwd, voyear, lastyr, &
   dssec, baseyr, vokey, keys, NAME, units, dscmpr, yearor, &
   obstim, sta, locatn, gapcod, dsdelt, nmems, memnam, &
   msub, mkind, FMT, dumlab
INTEGER :: dsdsno, lblsz, dsfrec, dslrec, vofrwd, voyear, lastyr, &
           dssec, baseyr, vokey, keys(100), NAME(2), units, dscmpr, yearor, &
           obstim, sta(2), locatn(10), gapcod, dsdelt, nmems, memnam(2, 20), &
           msub(20), mkind(20), FMT(20), dumlab(289)

REAL :: dslabl(256), tbuff(545)
EQUIVALENCE(dsdsno, dslabl(1)), (dsdsno, tbuff(1))

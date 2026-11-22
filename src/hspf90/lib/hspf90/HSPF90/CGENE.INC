!     from CGENE.INC

!     GENER module common
COMMON/scrtch/messu, msgfl, genrno, delt, nday, yr, mon, day, hr, MIN, &
   ndays, spafp, spaknd, spivl, spopno, spout, spnund, &
   uunits, opcode, nterms, k, sum, ivl, ivl1, nts, dsfp1, dsfp2, dsfp3, dumgen
INTEGER :: messu, msgfl, genrno, nday(12), yr, mon, day, hr, MIN, &
           ndays, spafp, spaknd, spivl, spopno, spout, spnund, &
           uunits, opcode, nterms, ivl, ivl1, nts, dsfp1(20), dsfp2(20), dsfp3(20)
REAL :: delt, k(7), sum(20)
INTEGER :: dumgen(17879)

EQUIVALENCE(asvec, messu), (datim, yr)
INTEGER :: asvec(1), datim(5)

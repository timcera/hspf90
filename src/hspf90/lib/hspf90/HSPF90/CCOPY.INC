!     from CCOPY.INC

!     COPY module common
COMMON/scrtch/copyno, npt, nmn, messu, delt, nday, yr, mon, day, hr, MIN, &
   ndays, spafp, spaknd, spivl, spopno, spout, uunits, &
   iptfp, imnfp, optfp, omnfp, ptval, mnval, spnund, dumcop
INTEGER :: copyno, npt, nmn, messu, nday(12), yr, mon, day, hr, MIN, &
           ndays, spafp, spaknd, spivl, spopno, spout, uunits, &
           iptfp(20), imnfp(20), optfp(20), omnfp(20), spnund
REAL :: delt, ptval(20), mnval(20)
INTEGER :: dumcop(17850)

EQUIVALENCE(asvec, copyno), (numbr, npt), (datim, yr)
INTEGER :: asvec(1), numbr(2), datim(5)

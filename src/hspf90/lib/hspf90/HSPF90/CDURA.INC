!     from CDURA.INC

!     DURANL module common
COMMON/scrtch/title, ndur, nlev, prfg, punit, lcnum, lcout, m, messu, &
   duma, uunits, msgfl, pivl, pyrend, durat, level, durano, &
   delt, nday, datims, datime, yr, mon, day, hr, MIN, sesons, &
   sesone, ivl, ivl1, ndays, pivlno, sesfg, dsfp, num, sum, &
   sumsq, mean, MAX, minim, laspos, lasneg, curpos, curneg, &
   lgtpos, lgtneg, lgtnw, frqpos, frqneg, frqnw, spos, sneg, &
   snw, sqpos, sqneg, sqnw, mpos, mneg, mnw, ptpos, ptneg, &
   ptnw, pt1pos, pt1neg, pt1nw, lctsct, lctsto, lctiml, lclev, lcconc, dumdur
INTEGER :: title(10), ndur, nlev, prfg, punit, lcnum, lcout, m, &
           messu, duma(10), uunits, msgfl, pivl, pyrend, durat(10), &
           durano, nday(12), datims(5), datime(5), yr, mon, day, hr, &
           MIN, sesons(5), sesone(5), ivl, ivl1, ndays, pivlno, &
           sesfg, dsfp, num, laspos, lasneg, curpos, curneg, &
           lgtpos(22), lgtneg(22), lgtnw, lctsct(10, 5), lctsto(5), lctiml(10, 5), lclev(10, 5)
REAL :: level(22), delt, sum, sumsq, mean, MAX, minim, &
        frqpos(10, 22), frqneg(10, 22), frqnw(10), spos(10, 22), &
        sneg(10, 22), snw(10), sqpos(10, 22), sqneg(10, 22), &
        sqnw(10), mpos(10, 22), mneg(10, 22), mnw(10), &
        ptpos(10, 22), ptneg(10, 22), ptnw(10), pt1pos(10, 22), &
        pt1neg(10, 22), pt1nw(10), lcconc(10, 5)
INTEGER :: dumdur(14931)

EQUIVALENCE(asvec, title(1)), (gendat, title(1)), (datim, yr), &
   (season, sesons(1)), (lgtnw1, lgtnw)
INTEGER :: asvec(1), gendat(16), datim(5), season(10), lgtnw1(1)

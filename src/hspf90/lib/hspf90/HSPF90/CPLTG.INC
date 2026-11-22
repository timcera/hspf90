!     PLTGEN module common

COMMON/scrtch/plotfl, npt, nmn, lablfg, pyrend, ncurv, typefg, messu, &
   msgfl, pltno, spafp, spaknd, spivl, spopno, spout, &
   spnund, duma, uunits, title, ylabl, ymin, ymax, ivlin, &
   thresh, cuvdat, delt, nday, pivl, val, yr, mon, day, hr, &
   MIN, ivl, ivl1, ndays, pivlno, stfg, pltflg, ptfp, mnfp, pivltm, currec, dumplt

INTEGER :: plotfl, npt, nmn, lablfg, pyrend, ncurv, typefg, messu, &
           msgfl, pltno, spafp, spaknd, spivl, spopno, spout, &
           spnund, duma(12), uunits, title(10), ylabl(5), &
           cuvdat(9, 99), nday(12), pivl, yr, mon, day, hr, MIN, ivl, &
           ivl1, ndays, pivlno, stfg, pltflg, ptfp(20), mnfp(99), pivltm, currec

REAL :: ymin, ymax, ivlin, thresh, delt, val(99)

INTEGER :: dumplt(16816)

INTEGER :: asvec(1), pltinf(7), code(1), glabl(15), datim(5)

EQUIVALENCE(asvec, plotfl), (pltinf, plotfl), (code, title(1)), &
   (glabl, title(1)), (scale, ymin), (datim, yr)

REAL :: scale(4)

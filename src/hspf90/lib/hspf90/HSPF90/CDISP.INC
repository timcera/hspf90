!     from CDISP.INC

!     DISPLY module common
COMMON/scrtch/title, tran, pivl, digit1, file1, pyrfg, digit2, file2, &
   pyrend, duma, uunits, pshfg, pdelt, nivl, dispno, nday, &
   trncod, msgfl, messu, fmt1, fmt2, fmt3, fmt4, fmt5, &
   months, ivlday, hrspan, daspan, mnspan, blankr, stval, &
   delt, a, b, thrsh1, thrsh2, DATA, dyval, yr, mon, day, hr, &
   MIN, ivl, ivl1, ndays, pivlno, nxtmon, hrfg, dayfg, edayfg, emonfg, epyrfg, ifp, dumdis
INTEGER :: title(7), tran(1), pivl, digit1, file1, pyrfg, digit2, &
           file2, pyrend, duma(13), uunits, pshfg, pdelt, nivl, &
           dispno, nday(12), trncod, msgfl, messu, fmt1(16), &
           fmt2(30), fmt3(30), fmt4(30), fmt5(30), months(2, 12), &
           ivlday, hrspan(2), daspan(2), mnspan(2), yr, mon, day, &
           hr, MIN, ivl, ivl1, ndays, pivlno, nxtmon, hrfg, dayfg, edayfg, emonfg, epyrfg, ifp
REAL :: blankr, stval, delt, a, b, thrsh1, thrsh2, DATA(60, 31), dyval(31, 12)
INTEGER :: dumdis(15530)

EQUIVALENCE(asvec, title(1)), (info1, title(1)), (info2, a), (datim, yr)
INTEGER :: asvec(1), info1(15), datim(5)
REAL :: info2(4)

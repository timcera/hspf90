!     SECTION CTSDIR:
COMMON/scrtch/dsno, secure, frec, lrec, fpnt, bpnt
INTEGER :: dsno, secure, frec, lrec, fpnt, bpnt

REAL :: tdrec(6)
INTEGER :: tdreci(6)
EQUIVALENCE(dsno, tdrec(1)), (dsno, tdreci(1))

!

!     common to store time-series data buffer information

INTEGER :: mxid, buflen
PARAMETER(mxid=300, buflen=768)

COMMON/ctsbuf/cfilun, cdsn, ctu, cts, ctrans, cqual, &
   bfilun, bdsn, btu, bts, btrans, bqual, bsdate, &
   bnval, bsrec, bnrec, bdatid, tsbuf, numid, frerec
INTEGER :: cfilun, cdsn, ctu, cts, ctrans, cqual, bfilun(mxid), &
           bdsn(mxid), btu(mxid), bts(mxid), btrans(mxid), &
           bqual(mxid), bsdate(6, mxid), bnval(mxid), &
           bsrec(mxid), bnrec(mxid), bdatid(mxid), numid, frerec
REAL :: tsbuf(buflen, mxid)

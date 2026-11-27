MODULE hspf_timeseries_buffer_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INTEGER, PARAMETER, PUBLIC :: mxid = 300, buflen = 768
   INTEGER, PUBLIC :: cfilun, cdsn, ctu, cts, ctrans, cqual, bfilun(mxid), &
         & bdsn(mxid), btu(mxid), bts(mxid), btrans(mxid), bqual(mxid), &
         & bsdate(6, mxid), bnval(mxid), bsrec(mxid), bnrec(mxid), &
         & bdatid(mxid), numid, frerec
   REAL, PUBLIC :: tsbuf(buflen, mxid)
END MODULE hspf_timeseries_buffer_state

!
!     include file CSTAID.INC - common block to info for station summaries

INTEGER :: mxsta, mxconx, mxsenx, mxdsnx
PARAMETER(mxsta=500, mxconx=25, mxsenx=20, mxdsnx=500)

COMMON/cstaid/stanam, xconnm, xsennm, locid

CHARACTER(LEN=40) :: stanam(mxsta)
CHARACTER(LEN=8) :: locid(mxsta)
CHARACTER(LEN=16) :: xconnm(mxconx)
CHARACTER(LEN=10) :: xsennm(mxsenx)

COMMON/staid/xnsen, xncon, xndsn, xtscon, xconid, xtssen, xtsloc, xtsdsn

INTEGER :: xnsen, xncon, xndsn, xtscon(mxdsnx), xconid(mxconx), &
           xtssen(mxdsnx), xtsloc(mxdsnx), xtsdsn(mxdsnx)

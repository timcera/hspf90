!     common block for time series list parameters

INTEGER, PARAMETER :: maxd = 30, lsum = 5 * maxd
!     MAXD = maximum number of datasets for each listing
!     LSUM = 5 times MAXD for 5 sums for each dataset

COMMON/ctslst/sdate, edate, tunits, tstep, torf, funit, &
    width, lines, sgfd, dpla, grpmax, trans, qflg, snum, endmo, lors, totave, thrsh

INTEGER :: sdate(6), edate(6), tunits, tstep, torf, funit, &
    width, lines, sgfd, dpla, grpmax, trans(maxd), qflg, snum, endmo, lors, totave(5)
REAL :: thrsh(4)

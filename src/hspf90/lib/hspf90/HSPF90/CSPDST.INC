!     include file CSPDST.INC - common block to store special action
!     distributions
COMMON/cspdst/spdcnt, spdtst, spdtcd, spddfg, spdfrc

INTEGER :: spdcnt(mxspds), spdtst(mxspds), spdtcd(mxspds), spddfg(mxspds)
REAL :: spdfrc(10, mxspds)

!     SPDCNT - number of distribution intervals
!     SPDTST - time step between distribution intervals
!     SPDTCD - time code between distribution intervals: 2-minute; 3-hour;
!              4-day; 5-month; 6-year
!     SPDFFG - deferral flag: 1-skip; 2-shift; 3-accum
!     SPDFRF - fraction of total to apply this interval

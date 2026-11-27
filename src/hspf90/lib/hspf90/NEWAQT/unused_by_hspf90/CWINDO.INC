!
!     include file CDATE.INC
!     common block for storage of window set data structure

INCLUDE 'PMXWIN.INC'

COMMON/cwin/wipeit, mapwin, pltwin, wtype, nwin, windim

INTEGER :: wipeit(mxwin), mapwin, pltwin, wtype(mxwin), nwin
REAL :: windim(4, mxwin)

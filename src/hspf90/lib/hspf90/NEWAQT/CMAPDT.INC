!
!     data structure for attributes from WDM file
COMMON/mapdat/stdsn, stsyr, steyr, stlat, stlng, stista, sthuc, &
   stinam, statid, statvl, strati, stcnt, stalbx, stalby

INTEGER :: stdsn, stsyr, steyr, stista, sthuc, stinam(12), statid(2), &
   stcnt, stalbx, stalby
REAL :: stlat, stlng, statvl(2), strati

!     + + + PARAMETERS + + +
INTEGER :: stasze
PARAMETER(stasze=27)

!     + + + EQUIVALENCES + + +
EQUIVALENCE(stdsn, starec), (stdsn, starcr)
INTEGER :: starec(stasze)
REAL :: starcr(stasze)

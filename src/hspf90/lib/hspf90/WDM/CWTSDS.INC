!     This common block contains info about the current time series

COMMON/cwtsds/currec, curbks, curpos, curnov, curtst, curtun, curcmp, &
   curqua, curcnt, curdat, curval, preval
INTEGER :: currec, curbks, curpos, curtst, curtun, curcmp, &
           curqua, curdat(6)
INTEGER(INT32) :: curnov, curcnt
REAL :: curval, preval

SAVE/cwtsds/

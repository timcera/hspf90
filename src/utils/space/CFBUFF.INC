!

! Code converted using TO_F90 by Alan Miller
! Date: 2025-08-10  Time: 01:49:27

!     This common block contains buffers for in memory storage of
!     records from multiple watershed files.

!     + + + PARAMETERS + + +
INTEGER :: conrec, mxwdm
PARAMETER(conrec=10, mxwdm=5)

COMMON/cfbuff/wibuff, recno, wdmfun, nxtpos, prepos, frepos, wdmcnt, wdmopn, maxrec
INTEGER :: recno(conrec), wdmfun(conrec), nxtpos(conrec), &
           prepos(conrec), frepos, wdmcnt, wdmopn(mxwdm), maxrec(mxwdm)
INTEGER(KIND=INT32) :: wibuff(512, conrec)

SAVE/cfbuff/

EQUIVALENCE(wibuff, wrbuff)
REAL :: wrbuff(512, conrec)

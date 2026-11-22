!     This common block contains buffers for in memory storage of
!     records from multiple watershed files.

!     + + + PARAMETERS + + +
INTEGER, PARAMETER :: conrec = 10, mxwdm = 5

COMMON/cfbuff/wibuff, recno, wdmfun, nxtpos, prepos, frepos, wdmcnt, wdmopn, maxrec

INTEGER :: recno(conrec), wdmfun(conrec), nxtpos(conrec), &
    prepos(conrec), frepos, wdmcnt, wdmopn(mxwdm), maxrec(mxwdm)
INTEGER(kind=int32) :: wibuff(512, conrec)

SAVE/cfbuff/

EQUIVALENCE(wibuff, wrbuff)
REAL :: wrbuff(512, conrec)

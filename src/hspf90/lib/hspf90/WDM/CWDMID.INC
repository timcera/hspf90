!

!     include file CWDMID.INC

INTEGER :: mxwdid
PARAMETER(mxwdid=5)

COMMON/cwdmid/widcnt, widfun, widbse
INTEGER :: widcnt, widfun(mxwdid), widbse(mxwdid)

COMMON/cwdmic/widnam
CHARACTER(LEN=4) :: widnam(mxwdid)

SAVE/cwdmic/, /cwdmid/

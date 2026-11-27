MODULE hspf_shared_buffer_state
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE
   PRIVATE
   INTEGER, PARAMETER, PUBLIC :: conrec = 10, mxwdm = 5
   INTEGER, PUBLIC :: recno(conrec), wdmfun(conrec), nxtpos(conrec), prepos(conrec), &
         & frepos, wdmcnt, wdmopn(mxwdm), maxrec(mxwdm)
   INTEGER(KIND=INT32), PUBLIC :: wibuff(512, conrec)
   REAL, PUBLIC :: wrbuff(512, conrec)
   EQUIVALENCE(wibuff, wrbuff)
END MODULE hspf_shared_buffer_state

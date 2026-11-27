MODULE hspf_wdm_identifier_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INTEGER, PARAMETER, PUBLIC :: mxwdid = 5
   INTEGER, PUBLIC :: widcnt, widfun(mxwdid), widbse(mxwdid)
   CHARACTER(LEN=4), PUBLIC :: widnam(mxwdid)
END MODULE hspf_wdm_identifier_state

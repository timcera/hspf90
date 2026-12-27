MODULE hspf_current_timeseries_state
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INTEGER, PUBLIC :: currec, curbks, curpos, curtst, curtun, curcmp, curqua, curdat(6)
   INTEGER(KIND=INT32), PUBLIC :: curnov, curcnt
   REAL, PUBLIC :: curval, preval
END MODULE hspf_current_timeseries_state

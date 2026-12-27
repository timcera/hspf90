MODULE hspf_pathname_state
   IMPLICIT NONE
   PRIVATE
   INTEGER, PARAMETER, PUBLIC :: maxpth = 1000
   INTEGER, PUBLIC :: npath, dssdsn(maxpth), dssfl(maxpth), dtypi(maxpth)
   CHARACTER(LEN=64), PUBLIC :: cpath(maxpth)
   CHARACTER(LEN=8), PUBLIC :: dtpkwl(4), ctype(maxpth)
   CHARACTER(LEN=1), PUBLIC :: dtpkw1(32)
   EQUIVALENCE(dtpkwl, dtpkw1)
END MODULE hspf_pathname_state

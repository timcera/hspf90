!     + + + PARAMETERS + + +
INTEGER, PARAMETER :: maxpth = 1000

COMMON/dssinf/npath, dssdsn, dssfl, dtypi
INTEGER :: npath, dssdsn(maxpth), dssfl(maxpth), dtypi(maxpth)

COMMON/cpthnm/dtpkwl, cpath, ctype
CHARACTER(len=64) :: cpath(maxpth)
CHARACTER(len=8) :: dtpkwl(4), ctype(maxpth)

!     + + + EQUIVALENCES + + +
EQUIVALENCE(dtpkwl, dtpkw1)
CHARACTER(len=1) :: dtpkw1(32)

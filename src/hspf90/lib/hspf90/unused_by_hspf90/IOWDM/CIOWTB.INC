!
!     table time-series arrays, sizes, and pointers
INTEGER :: mxpk, mxcl
PARAMETER(mxpk=300, mxcl=14)

COMMON/ciotbn/pkyr, pkmo, pkdy, pkhi, ggmo, ggdy, pk, pkg, gg, npt

INTEGER :: pkyr(mxpk), pkmo(mxpk), pkdy(mxpk), pkhi(mxpk), &
           ggmo(mxpk), ggdy(mxpk), npt
REAL :: pk(mxpk), pkg(mxpk), gg(mxpk)

COMMON/ciotbc/pkq, pkgq, ggq

CHARACTER(LEN=1) :: pkq(12, mxpk), pkgq(4, mxpk), ggq(4, mxpk)

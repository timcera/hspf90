!
!     This common block contains the dsn buffer that is usually filled
!     with the find routines.

!     + + + PARAMETERS + + +
INTEGER :: dsnbmx
PARAMETER(dsnbmx=300)

COMMON/cdsn/dsnind, dsncnt, dsnbuf
INTEGER :: dsnind, dsncnt, dsnbuf(dsnbmx)

SAVE/cdsn/

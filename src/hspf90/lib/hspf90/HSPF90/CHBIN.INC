!

!     parameter for
INTEGER :: maxhbn, mxbbuf
PARAMETER(maxhbn=100, mxbbuf=10000)

!     common block for binary output file buffer
!     Numeric fields use the native four-byte INTEGER and REAL representation.
COMMON/chbuf/fdflag, binbuf
INTEGER :: fdflag(maxhbn)
CHARACTER(LEN=1) :: binbuf(mxbbuf*4)

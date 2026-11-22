!     CZGLVL.INC (aide global response value common block)

INTEGER, PARAMETER :: mxglid = 10, mxglen = 4096, mxasvl = 500

COMMON/czglvl/zglcnt, zglpos, zgllen, zglfln, zglfct, zglavl
INTEGER :: zglcnt, zglpos(mxglid), zgllen(mxglid), zglfln(mxglid), &
    zglfct(mxglid), zglavl(mxasvl, mxglid)

COMMON/czglvc/zglnam, zglval
CHARACTER(len=8) :: zglnam(mxglid)
CHARACTER(len=1) :: zglval(mxglen)

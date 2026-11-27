MODULE hspf_global_response_state
   IMPLICIT NONE
   PRIVATE
   INTEGER, PARAMETER, PUBLIC :: mxglid = 10, mxglen = 4096, mxasvl = 500
   INTEGER, PUBLIC :: zglcnt, zglpos(mxglid), zgllen(mxglid), zglfln(mxglid), zglfct(mxglid), &
         & zglavl(mxasvl, mxglid)
   CHARACTER(LEN=8), PUBLIC :: zglnam(mxglid)
   CHARACTER(LEN=1), PUBLIC :: zglval(mxglen)
END MODULE hspf_global_response_state

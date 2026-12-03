MODULE hspf_global_response_state
   IMPLICIT NONE
   PRIVATE
   INTEGER, PARAMETER :: mxglid = 10, mxglen = 4096, mxasvl = 500
   INTEGER :: zglcnt, zglpos(mxglid), zgllen(mxglid), zglfln(mxglid), zglfct(mxglid), &
         zglavl(mxasvl, mxglid)
   CHARACTER(LEN=8) :: zglnam(mxglid)
   CHARACTER(LEN=1) :: zglval(mxglen)
   PUBLIC :: &
         mxasvl, zglcnt, zglpos, zgllen, zglfln, zglfct, zglavl, zglnam, zglval
END MODULE hspf_global_response_state

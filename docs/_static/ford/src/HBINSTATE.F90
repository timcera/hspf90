MODULE hspf_binary_buffer_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INTEGER, PARAMETER :: maxhbn = 100, mxbbuf = 10000
   INTEGER :: fdflag(maxhbn)
   CHARACTER(LEN=1) :: binbuf(mxbbuf * 4)
   PUBLIC :: &
         maxhbn, fdflag, binbuf
END MODULE hspf_binary_buffer_state

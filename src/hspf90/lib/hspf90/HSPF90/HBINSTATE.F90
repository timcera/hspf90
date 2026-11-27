MODULE hspf_binary_buffer_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   INTEGER, PARAMETER :: maxhbn = 100, mxbbuf = 10000
   INTEGER :: fdflag(maxhbn)
   CHARACTER(LEN=1) :: binbuf(mxbbuf * 4)
END MODULE hspf_binary_buffer_state

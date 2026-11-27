MODULE hec_zdssbz_state
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: nbsize
   IMPLICIT NONE(TYPE, EXTERNAL)
   !     ---------------------------------------

   !     Internal record buffers
   INTEGER, PARAMETER :: mxbuff = 6

   INTEGER(KIND=INT32) :: ibuff(nbsize + 1, mxbuff), jcrec(mxbuff), jbunit(mxbuff), &
         jwrite(mxbuff), jbuff, jmxrec(mxbuff)

   LOGICAL :: lsbuff(mxbuff), lockbf(mxbuff)

   !     ---------------------------------------
END MODULE hec_zdssbz_state

MODULE hec_zdssts_state
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   !     ---------------------------------------

   !     DSS Time-Series Buffer Common Block
   INTEGER, PARAMETER :: klbuff = 2400, nibuff = 100

   INTEGER(KIND=INT32) :: ilbuff(klbuff), intbuf(nibuff)

   REAL :: buff(klbuff)

   EQUIVALENCE(ilbuff, buff)

   !     ---------------------------------------
   PUBLIC :: &
         klbuff, nibuff, ilbuff, intbuf, buff, int32
END MODULE hec_zdssts_state

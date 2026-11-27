MODULE hec_zdssts_state
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !     ---------------------------------------

   !     DSS Time-Series Buffer Common Block
   INTEGER, PARAMETER :: klbuff = 2400, nibuff = 100

   INTEGER(KIND=INT32) :: ilbuff(klbuff), intbuf(nibuff)

   REAL :: buff(klbuff)

   EQUIVALENCE(ilbuff, buff)

   !     ---------------------------------------
END MODULE hec_zdssts_state

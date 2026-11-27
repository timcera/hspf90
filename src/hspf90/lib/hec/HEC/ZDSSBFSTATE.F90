MODULE hec_zdssbf_state
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !     ---------------------------------------

   !     General buffer for subroutines to use
   INTEGER, PARAMETER :: ngbuff = 200

   INTEGER(KIND=INT32) :: igbuff(ngbuff)

   !     ---------------------------------------
END MODULE hec_zdssbf_state

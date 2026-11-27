MODULE hec_zdssdc_state
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !     ---------------------------------------

   !     DSS Data compression header array
   INTEGER, PARAMETER :: kdch = 100

   INTEGER(KIND=INT32) :: ndch, idch(kdch)
   REAL :: idch_real(kdch)
   EQUIVALENCE(idch, idch_real)

   !     ---------------------------------------
END MODULE hec_zdssdc_state

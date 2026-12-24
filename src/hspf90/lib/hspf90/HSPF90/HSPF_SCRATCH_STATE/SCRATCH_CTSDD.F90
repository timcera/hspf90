MODULE hspf_scratch_ctsdd_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CTSDD_STORAGE.INC'
END MODULE hspf_scratch_ctsdd_storage

MODULE hspf_scratch_ctsdd

   USE hspf_scratch_ctsdd_storage, ONLY: &
         asvec => s_ctsdd_asvec, &
         dumx => s_ctsdd_dumx

   IMPLICIT NONE(TYPE, EXTERNAL)

   PRIVATE

   PUBLIC :: asvec, dumx

END MODULE hspf_scratch_ctsdd

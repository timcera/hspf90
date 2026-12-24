MODULE hspf_scratch_ctsdi_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CTSDI_STORAGE.INC'
END MODULE hspf_scratch_ctsdi_storage

MODULE hspf_scratch_ctsdi

   USE hspf_scratch_ctsdi_storage, ONLY: &
         dumy => s_ctsdi_dumy

   IMPLICIT NONE(TYPE, EXTERNAL)

   PRIVATE

   PUBLIC :: dumy

END MODULE hspf_scratch_ctsdi

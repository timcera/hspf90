MODULE hspf_scratch_ctsla_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CTSLA_STORAGE.INC'
END MODULE hspf_scratch_ctsla_storage

MODULE hspf_scratch_ctsla

   USE hspf_scratch_ctsla_storage, ONLY: &
         dumz => s_ctsla_dumz

   IMPLICIT NONE(TYPE, EXTERNAL)

   PRIVATE

   PUBLIC :: dumz

END MODULE hspf_scratch_ctsla

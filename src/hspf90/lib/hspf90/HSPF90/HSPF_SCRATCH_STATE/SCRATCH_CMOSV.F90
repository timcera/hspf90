MODULE hspf_scratch_cmosv_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CMOSV_STORAGE.INC'
END MODULE hspf_scratch_cmosv_storage

MODULE hspf_scratch_cmosv
   USE hspf_scratch_cmosv_storage, ONLY: &
         osv => s_cmosv_osv, &
         maxosv
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         osv, maxosv
END MODULE hspf_scratch_cmosv

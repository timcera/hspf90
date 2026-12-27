MODULE hspf_scratch_cwork_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CWORK_STORAGE.INC'
END MODULE hspf_scratch_cwork_storage

MODULE hspf_scratch_cwork
   USE hspf_scratch_cwork_storage, ONLY: &
         wrkspa => s_cwork_wrkspa
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         wrkspa
END MODULE hspf_scratch_cwork

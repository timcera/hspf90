MODULE hspf_scratch_cmdum_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CMDUM_STORAGE.INC'
END MODULE hspf_scratch_cmdum_storage

MODULE hspf_scratch_cmdum
   USE hspf_scratch_cmdum_storage, ONLY: &
         asvec => s_cmdum_asvec, &
         maxosv, &
         mxcat, &
         mxcusr, &
         mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         asvec, maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_cmdum

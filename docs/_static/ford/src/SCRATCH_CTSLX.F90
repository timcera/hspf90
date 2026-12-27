MODULE hspf_scratch_ctslx_storage
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: maxosv, mxcat, mxcusr, mxexit
   INCLUDE 'SCRATCH_STORAGE.INC'
   INCLUDE 'SCRATCH_CTSLX_STORAGE.INC'
END MODULE hspf_scratch_ctslx_storage

MODULE hspf_scratch_ctslx
   USE hspf_scratch_ctslx_storage, ONLY: &
         baseyr => s_ctslx_baseyr, &
         keys => s_ctslx_keys, &
         lastyr => s_ctslx_lastyr, &
         tbuff => s_ctslx_tbuff, &
         vofrwd => s_ctslx_vofrwd, &
         voyear => s_ctslx_voyear
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         baseyr, keys, lastyr, tbuff, vofrwd, voyear
END MODULE hspf_scratch_ctslx

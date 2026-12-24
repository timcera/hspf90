MODULE hspf_scratch_constants
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INCLUDE 'PHCAT.INC'
   INCLUDE 'PMXEXI.INC'
   INCLUDE 'PMXOSV.INC'
   INTEGER, PARAMETER :: scrsiz = 518000, scrsz2 = 259000
   PUBLIC :: scrsiz, scrsz2, maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_constants

MODULE hspf_scratch_base
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_scratch_constants, ONLY: scrsiz, scrsz2, maxosv, mxcat, mxcusr, mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INCLUDE 'SCRATCH_STORAGE.INC'
   INTEGER :: ipad(scrsiz)
   REAL :: pad(scrsiz)
   REAL(KIND=REAL64) :: dppad(scrsz2)

   PUBLIC :: scrsiz, scrsz2, ipad, pad, dppad, maxosv, mxcat, mxcusr, mxexit

   EQUIVALENCE &
         (ipad(1), hspf_scratch_storage(1)), (pad(1), hspf_scratch_storage(1)), (dppad(1), &
         hspf_scratch_storage(1))
END MODULE hspf_scratch_base

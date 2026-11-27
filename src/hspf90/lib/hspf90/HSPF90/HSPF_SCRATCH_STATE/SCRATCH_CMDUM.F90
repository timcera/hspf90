MODULE hspf_scratch_cmdum
   USE hspf_scratch_state, ONLY: &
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

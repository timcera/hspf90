MODULE hspf_scratch_cmosv
   USE hspf_scratch_state, ONLY: &
         asvec => s_cmosv_asvec, &
         osv => s_cmosv_osv, &
         osvr => s_cmosv_osvr, &
         maxosv, &
         mxcat, &
         mxcusr, &
         mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         asvec, osv, osvr, maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_cmosv

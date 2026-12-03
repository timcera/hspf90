MODULE hspf_scratch_cmosv
   USE hspf_scratch_state, ONLY: &
         osv => s_cmosv_osv, &
         maxosv
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         osv, maxosv
END MODULE hspf_scratch_cmosv

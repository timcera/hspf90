   ! CMOSV.INC
   INTEGER :: s_cmosv_osv(maxosv)
   INTEGER :: s_cmosv_asvec(2)
   REAL :: s_cmosv_osvr(maxosv)

   PUBLIC :: &
         s_cmosv_osv

   EQUIVALENCE &
         (s_cmosv_osv, hspf_scratch_storage(1))
   EQUIVALENCE(s_cmosv_osv(1), s_cmosv_osvr(1)), (s_cmosv_osv(1), s_cmosv_asvec(1))

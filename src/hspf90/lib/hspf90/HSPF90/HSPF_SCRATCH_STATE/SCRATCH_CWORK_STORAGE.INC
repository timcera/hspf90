   ! CWORK.INC
   INTEGER :: s_cwork_asvec(maxosv), s_cwork_wrkspa(50, 200000)

   PUBLIC :: &
         s_cwork_wrkspa

   EQUIVALENCE &
         (s_cwork_asvec, hspf_scratch_storage(1)), (s_cwork_wrkspa, hspf_scratch_storage(500001))

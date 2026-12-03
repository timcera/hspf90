   ! CMDUM.INC
   INTEGER :: s_cmdum_asvec(1)

   PUBLIC :: &
         s_cmdum_asvec

   EQUIVALENCE &
         (s_cmdum_asvec, hspf_scratch_storage(1))

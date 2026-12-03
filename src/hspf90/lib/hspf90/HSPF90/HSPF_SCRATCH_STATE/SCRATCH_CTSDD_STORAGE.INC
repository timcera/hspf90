   ! CTSDD.INC
   INTEGER :: s_ctsdd_dumx(16)
   INTEGER :: s_ctsdd_asvec(1)

   PUBLIC :: &
         s_ctsdd_dumx, s_ctsdd_asvec

   EQUIVALENCE(s_ctsdd_dumx, hspf_scratch_storage(1))
   EQUIVALENCE(s_ctsdd_dumx(1), s_ctsdd_asvec(1))

   ! CTSLA.INC
   INTEGER :: s_ctsla_dumz(256)

   PUBLIC :: &
         s_ctsla_dumz

   EQUIVALENCE(s_ctsla_dumz, hspf_scratch_storage(1))

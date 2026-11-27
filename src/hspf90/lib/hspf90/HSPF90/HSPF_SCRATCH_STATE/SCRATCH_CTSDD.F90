MODULE hspf_scratch_ctsdd

   USE hspf_scratch_state, ONLY: &
         asvec => s_ctsdd_asvec, &
         dumx => s_ctsdd_dumx

   IMPLICIT NONE(TYPE, EXTERNAL)

   PRIVATE

   PUBLIC :: asvec, dumx

END MODULE hspf_scratch_ctsdd

MODULE hspf_scratch_ctslx
   USE hspf_scratch_state, ONLY: &
         baseyr => s_ctslx_baseyr, &
         keys => s_ctslx_keys, &
         lastyr => s_ctslx_lastyr, &
         tbuff => s_ctslx_tbuff, &
         vofrwd => s_ctslx_vofrwd, &
         voyear => s_ctslx_voyear
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         baseyr, keys, lastyr, tbuff, vofrwd, voyear
END MODULE hspf_scratch_ctslx

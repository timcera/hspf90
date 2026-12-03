MODULE hspf_scratch_cwork
   USE hspf_scratch_state, ONLY: &
         wrkspa => s_cwork_wrkspa
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         wrkspa
END MODULE hspf_scratch_cwork

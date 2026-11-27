MODULE hspf_scratch_cwork
   USE hspf_scratch_state, ONLY: &
         asvec => s_cwork_asvec, &
         wrkspa => s_cwork_wrkspa, &
         maxosv, &
         mxcat, &
         mxcusr, &
         mxexit
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   PUBLIC :: &
         & asvec, wrkspa, maxosv, mxcat, mxcusr, mxexit
END MODULE hspf_scratch_cwork

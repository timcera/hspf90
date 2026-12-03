MODULE hec_getline_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   LOGICAL :: LBoot = .FALSE., LFtime = .TRUE.
   PUBLIC :: &
         lboot
END MODULE hec_getline_state

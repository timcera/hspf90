MODULE hec_zdsscc_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   !     ---------------------------------------

   !     Catalog Character information

   CHARACTER(6) :: csprog
   CHARACTER(80) :: cppath
   CHARACTER(32), DIMENSION(6) :: cpart

   !     ---------------------------------------
   PUBLIC :: &
         csprog, cpart
END MODULE hec_zdsscc_state

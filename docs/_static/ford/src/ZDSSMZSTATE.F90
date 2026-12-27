MODULE hec_zdssmz_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   !     ---------------------------------------

   !     DSS Message common block
   LOGICAL :: l80col

   INTEGER :: munit, mlevel
   !     ---------------------------------------
   DATA MLevel/4/

   DATA MUnit/6/

   DATA L80col/.FALSE./

   PUBLIC :: &
         l80col, munit, mlevel
END MODULE hec_zdssmz_state

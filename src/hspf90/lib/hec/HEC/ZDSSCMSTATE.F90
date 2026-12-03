MODULE hec_zdsscm_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   !     ---------------------------------------

   !     Catalog units, and similar info

   LOGICAL :: lmap, ltwcat, lccdat
   INTEGER :: ntwpat, mapunt

   !     ---------------------------------------
   DATA LMap/.FALSE./

   DATA LCcdat/.FALSE./

   PUBLIC :: &
         lmap, ltwcat, lccdat, ntwpat, mapunt
END MODULE hec_zdsscm_state

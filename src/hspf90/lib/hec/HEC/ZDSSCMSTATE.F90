MODULE hec_zdsscm_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   !     ---------------------------------------

   !     Catalog units, and similar info

   LOGICAL :: lmap, ltwcat, lccdat
   INTEGER :: ntwpat, mapunt

   !     ---------------------------------------
   DATA LMap/.FALSE./

   DATA LCcdat/.FALSE./

END MODULE hec_zdsscm_state

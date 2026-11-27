MODULE hspf_osup_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INTEGER, PARAMETER, PUBLIC :: maxosp = 1021
   INTEGER, PUBLIC :: osupm(11, maxosp)
END MODULE hspf_osup_state

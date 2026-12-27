MODULE hspf_osv_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INCLUDE 'POSVM.INC'
   INTEGER, PUBLIC :: osvm(500, posvsz)
END MODULE hspf_osv_state

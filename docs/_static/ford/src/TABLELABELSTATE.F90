MODULE hspf_table_label_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INTEGER, PARAMETER, PUBLIC :: tabmx = 30
   INTEGER, PUBLIC :: tabcnt, tabid(tabmx), tabdim(tabmx), pdatvl(tabmx)
   CHARACTER(LEN=1), PUBLIC :: tabnam(16, tabmx)
END MODULE hspf_table_label_state

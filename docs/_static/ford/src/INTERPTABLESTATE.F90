MODULE hspf_interpreter_table_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INTEGER, PARAMETER :: maxttp = 150
   CHARACTER(LEN=6), PUBLIC :: optyp
   CHARACTER(LEN=12), PUBLIC :: tabnam(maxttp)
   CHARACTER(LEN=1), PUBLIC :: tabnm1(12, maxttp), optyp1(6)
   EQUIVALENCE(tabnam, tabnm1), (optyp, optyp1)
END MODULE hspf_interpreter_table_state

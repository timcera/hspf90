MODULE hspf_timeseries_instruction_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INTEGER, PARAMETER, PUBLIC :: maxtsf = 250000
   INTEGER, PUBLIC :: tsgpm(220, maxtsf)
END MODULE hspf_timeseries_instruction_state

MODULE hspf_user_parameter_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INTEGER, PARAMETER :: mxprm = 110
   INTEGER, PUBLIC :: uprmct, uparms(mxprm)
END MODULE hspf_user_parameter_state

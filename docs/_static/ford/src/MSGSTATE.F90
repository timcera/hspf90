MODULE hspf_message_output_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INTEGER, PARAMETER, PUBLIC :: mxmsi = 15, mxmsr = 15, mxmsc = 200
   INTEGER, PUBLIC :: icnt, imsvl(mxmsi), rcnt, datim(5), ccnt
   REAL, PUBLIC :: rmsvl(mxmsr)
   CHARACTER(LEN=1), PUBLIC :: cmsvl(mxmsc)
END MODULE hspf_message_output_state

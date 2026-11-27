MODULE hspf_hidden_field_state
   IMPLICIT NONE
   PRIVATE
   INTEGER, PARAMETER, PUBLIC :: mxfld = 180
   INTEGER, PUBLIC :: numhid, hidfld(mxfld), hidbox(mxfld), hidval(mxfld), hidtfl(mxfld), hidflg( &
         mxfld)
END MODULE hspf_hidden_field_state

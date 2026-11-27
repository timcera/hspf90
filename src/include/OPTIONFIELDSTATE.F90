MODULE hspf_option_field_state
   USE hspf_hidden_field_state, ONLY: &
         mxfld
   IMPLICIT NONE
   PRIVATE
   INTEGER, PARAMETER, PUBLIC :: mxcon = 2 * mxfld
   INTEGER, PUBLIC :: opset(mxfld), opstno(mxfld), opdef(mxfld), opbox(mxfld), opmxsl(mxfld), &
         & opmnsl(mxfld), opsval(mxfld), cursel(mxfld), oponof(mxfld), onftfl(mxcon), onftvl(mxcon)
END MODULE hspf_option_field_state

!     Common variables for Option type data fields

!     + + + PARAMETERS + + +
INTEGER, PARAMETER :: mxcon = 2 * mxfld

COMMON/czoptn/opset, opstno, opdef, &
    opbox, opmxsl, opmnsl, opsval, cursel, oponof, &
    onftfl, onftvl
INTEGER :: opset(mxfld), opstno(mxfld), opdef(mxfld), &
    opbox(mxfld), opmxsl(mxfld), opmnsl(mxfld), &
    opsval(mxfld), cursel(mxfld), oponof(mxfld), onftfl(mxcon), onftvl(mxcon)

SAVE/czoptn/

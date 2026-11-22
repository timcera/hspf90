!     Common variables for hiding data fields based on other fields values

COMMON/czhide/numhid, hidfld, hidbox, hidval, hidtfl, hidflg

INTEGER :: numhid, hidfld(mxfld), hidbox(mxfld), &
    hidval(mxfld), hidtfl(mxfld), hidflg(mxfld)

SAVE/czhide/

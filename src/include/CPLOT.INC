!     insertion file CPLOT

COMMON/cpltv/ncrv, nvar, tics, which, fe, wchvr, &
    sdatim, edatim, blnkit, dtype, devtyp, mtplut, ymin, ymax, lbcolr, &
    plmn, plmx, xphys, yphys, cpr, nchr, fyt, fxt, xwinlc, &
    xpage, ypage, xlen, ylen, alen, sizel, devcod, &
    ctype, xtype, ytype, loclgd, tstep, tunits, &
    lntyp, color, symbl, symsiz, pattrn, bvalfg, transf
INTEGER :: ncrv, nvar, sdatim(6), edatim(6), tics(4), &
    lntyp(tsmax), color(tsmax), devcod, fe, devtyp, &
    pattrn(tsmax), symbl(tsmax), xtype, ytype(2), &
    transf(tsmax), bvalfg(4), ctype(tsmax), lbcolr, &
    dtype(tsmax), which(tsmax), wchvr(3, tsmax), &
    tstep(tsmax), tunits(tsmax), cpr, nchr, mtplut
REAL :: plmx(4), plmn(4), ylen, xlen, xphys, yphys, fyt, fxt, &
    xpage, ypage, sizel, loclgd(2), blnkit(4), alen, &
    ymin(tsmax), ymax(tsmax), xwinlc(4), symsiz(tsmax)

COMMON/cpltc/titl, ylabl, lbv, lbc, yxlabl, yalabl, ctxt, xlabl
CHARACTER(len=1) :: titl(240), ylabl(80), lbc(20, tsmax), yxlabl(80), &
    yalabl(80), ctxt(120), lbv(20, tsmax), xlabl(80)

SAVE/cpltv/, /cpltc/

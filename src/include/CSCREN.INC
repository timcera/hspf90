!     This COMMON block is used by routines which do screen i/o.

COMMON/cscren/nflds, basrec, hlpoff, hdst, crow, cfld, ccol, qflag, &
    scnini, fprot, scol, flen, &
    mxrow, hprwf, hplen, nmhdrw, dtrwf, dtrwl, wdrwf, wdrwl, &
    imin, imax, idef, rmin, rmax, rdef, &
    ccnt, cdef, apos, spinit, flin, frec, fslot, &
    fdval, fdinv, zfilun, winflg, wrow, wfld, asclu, asgrp
INTEGER :: nflds, basrec, hlpoff, hdst, crow, cfld, ccol, qflag, &
    scnini, fprot(mxfld), scol(mxfld), flen(mxfld), &
    mxrow, hprwf, hplen, nmhdrw, dtrwf, dtrwl, wdrwf, wdrwl, &
    imin(mxfld), imax(mxfld), idef(mxfld), &
    ccnt(mxfld), cdef(mxfld), apos(mxfld), spinit, &
    flin(mxfld), frec(mxfld), fslot(mxfld), &
    fdval(mxfld), fdinv(mxfld), zfilun(mxfld), winflg, wrow, wfld, asclu, asgrp
REAL :: rmin(mxfld), rmax(mxfld), rdef(mxfld)

COMMON/cscred/dmin, dmax, ddef
REAL(KIND=REAL64) :: dmin(mxfld), dmax(mxfld), ddef(mxfld)

COMMON/cscrec/delim, mult, ftc, fti, ftr, ftd, fto, ftf, blnk, done, help, &
    headr, ftyp, tmes, cstr, asdsfg, fdfmt
CHARACTER(len=1) :: delim, mult, ftc, fti, ftr, ftd, fto, ftf, blnk, done, help, &
    headr(80), ftyp(mxfld), tmes(40), cstr(80, mxfld), asdsfg(mxfld)
CHARACTER(len=8) :: fdfmt(mxfld)

SAVE/cscren/, /cscred/, /cscrec/

MODULE hspf_screen_field_state
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE
   PRIVATE
   INTEGER, PARAMETER :: mxfld = 180
   INTEGER :: nflds, basrec, hlpoff, hdst, crow, cfld, ccol, qflag, scnini, &
         fprot(mxfld), scol(mxfld), flen(mxfld), mxrow, hprwf, hplen, nmhdrw, &
         dtrwf, dtrwl, wdrwf, wdrwl, imin(mxfld), imax(mxfld), idef(mxfld), &
         ccnt(mxfld), cdef(mxfld), apos(mxfld), spinit, flin(mxfld), frec(mxfld), &
         fslot(mxfld), fdval(mxfld), fdinv(mxfld), zfilun(mxfld), winflg, wrow, &
         wfld, asclu, asgrp
   REAL :: rmin(mxfld), rmax(mxfld), rdef(mxfld)
   REAL(KIND=REAL64) :: dmin(mxfld), dmax(mxfld), ddef(mxfld)
   CHARACTER(LEN=1) :: delim, mult, ftc, fti, ftr, ftd, fto, ftf, blnk, &
         done, help, headr(80), ftyp(mxfld), tmes(40), cstr(80, mxfld), asdsfg(mxfld)
   CHARACTER(LEN=8) :: fdfmt(mxfld)
   PUBLIC :: &
         nflds, crow, cfld, qflag, fprot, scol, flen, nmhdrw, dtrwf, dtrwl, imin, imax, idef, &
         ccnt, cdef, apos, spinit, flin, frec, fslot, fdval, fdinv, zfilun, winflg, wrow, &
         wfld, rmin, rmax, rdef, dmin, dmax, ddef, ftc, fti, ftr, ftd, fto, ftf, blnk, help, &
         ftyp, asdsfg, fdfmt
END MODULE hspf_screen_field_state

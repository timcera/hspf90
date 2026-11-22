!     COMMON BLOCKS FOR LKAGKS-  SEE COMMENTS IN FILE: COMMENTS

INTEGER :: mxntnr, mxnwks, mxnpli, mxntxi, mxnpmi, mxnwrk, mxnfai, mxltyp

PARAMETER(mxntnr=10, mxnwks=1, mxnpli=10, mxntxi=10, mxnpmi=10, &
          mxnwrk=2000, mxnfai=20, mxltyp=5)

CHARACTER(LEN=64) :: fnmvec(mxnwks)

INTEGER :: stderr, gksopn

INTEGER :: monvec(mxnwks), vpmvec(mxnwks), ifrvec(mxnwks), &
           ibkvec(mxnwks), arpmci(mxnwks, mxnpmi), &
           savdsn(mxnwks), spldsn(mxnwks), ivmvec(mxnwks), &
           ltype(mxnwks, mxnpli), arplci(mxnwks, mxnpli), &
           clrtab(mxnwks, 0:15), dosclr(mxnwks, 0:15), txfnta(mxnwks, mxntxi), &
           txprca(mxnwks, mxntxi), artci(mxnwks, mxntxi), &
           armt(mxnwks, mxnpmi), monlx(mxnwks), &
           monly(mxnwks), wsstat(mxnwks), fintsa(mxnwks, mxnfai), &
           fsinda(mxnwks, mxnfai), fcolia(mxnwks, mxnfai), &
           mtxtcl(mxnwks), mtxtrw(mxnwks), linptr(mxltyp), mrkptr(-9:5)

REAL :: xwminv(0:mxntnr), xwmaxv(0:mxntnr), &
        ywminv(0:mxntnr), ywmaxv(0:mxntnr), xvminv(0:mxntnr), xvmaxv(0:mxntnr), &
        yvminv(0:mxntnr), yvmaxv(0:mxntnr), mxwxvv(0:mxntnr), mywyvv(0:mxntnr), &
        xnminv(mxnwks), xnmaxv(mxnwks), ynminv(mxnwks), ynmaxv(mxnwks), &
        xdminv(mxnwks), xdmaxv(mxnwks), ydminv(mxnwks), ydmaxv(mxnwks), &
        monwid(mxnwks), monhgt(mxnwks), lwidth(mxnwks, mxnpli), &
        arcef(mxnwks, mxntxi), arcs(mxnwks, mxntxi), arms(mxnwks, mxnpmi), &
        xwork(mxnwrk), ywork(mxnwrk), lcx, lcy

COMMON/lkabnd/stderr, gksopn, xwminv, xwmaxv, ywminv, ywmaxv, &
   xvminv, xvmaxv, yvminv, yvmaxv, xnminv, xnmaxv, ynminv, ynmaxv, &
   xdminv, xdmaxv, ydminv, ydmaxv, monvec, vpmvec, ifrvec, ibkvec, &
   savdsn, spldsn, ivmvec, monwid, monhgt, &
   ltype, arplci, clrtab, dosclr, txfnta, txprca, arcs, artci, lwidth, arcef, &
   armt, arpmci, arms, monlx, monly, mxwxvv, mywyvv, xwork, ywork, wsstat, &
   fintsa, fsinda, fcolia, mtxtcl, mtxtrw, linptr, mrkptr, lcx, lcy

!     DISTINCT COMMON FOR CHARACTER STRINGS

COMMON/lkachr/fnmvec

!     GLOBAL VALUES HERE

INTEGER :: txpath, txalgh, txalgv, txindx, &
           lcolor, mcolor, mtype, cfore, cback, clipit, txfont, &
           txprec, txcoli, fstyle, fsindx, fcoli, eflag, wflag, &
           okflag, faindx, nelem, gltype, mrkopt

INTEGER :: wkmode(13)

REAL :: charh, charux, charuy, xwmin, xwmax, ywmin, ywmax, &
        xvmin, xvmax, yvmin, yvmax, xnmin, xnmax, ynmin, ynmax, &
        xdmin, xdmax, ydmin, ydmax, mxwxv, mywyv, mxnxd, mynyd, &
        bslinw, bsmrkh, glwid, markh, marksf, txexpf, txspcf, txangl, &
        charhd, charbx, charby, plwid

REAL :: lpat(8), dxpat(8), dypat(8)

COMMON/lkaglb/txpath, txalgh, txalgv, txindx, charh, charux, charuy, &
   xwmin, xwmax, ywmin, ywmax, xvmin, xvmax, yvmin, yvmax, &
   xnmin, xnmax, ynmin, ynmax, xdmin, xdmax, ydmin, ydmax, &
   mxwxv, mywyv, mxnxd, mynyd, bslinw, bsmrkh, lcolor, mcolor, &
   glwid, gltype, markh, marksf, mtype, cfore, cback, clipit, &
   txfont, txprec, txexpf, txspcf, txcoli, txangl, charhd, &
   charbx, charby, wkmode, fstyle, fsindx, fcoli, plwid, &
   faindx, eflag, wflag, okflag, nelem, lpat, dxpat, dypat, mrkopt

SAVE/lkabnd/
SAVE/lkaglb/
SAVE/lkachr/

!     ZCNTRL.INC 2.1 9/4/91
!**********************************************************************
!*    ZCNTRL.INC    common blocks containing control parameters
!**********************************************************************

INTEGER, PARAMETER :: mxscbf = 3000
INCLUDE 'PMXRSL.INC'

COMMON/zcntl1/zerr, zret, zmesfl, zsclu, zcmdav, zfkey, zcmdmx, &
    zescst, ztutps, zdtyp, zqufg, zb2len, zclen, zcwid, &
    zmnlen, zmslen, zwn2id, zwn3id, zgp3, &
    zhlpln, zmnsav, zstlen, zstnln, zstcsl, zcmdst, &
    zxplen, zxpnln, zxpcsl, zxplin, zxpcol, &
    zhllin, zhlcol, zhllen, zcrlin, zcrcol, gptr, hptr, zwldfl, zwldli, hpinit
INTEGER :: zerr, zret, zmesfl, zsclu, zcmdav(26), zfkey(12), zcmdmx, &
    zescst, ztutps(2), zdtyp, zqufg, zb2len(4), zclen, zcwid, &
    zmnlen(mxscbf), zmslen(3), zwn2id, zwn3id, zgp3, &
    zhlpln(4), zmnsav, zstlen(10), zstnln, zstcsl, zcmdst, &
    zxplen(10), zxpnln, zxpcsl, zxplin, zxpcol, &
    zhllin, zhlcol, zhllen, zcrlin, zcrcol, gptr, hptr(64), zwldfl, zwldli, hpinit

COMMON/zcntl2/zmntxt, zcmdna, zhltxt, zmstxt, zsttxt, zxptxt, &
    zapnam, rspstr, zwnnam, zscnam, zscnop
CHARACTER(len=1) :: zmntxt(mxscbf)*78, zcmdna(26)*6, zhltxt(4)*78, &
    zmstxt(3)*78, zsttxt(10)*78, zxptxt(10)*78, &
    zapnam*48, rspstr(mxrsln), zwnnam(13)*8, zscnam*48, zscnop(6)*8

EQUIVALENCE(zmntxt, zmntx1), (zwnnam, zwnam1), (zcmdna, zcmdn1), &
    (zhltxt, zhltx1), (zxptxt, zxptx1)
CHARACTER(len=1) :: zmntx1(78, mxscbf), zwnam1(8, 13), zcmdn1(6, 26), &
    zhltx1(78, 4), zxptx1(78, 10)

COMMON/zcntl3/zitype, znfcol, znbcol, zrfcol, zrbcol, zbord, &
    zb1f, zb2f, zb3f, zb1n, zb2n, zb3n, zmnnli, zmnlni, zmncsl, zwnflg, zdbflg
INTEGER :: zitype, znfcol, znbcol, zrfcol, zrbcol, zbord, &
    zb1f, zb2f, zb3f, zb1n, zb2n, zb3n, zmnnli, zmnlni, zmncsl, zwnflg, zdbflg

SAVE/zcntl1/, /zcntl2/, /zcntl3/

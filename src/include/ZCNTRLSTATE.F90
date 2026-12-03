MODULE hspf_zcntrl_state
   IMPLICIT NONE
   PRIVATE

   INTEGER, PARAMETER :: mxscbf = 3000
   INCLUDE 'PMXRSL.INC'

   INTEGER :: zerr, zret, zmesfl, zsclu, zcmdav(26), zfkey(12), zcmdmx, &
         zescst, ztutps(2), zdtyp, zqufg, zb2len(4), zclen, zcwid, &
         zmnlen(mxscbf), zmslen(3), zwn2id, zwn3id, zgp3, &
         zhlpln(4), zmnsav, zstlen(10), zstnln, zstcsl, zcmdst, &
         zxplen(10), zxpnln, zxpcsl, zxplin, zxpcol, &
         zhllin, zhlcol, zhllen, zcrlin, zcrcol, gptr, hptr(64), zwldfl, zwldli, hpinit

   CHARACTER(LEN=78) :: zmntxt(mxscbf), zhltxt(4), zmstxt(3), zsttxt(10), zxptxt(10)
   CHARACTER(LEN=6) :: zcmdna(26)
   CHARACTER(LEN=48) :: zapnam, zscnam
   CHARACTER(LEN=1) :: rspstr(mxrsln)
   CHARACTER(LEN=8) :: zwnnam(13), zscnop(6)

   CHARACTER(LEN=1) :: zmntx1(78, mxscbf), zwnam1(8, 13), zcmdn1(6, 26), &
         zhltx1(78, 4), zxptx1(78, 10)
   EQUIVALENCE(zmntxt, zmntx1), (zwnnam, zwnam1), (zcmdna, zcmdn1), &
         (zhltxt, zhltx1), (zxptxt, zxptx1)

   INTEGER :: zitype, znfcol, znbcol, zrfcol, zrbcol, zbord, &
         zb1f, zb2f, zb3f, zb1n, zb2n, zb3n, zmnnli, zmnlni, zmncsl, zwnflg, zdbflg
   PUBLIC :: &
         mxrsln, mxscbf, zerr, zret, zmesfl, zsclu, zcmdav, zfkey, zcmdmx, zescst, ztutps, zdtyp, &
         zqufg, zb2len, zclen, zcwid, zmnlen, zmslen, zwn2id, zwn3id, zgp3, zhlpln, zmnsav, &
         zstlen, zstnln, zstcsl, zcmdst, zxplen, zxpnln, zxpcsl, zxplin, zxpcol, zhllin, zhlcol, &
         zhllen, zcrlin, zcrcol, gptr, hptr, zwldfl, zwldli, hpinit, zmntxt, zhltxt, zmstxt, &
         zsttxt, zxptxt, zcmdna, zapnam, zscnam, rspstr, zwnnam, zscnop, zmntx1, zwnam1, zcmdn1, &
         zhltx1, zxptx1, zitype, znfcol, znbcol, zrfcol, zrbcol, zbord, zb1f, zb2f, zb3f, zb1n, &
         zb2n, zb3n, zmnnli, zmnlni, zmncsl, zwnflg
END MODULE hspf_zcntrl_state

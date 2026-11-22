!     run interpreter common - character variables (see also CRIN2C.INC)

COMMON/crinc/optyp, extkwl, amdkwl, syskwl, gapkwl, fmtkwl, trnkwl, &
   svolc, sgrpn, tvolc, tgrpn, memnam, dumcrc
CHARACTER(LEN=1) :: dumcrc(1520)
CHARACTER(LEN=4) :: extkwl(4), amdkwl(3), syskwl(2), gapkwl(2), trnkwl(8)
CHARACTER(LEN=6) :: optyp, fmtkwl(10), svolc, sgrpn, tvolc, tgrpn, memnam(20)

!     + + + EQUIVALENCES + + +
EQUIVALENCE(optyp, optyp1)
CHARACTER(LEN=1) :: optyp1(6)
EQUIVALENCE(fmtkwl, fmtkw1), (extkwl, extkw1), (trnkwl, trnkw1)
CHARACTER(LEN=1) :: fmtkw1(60), extkw1(16), trnkw1(32)
EQUIVALENCE(gapkwl, gapkw1), (syskwl, syskw1), (amdkwl, amdkw1)
CHARACTER(LEN=1) :: gapkw1(8), syskw1(8), amdkw1(12)
EQUIVALENCE(svolc, svolc1), (tvolc, tvolc1)
CHARACTER(LEN=1) :: svolc1(6), tvolc1(6)
EQUIVALENCE(memnam, memna1)
CHARACTER(LEN=1) :: memna1(120)

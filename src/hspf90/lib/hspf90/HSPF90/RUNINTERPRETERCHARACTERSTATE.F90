MODULE hspf_run_interpreter_character_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   CHARACTER(LEN=1) :: dumcrc(1520)
   CHARACTER(LEN=4) :: extkwl(4), amdkwl(3), syskwl(2), gapkwl(2), trnkwl(8)
   CHARACTER(LEN=6) :: optyp, fmtkwl(10), svolc, sgrpn, tvolc, tgrpn, memnam(20)
   CHARACTER(LEN=1) :: optyp1(6), fmtkw1(60), extkw1(16), trnkw1(32), &
         gapkw1(8), syskw1(8), amdkw1(12), svolc1(6), tvolc1(6), memna1(120)
   EQUIVALENCE(optyp, optyp1), (fmtkwl, fmtkw1), (extkwl, extkw1), (trnkwl, trnkw1), &
         (gapkwl, gapkw1), (syskwl, syskw1), (amdkwl, amdkw1), &
         (svolc, svolc1), (tvolc, tvolc1), (memnam, memna1)
   PUBLIC :: &
         extkwl, amdkwl, syskwl, gapkwl, trnkwl, fmtkwl, svolc, sgrpn, tvolc, tgrpn, memnam, &
         fmtkw1, extkw1, trnkw1, gapkw1, syskw1, amdkw1, svolc1, tvolc1, memna1
END MODULE hspf_run_interpreter_character_state

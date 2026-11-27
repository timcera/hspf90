MODULE hspf_special_instruction_state
   IMPLICIT NONE(TYPE, EXTERNAL)
   PRIVATE
   INTEGER, PUBLIC :: spwsiv, spins(26, 200000), spptr(200000), spumin(26, 100000), &
         & spumpo(100000), spumpt, nspum, nspunm, spoutm
   REAL, PUBLIC :: spinsr(26, 200000), spumir(26, 100000)
   CHARACTER(LEN=80), PUBLIC :: sphdr(500)
   CHARACTER(LEN=20), PUBLIC :: spftr(500)
   EQUIVALENCE(spins, spinsr), (spumin, spumir)
END MODULE hspf_special_instruction_state

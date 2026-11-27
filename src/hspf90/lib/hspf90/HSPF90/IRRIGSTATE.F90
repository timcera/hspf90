MODULE hspf_irrigation_state
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   INTEGER :: irrwfg, irvadd, irmadd, irwadd, irdadd, irsadd, irosv(500)
   REAL :: irosvr(500)
   REAL(KIND=REAL64) :: irosvd(250)
   EQUIVALENCE(irosv, irosvr), (irosv, irosvd)
END MODULE hspf_irrigation_state
